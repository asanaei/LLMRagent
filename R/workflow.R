# The cursor distinguishes a node failure from an edge failure. An edge
# retry starts from the saved node output.

# ---- construction -----------------------------------------------------------

#' Build an agent workflow
#'
#' A workflow passes a list called `state` between steps, called nodes.
#' Use [add_node()] to add each step and [add_edge()] to choose the next
#' step. [run_workflow()] starts at the first node and saves the state
#' after each step.
#'
#' @param name A label for the workflow.
#' @return An `agent_workflow` with no nodes or edges.
#' @seealso [add_node()], [add_edge()], [run_workflow()], [resume_workflow()],
#'   [fork_workflow()]
#' @examples
#' wf <- agent_workflow("classify") |>
#'   add_node("clean", function(state) trimws(state$input)) |>
#'   add_node("label", function(state) nchar(state$clean) > 3) |>
#'   add_edge("clean", "label")
#' run <- run_workflow(wf, input = "  hello  ")
#' run$state$label
#' @export
agent_workflow <- function(name) {
  structure(list(name = as.character(name)[1], nodes = list(),
                 edges = tibble::tibble(from = character(0), to = character(0)),
                 edge_when = list(), entry = NA_character_),
            class = "agent_workflow")
}

#' Add a node to a workflow
#'
#' An agent node calls `$reply()` or, if you supply a schema,
#' `$ask_structured()`. A function node receives the whole state.
#' A [human_gate()] node pauses the run for approval.
#'
#' @param wf An `agent_workflow`.
#' @param name Node name (unique within the workflow).
#' @param node An `Agent`, a `function(state)`, or a `human_gate()` marker.
#' @param input_key,output_key An agent reads `state[[input_key]]` and writes
#'   its reply to `state[[output_key]]`. The defaults are `"input"` and the
#'   node name. The agent uses `state$input` when the requested input is
#'   missing or `NULL`, or an empty string if both are missing or `NULL`.
#'   A function can return a list to replace the state. The workflow stores
#'   a data frame or a single value under `output_key`.
#' @param schema Optional JSON schema for an agent node. The node stores
#'   the parsed reply under `output_key`. A parse failure leaves that
#'   field absent.
#' @param ... Reserved.
#' @return The workflow with the node added. The first node added runs first.
#' @seealso [agent_workflow()], [add_edge()]
#' @export
add_node <- function(wf, name, node, input_key = "input", output_key = NULL,
                     schema = NULL, ...) {
  stopifnot(inherits(wf, "agent_workflow"))
  name <- as.character(name)[1]
  if (name %in% names(wf$nodes)) stop("Duplicate node name: ", name, call. = FALSE)
  kind <- if (inherits(node, "Agent")) (if (!is.null(schema)) "evaluator_agent" else "agent")
          else if (inherits(node, "llmragent_human_gate")) "human_gate"
          else if (is.function(node)) "function"
          else stop("A node must be an Agent, a function(state), or a human_gate().",
                    call. = FALSE)
  wf$nodes[[name]] <- list(name = name, kind = kind, node = node,
                           input_key = input_key,
                           output_key = output_key %||% name, schema = schema)
  if (is.na(wf$entry)) wf$entry <- name
  wf
}

#' Add an edge to a workflow
#'
#' The workflow checks outgoing edges in the order added and takes the first
#' with no condition or a condition that returns `TRUE`. If none qualify,
#' the path ends. A [human_gate()] still pauses for approval at the end
#' of a path. To repeat a step, add an edge back to it. [run_workflow()]
#' limits the number of steps with `max_steps`.
#'
#' If a condition raises an error, the run ends with status `"failed"`.
#' The error message names the edge. After you fix the condition,
#' [resume_workflow()] checks the edges again.
#'
#' @param wf An `agent_workflow`.
#' @param from,to Node names.
#' @param when Optional `function(state) -> logical`.
#' @return The workflow, with the edge added.
#' @seealso [add_node()], [run_workflow()], [resume_workflow()]
#' @export
add_edge <- function(wf, from, to, when = NULL) {
  stopifnot(inherits(wf, "agent_workflow"))
  wf$edges <- rbind(wf$edges, tibble::tibble(from = as.character(from)[1],
                                             to = as.character(to)[1]))
  # Store a NULL predicate in a list to keep it aligned with its edge row.
  wf$edge_when <- c(wf$edge_when, list(when))
  wf
}

#' @export
print.agent_workflow <- function(x, ...) {
  cat(sprintf("<agent_workflow '%s' | %d node(s), %d edge(s) | entry: %s>\n",
              x$name, length(x$nodes), nrow(x$edges), x$entry %||% "?"))
  for (nm in names(x$nodes)) cat(sprintf("  - %s (%s)\n", nm, x$nodes[[nm]]$kind))
  invisible(x)
}

# ---- execution --------------------------------------------------------------

#' Run a workflow
#'
#' The workflow starts at the first node. It saves the state on disk
#' after each step. A human gate pauses the run for approval. If a node or
#' edge condition raises an error, the function returns a failed run.
#' Exceeding `max_steps` raises `llmragent_workflow_error`.
#'
#' Use [resume_workflow()] to continue a paused or failed run. The saved
#' state includes the completed node's work even if an edge raises an error.
#'
#' @param wf An `agent_workflow`.
#' @param input The initial input, placed at `state$input`.
#' @param state Optional initial list. A non-`NULL` `input` replaces
#'   `state$input`. Use `state = list(topic = "Transit")` for `state$topic`.
#' @param checkpoint_dir Optional directory for checkpoints (state in RDS
#'   format, a `run.jsonl` event log and a `cursor.json`). If `NULL`, a
#'   temporary directory holds the checkpoints for this session.
#' @param max_steps Maximum number of steps, including visits to human gates.
#' @param quiet If `FALSE`, print progress after successful function and
#'   agent nodes.
#' @param ... Arguments to agent nodes' `$reply()` or `$ask_structured()`.
#' @return An `agent_workflow_run` list with `status`
#'   (`"done"`, `"paused"`, or `"failed"`), `state`, `checkpoint_dir` and `steps`
#'   (a tibble with `node` and `status` for each visit).
#'   A paused run also has a `checkpoint`. A failed run has an `error` message.
#' @seealso [resume_workflow()], [fork_workflow()]
#' @export
run_workflow <- function(wf, input = NULL, state = NULL, checkpoint_dir = NULL,
                         max_steps = 64L, quiet = TRUE, ...) {
  stopifnot(inherits(wf, "agent_workflow"))
  if (!length(wf$nodes)) stop("The workflow has no nodes.", call. = FALSE)
  dir <- checkpoint_dir %||% file.path(tempdir(), paste0("wf-", .llmragent_id("ck")))
  dir.create(file.path(dir, "state"), recursive = TRUE, showWarnings = FALSE)

  st <- state %||% list()
  if (!is.null(input)) st$input <- input
  run_id <- .llmragent_id("wfrun")
  .wf_save_state(dir, 0L, "entry", st)
  .wf_log(dir, run_id, "entry", "ok", 0L)

  .wf_drive(wf, st, dir, run_id, node = wf$entry, step = 0L,
            max_steps = max_steps, quiet = quiet, ...)
}

#' @keywords internal
#' @noRd
.wf_drive <- function(wf, st, dir, run_id, node, step, max_steps, quiet,
                      phase = "node", ...) {
  steps <- list()
  cur <- node %||% NA_character_
  if (identical(phase, "edge")) {
    tr <- .wf_transition(wf, cur, st, dir, run_id, step, steps, max_steps)
    if (!is.null(tr$result)) return(tr$result)
    cur <- tr$next_node
  }
  while (!is.na(cur)) {
    step <- step + 1L
    if (step > max_steps) {
      .wf_cursor(dir, run_id, cur, step, "failed")
      rlang::abort(sprintf("Workflow exceeded max_steps = %d at node '%s'.", max_steps, cur),
                   class = c("llmragent_workflow_error", "error", "condition"))
    }
    nd <- wf$nodes[[cur]]
    if (is.null(nd)) stop("Edge points to unknown node: ", cur, call. = FALSE)

    if (identical(nd$kind, "human_gate")) {
      .wf_save_state(dir, step, cur, st)
      tr <- .wf_transition(wf, cur, st, dir, run_id, step, steps, max_steps,
                            gate_visit = TRUE)
      return(tr$result)
    }
    out <- tryCatch(.wf_exec_node(nd, st, ...), error = identity)
    if (inherits(out, "error")) {
      .wf_save_state(dir, step, cur, st)
      .wf_log(dir, run_id, cur, "failed", step,
              note = conditionMessage(out))
      .wf_cursor(dir, run_id, cur, step, "failed", source = cur)
      steps[[length(steps) + 1L]] <- list(node = cur, status = "failed")
      res <- .wf_result("failed", st, dir, steps)
      res$error <- conditionMessage(out)
      return(res)
    }
    st <- out
    .wf_save_state(dir, step, cur, st)
    .wf_log(dir, run_id, cur, "ok", step)
    steps[[length(steps) + 1L]] <- list(node = cur, status = "ok")
    if (!quiet) cli::cli_text("{.strong [wf:{cur}]} done")
    tr <- .wf_transition(wf, cur, st, dir, run_id, step, steps, max_steps)
    if (!is.null(tr$result)) return(tr$result)
    cur <- tr$next_node
  }
  .wf_cursor(dir, run_id, NA_character_, step, "done", phase = "done")
  .wf_result("done", st, dir, steps)
}

# Select once, then use the selected node for both checkpoint and cursor.
.wf_transition <- function(wf, cur, st, dir, run_id, step, steps, max_steps,
                           gate_visit = FALSE) {
  gate <- identical(wf$nodes[[cur]]$kind, "human_gate")
  next_node <- tryCatch(.wf_next(wf, cur, st),
    llmragent_workflow_predicate_error = identity)
  if (inherits(next_node, "llmragent_workflow_predicate_error")) {
    if (gate && gate_visit) {
      .wf_log(dir, run_id, cur, "ok", step)
      steps[[length(steps) + 1L]] <- list(node = cur, status = "ok")
    }
    .wf_log(dir, run_id, cur, "failed", step,
            note = conditionMessage(next_node), kind = "workflow_edge",
            from = next_node$from, to = next_node$to,
            message = next_node$predicate_message)
    .wf_cursor(dir, run_id, cur, step, "failed", phase = "edge", source = cur)
    res <- .wf_result("failed", st, dir, steps)
    res$error <- conditionMessage(next_node)
    return(list(result = res))
  }
  if (gate) {
    nd <- wf$nodes[[cur]]
    cp <- structure(list(
      schema = "llmragent_wf_checkpoint/1", run_id = run_id, wf = wf,
      state = st, next_node = next_node, gate = cur, phase = "gate",
      prompt = nd$node$prompt, dir = dir, step = step, max_steps = max_steps,
      decision = NULL, created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
      class = "llmragent_wf_checkpoint")
    .wf_log(dir, run_id, cur, "paused", step)
    .wf_cursor(dir, run_id, next_node, step, "paused", phase = "gate", source = cur)
    steps[[length(steps) + 1L]] <- list(node = cur, status = "paused")
    return(list(result = .wf_result("paused", st, dir, steps, checkpoint = cp)))
  }
  list(next_node = next_node)
}

#' @keywords internal
#' @noRd
.wf_exec_node <- function(nd, st, ...) {
  switch(nd$kind,
    "function" = {
      res <- nd$node(st)
      if (is.list(res) && !is.data.frame(res)) return(res)
      st[[nd$output_key]] <- res
      st
    },
    agent = {
      prompt <- st[[nd$input_key]] %||% st$input %||% ""
      st[[nd$output_key]] <- nd$node$reply(prompt, ...)
      st
    },
    evaluator_agent = {
      prompt <- st[[nd$input_key]] %||% st$input %||% ""
      st[[nd$output_key]] <- nd$node$ask_structured(prompt, schema = nd$schema, ...)
      st
    },
    stop("Unknown node kind: ", nd$kind, call. = FALSE))
}

# The next node after `cur`: first outgoing edge whose predicate holds (or the
# unconditional one). NA when terminal.
#' @keywords internal
#' @noRd
.wf_next <- function(wf, cur, st) {
  idx <- which(wf$edges$from == cur)
  if (!length(idx)) return(NA_character_)
  for (i in idx) {
    w <- wf$edge_when[[i]]
    if (is.null(w)) return(wf$edges$to[i])
    ok <- tryCatch(isTRUE(w(st)), error = function(e) {
      rlang::abort(
        sprintf("Workflow predicate failed on edge '%s -> %s': %s",
                cur, wf$edges$to[i], conditionMessage(e)),
        class = "llmragent_workflow_predicate_error",
        from = cur, to = wf$edges$to[i], predicate_message = conditionMessage(e),
        parent = e)
    })
    if (ok) return(wf$edges$to[i])
  }
  NA_character_
}

# ---- checkpoint I/O ---------------------------------------------------------

#' @keywords internal
#' @noRd
.wf_save_state <- function(dir, step, node, st) {
  f <- file.path(dir, "state", sprintf("%03d_%s.rds", step, .wf_safe(node)))
  saveRDS(st, f)
  invisible(f)
}
#' @keywords internal
#' @noRd
.wf_log <- function(dir, run_id, node, status, step, note = NA_character_,
                    kind = "workflow_node", from = NULL, to = NULL, message = NULL,
                    phase = NULL) {
  rec <- list(ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), schema_version = "1.0",
              kind = kind, run_id = run_id, node = node, status = status,
              step = step, note = note)
  if (!is.null(phase)) rec$phase <- phase
  if (identical(kind, "workflow_edge")) rec <- c(rec, list(from = from, to = to, message = message))
  line <- jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", na = "null")
  cat(as.character(line), "\n", sep = "", file = file.path(dir, "run.jsonl"), append = TRUE)
}
#' @keywords internal
#' @noRd
.wf_cursor <- function(dir, run_id, next_node, step, status, phase = "node",
                       source = NULL) {
  cur <- list(run_id = run_id, next_node = next_node, step = step, status = status,
              phase = phase, source = source,
              snapshot = if (!is.null(source))
                sprintf("%03d_%s.rds", step, .wf_safe(source)) else NULL)
  writeLines(as.character(jsonlite::toJSON(cur, auto_unbox = TRUE, null = "null", na = "null")),
             file.path(dir, "cursor.json"))
}
#' @keywords internal
#' @noRd
.wf_safe <- function(x) gsub("[^A-Za-z0-9_.-]+", "_", x)

#' @keywords internal
#' @noRd
.wf_result <- function(status, st, dir, steps, checkpoint = NULL) {
  step_tbl <- if (length(steps)) do.call(rbind, lapply(steps, function(s)
    tibble::tibble(node = s$node, status = s$status)))
    else tibble::tibble(node = character(0), status = character(0))
  out <- list(status = status, state = st, checkpoint_dir = dir, steps = step_tbl)
  if (!is.null(checkpoint)) out$checkpoint <- checkpoint
  structure(out, class = "agent_workflow_run")
}

#' @export
print.agent_workflow_run <- function(x, ...) {
  cat(sprintf("<agent_workflow_run | status: %s | %d node(s) executed>\n",
              x$status, nrow(x$steps)))
  if (identical(x$status, "paused")) cat("  paused at a human gate; approve and resume_workflow().\n")
  if (identical(x$status, "failed")) cat("  failed: ", x$error %||% "?", "\n", sep = "")
  cat("  checkpoint dir: ", x$checkpoint_dir, "\n", sep = "")
  invisible(x)
}

# ---- resume / fork -------------------------------------------------

#' Resume a paused or failed workflow run
#'
#' A paused run continues past its gate when you approve it. A failed
#' run retries the failed node or checks the outgoing edges again if
#' the node finished.
#'
#' The workflow checks `when` conditions on edges leaving a gate before
#' pausing for approval (see [add_edge()]). It skips an edge if its condition
#' returns `FALSE`. An error gives the run status `"failed"`. After you fix
#' the error and resume, the workflow checks the edges again and pauses for
#' approval. Restoring the state cannot undo actions outside the workflow.
#'
#' @param x A run that paused or failed, a gate checkpoint or the path
#'   to the checkpoint directory.
#' @param wf Supply the workflow when `x` is a failed run or a directory path.
#'   A gate checkpoint includes its workflow.
#' @param approve Use `TRUE` to continue or `FALSE` to leave a gate paused.
#' @param max_steps Maximum number of steps, including those taken before
#'   resuming.
#' @param quiet If `FALSE`, print progress.
#' @param ... Passed to agent nodes.
#' @return An `agent_workflow_run` whose `steps` lists the nodes visited in the
#'   continuation. The checkpoint directory keeps the full log.
#' @seealso [run_workflow()], [fork_workflow()]
#' @export
resume_workflow <- function(x, wf = NULL, approve = TRUE, max_steps = 64L,
                            quiet = TRUE, ...) {
  cp <- .wf_resume_checkpoint(x, wf)
  if (!approve && !identical(cp$phase, "edge")) {
    cli::cli_text("Workflow gate not approved; run remains paused.")
    return(invisible(.wf_result("paused", cp$state, cp$dir, list(), checkpoint = cp)))
  }
  .wf_drive(cp$wf, cp$state, cp$dir, cp$run_id, node = cp$next_node, step = cp$step,
            max_steps = max_steps, quiet = quiet,
            phase = if (identical(cp$phase, "edge")) "edge" else "node", ...)
}

# Sort by step number even when the run exceeds 999 steps.
#' @keywords internal
#' @noRd
.wf_snapshots <- function(dir) {
  snaps <- list.files(file.path(dir, "state"), pattern = "\\.rds$")
  snaps[order(as.integer(sub("_.*$", "", snaps)))]
}

.wf_resume_checkpoint <- function(x, wf) {
  cp <- if (inherits(x, "llmragent_wf_checkpoint")) x else
    if (inherits(x, "agent_workflow_run")) x[["checkpoint"]] else NULL
  if (!is.null(cp)) {
    if (!is.null(wf)) cp$wf <- wf
    return(cp)
  }
  dir <- .wf_dir_of(x)
  cursor_file <- file.path(dir, "cursor.json")
  if (!file.exists(cursor_file)) {
    stop("Cannot resume: no cursor file at ", cursor_file,
         ". run_workflow() writes it after each step.", call. = FALSE)
  }
  cur <- tryCatch(jsonlite::fromJSON(cursor_file), error = function(e) {
    stop("Cannot resume: the cursor file ", cursor_file, " could not be read (",
         conditionMessage(e), ").", call. = FALSE)
  })
  if (is.null(wf)) {
    stop("Resuming a saved run needs the workflow: resume_workflow(dir, wf = ).", call. = FALSE)
  }
  snaps <- .wf_snapshots(dir)
  snapshot <- cur$snapshot %||% utils::tail(snaps, 1L)
  st <- tryCatch({
    if (!length(snapshot)) stop("no snapshot is available")
    readRDS(file.path(dir, "state", snapshot))
  }, error = function(e) stop("The workflow state snapshot could not be read: ",
                              conditionMessage(e), call. = FALSE))
  phase <- cur$phase %||% "node"
  step <- cur$step %||% 1L
  if (identical(cur$status, "failed") && identical(phase, "node")) step <- step - 1L
  structure(list(wf = wf, state = st, next_node = cur$next_node %||% NA_character_,
                 dir = dir, step = step, phase = phase, run_id = cur$run_id),
            class = "llmragent_wf_checkpoint")
}

#' Start a separate workflow run from a checkpoint
#'
#' The new run has its own run ID and starts from a saved state that you
#' can change with `mutate`. Use a separate directory to keep the original
#' run intact.
#'
#' @param x A `checkpoint_dir` or `agent_workflow_run`.
#' @param wf The `agent_workflow` (needed to start the new run).
#' @param at Step index to start from. The default uses the last saved state.
#' @param new_dir Directory for the new run. The default is a temporary directory.
#' @param mutate Optional `function(state) -> state` applied before running.
#' @param max_steps,quiet,... As in [run_workflow()].
#' @return An `agent_workflow_run` for the new run.
#' @details
#' The file `cursor.json` records where the run stopped. The function
#' needs that file or the event log (`run.jsonl`) to find the starting
#' node. The new run records its starting node and phase for further forks.
#' In phase `"node"`, the workflow runs the node, retrying it if it failed.
#' In phase `"edge"`, it checks edges leaving the completed node without
#' repeating it. If an edge condition raises an error, the run ends as
#' `"failed"` and records the error in `new_dir`.
#' @seealso [run_workflow()], [resume_workflow()]
#' @export
fork_workflow <- function(x, wf, at = NULL, new_dir = NULL, mutate = NULL,
                          max_steps = 64L, quiet = TRUE, ...) {
  dir <- .wf_dir_of(x)
  snaps <- .wf_snapshots(dir)
  if (!length(snaps)) stop("No state snapshots to fork from.", call. = FALSE)
  pick <- if (is.null(at)) snaps[length(snaps)] else {
    hit <- snaps[grepl(sprintf("^%03d_", at), snaps)]
    if (!length(hit)) stop("No snapshot at step ", at, call. = FALSE) else hit[1]
  }
  step <- as.integer(sub("_.*$", "", pick))
  # Distinct node names can share a filename. The cursor and event log
  # retain the original name and distinguish a node failure from an edge failure.
  cursor <- file.path(dir, "cursor.json")
  cur <- if (file.exists(cursor)) tryCatch(jsonlite::fromJSON(cursor), error = function(e) {
    warning("Cannot read the cursor. Checking the workflow log. ", conditionMessage(e),
            call. = FALSE)
    NULL
  })
  start <- cur$source %||% cur$next_node
  if (isTRUE(cur$step == step) && isTRUE(cur$status %in% c("failed", "paused")) &&
      identical(sprintf("%03d_%s.rds", step, .wf_safe(start)), pick)) {
    phase <- if (cur$status == "paused") "edge" else cur$phase %||% "node"
    if (phase == "node") step <- step - 1L
  } else {
    log <- .wf_read_log(dir)
    hit <- which(log$step == step & sprintf("%03d_%s.rds", step, .wf_safe(log$node)) == pick)
    if (!length(hit)) stop("Cannot determine where to fork at step ", step, ".", call. = FALSE)
    event <- log[utils::tail(hit, 1L), ]
    start <- event$node
    phase <- NA_character_
    if (event$kind == "workflow_start") {
      phase <- event$phase
    } else if (step == 0L && identical(start, "entry")) {
      start <- wf$entry
      phase <- "node"
    } else if (event$kind == "workflow_node" && event$status == "failed") {
      step <- step - 1L
      phase <- "node"
    } else if (event$kind == "workflow_edge" ||
               (event$kind == "workflow_node" && event$status %in% c("ok", "paused"))) {
      phase <- "edge"
    }
  }
  if (!isTRUE(start %in% names(wf$nodes)) || !phase %in% c("node", "edge"))
    stop("The checkpoint does not identify a valid continuation.", call. = FALSE)

  st <- readRDS(file.path(dir, "state", pick))
  if (is.function(mutate)) st <- mutate(st)
  bdir <- new_dir %||% file.path(tempdir(), paste0("wf-fork-", .llmragent_id("ck")))
  dir.create(file.path(bdir, "state"), recursive = TRUE, showWarnings = FALSE)
  run_id <- .llmragent_id("wffork")
  .wf_save_state(bdir, step, start, st)
  .wf_log(bdir, run_id, start, "ok", step,
          kind = "workflow_start", phase = phase)
  .wf_drive(wf, st, bdir, run_id, node = start, step = step, phase = phase,
            max_steps = max_steps, quiet = quiet, ...)
}

# Workflow adapters

#' Create a workflow from a sequence of agents
#'
#' The workflow runs agents in order. The first agent reads `state$input`,
#' and each later agent reads the preceding reply. The workflow saves replies
#' in the state under the node names `stage_1`, `stage_2` and so on.
#'
#' @param agents A list of [Agent]s, in order (a single Agent is accepted).
#' @return An `agent_workflow`.
#' @seealso [agent_pipeline()], [run_workflow()]
#' @export
workflow_from_pipeline <- function(agents) {
  if (inherits(agents, "Agent")) agents <- list(agents)
  stopifnot(is.list(agents), length(agents) >= 1L)
  wf <- agent_workflow("pipeline")
  prev <- NULL
  for (i in seq_along(agents)) {
    nm <- paste0("stage_", i)
    wf <- add_node(wf, nm, agents[[i]],
                   input_key = if (i == 1L) "input" else paste0("stage_", i - 1L),
                   output_key = nm)
    if (!is.null(prev)) wf <- add_edge(wf, prev, nm)
    prev <- nm
  }
  wf
}

# ---- internal helpers -------------------------------------------------------

#' @keywords internal
#' @noRd
.wf_dir_of <- function(x) {
  if (is.character(x)) return(x)
  if (inherits(x, "agent_workflow_run")) return(x$checkpoint_dir)
  if (inherits(x, "llmragent_wf_checkpoint")) return(x$dir)
  stop("Cannot find a checkpoint directory for this object.", call. = FALSE)
}
#' @keywords internal
#' @noRd
.wf_read_log <- function(dir) {
  f <- file.path(dir, "run.jsonl")
  if (!file.exists(f)) return(tibble::tibble(step = integer(), node = character()))
  lines <- readLines(f, warn = FALSE)
  keep <- nzchar(trimws(lines))
  # A damaged record must not be read as a shorter run: stop at the first line
  # that is not valid JSON, naming it.
  recs <- lapply(which(keep), function(i) {
    tryCatch(jsonlite::fromJSON(lines[i]), error = function(e) {
      stop(sprintf("Line %d of %s is not valid JSON, so the recorded run cannot be read.",
                   i, f), call. = FALSE)
    })
  })
  if (!length(recs)) return(tibble::tibble(step = integer(), node = character()))
  do.call(rbind, lapply(recs, function(r) tibble::tibble(
    kind = r$kind %||% "workflow_node", phase = r$phase %||% NA_character_,
    node = r$node %||% NA_character_, status = r$status %||% NA_character_,
    step = r$step %||% NA_integer_)))
}
