#' Run a factorial agent experiment
#'
#' Each cell represents one replication of one condition. The function
#' calls `run_fn` once per cell and stores each result in a list column.
#' A failed cell has a `NULL` result and an error message. The other
#' cells continue.
#'
#' Build the agents inside `run_fn` to give each cell its own memory and
#' budget. A seed in R controls random choices in your code, such as the
#' order of speakers. It does not control sampling at a model provider.
#'
#' Use `LLMR::llm_log_enable("study.jsonl", reuse = TRUE)` before the first
#' run to record replies. Enable the same log again before rerunning the
#' experiment to read matching replies in order. Set `reuse = "only"` to
#' prevent model requests. A missing reply then causes its cell to fail.
#'
#' @param design A data frame with one row per condition. It cannot have
#'   columns named `rep`, `result`, `error` or `duration` because the
#'   function adds columns with those names.
#' @param run_fn `function(cond, rep)`, where `cond` is one row of `design`
#'   as a named list. The return value is stored in the `result` list column.
#' @param reps Number of replications per condition. Use a positive integer.
#' @param parallel Set to `TRUE` to run cells with the future package.
#'   Use `future::plan(future::multisession)` for concurrent calls. Each cell
#'   gets a separate random stream, and the function restores the caller's
#'   stream. Set a seed before the first run and make no random draws between
#'   runs to repeat the streams.
#'   Workers write their calls to the active LLMR log. With log reuse, all
#'   cells run in one process with the same streams.
#'   Without reuse, identical requests can reach the log in a different order.
#'   Keep `FALSE` for a local model, since each worker would load its own copy.
#' @param quiet `FALSE` prints one progress line per completed cell.
#' @return `design` expanded by replication, plus `rep`, `result`, `error`,
#'   and `duration` columns.
#' @examples
#' \dontrun{
#' design <- expand.grid(
#'   temperature = c(0.2, 1.0),
#'   framing = c("gains", "losses"),
#'   stringsAsFactors = FALSE
#' )
#' res <- agent_experiment(design, reps = 3, run_fn = function(cond, rep) {
#'   cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                           temperature = cond$temperature)
#'   a <- agent("Subject", cfg, quiet = TRUE)
#'   offer <- if (cond$framing == "gains") {
#'     "The proposal would preserve 80 of 100 jobs."
#'   } else {
#'     "The proposal would cost 20 of 100 jobs."
#'   }
#'   a$reply(paste(offer, "Would you support it? Answer yes or no."))
#' })
#' }
#' @seealso [deliberate()], [debate()], [LLMR::llm_usage()]
#' @export
agent_experiment <- function(design, run_fn, reps = 1L,
                             parallel = FALSE, quiet = FALSE) {
  stopifnot(is.data.frame(design), nrow(design) >= 1L, is.function(run_fn))
  clash <- intersect(c("rep", "result", "error", "duration"), names(design))
  if (length(clash)) {
    stop(sprintf(paste0(
      "`design` has column(s) named %s, which agent_experiment() adds to its ",
      "result; rename them before running."),
      paste0("'", clash, "'", collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(reps) || length(reps) != 1L || !is.finite(reps) || reps < 1 ||
      reps != floor(reps) || reps > .Machine$integer.max) {
    shown <- paste(deparse(reps, width.cutoff = 60L), collapse = " ")
    if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
    stop("`reps` must be one positive whole number, not ", shown, ".", call. = FALSE)
  }
  reps <- as.integer(reps)

  cells <- design[rep(seq_len(nrow(design)), each = reps), , drop = FALSE]
  rownames(cells) <- NULL
  cells$rep <- rep(seq_len(reps), times = nrow(design))

  one <- function(i) {
    cond <- as.list(cells[i, setdiff(names(cells), "rep"), drop = FALSE])
    t0 <- Sys.time()
    out <- tryCatch(
      list(result = run_fn(cond, cells$rep[i]), error = NA_character_),
      error = function(e) list(result = NULL, error = conditionMessage(e))
    )
    dur <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (!quiet) {
      cli::cli_text("cell {i}/{nrow(cells)} {if (is.na(out$error)) 'done' else 'FAILED'} ({round(dur, 1)}s)")
    }
    list(result = out$result, error = out$error, duration = dur)
  }

  results <- if (isTRUE(parallel)) {
    if (!requireNamespace("future.apply", quietly = TRUE)) {
      stop("parallel = TRUE requires the 'future.apply' package.", call. = FALSE)
    }
    .with_local_seed(NULL, function() {
      worker <- one
      log <- LLMR::llm_log_active()
      if (isTRUE(log$reuse) || identical(log$reuse, "only")) {
        if (!requireNamespace("future", quietly = TRUE))
          stop("Log reuse with parallel cells requires the 'future' package.", call. = FALSE)
        previous <- future::plan(future::sequential)
        on.exit(future::plan(previous), add = TRUE)
      } else if (isTRUE(log$active)) {
        # A sequential future shares the caller's log and draw counts.
        parent <- Sys.getpid()
        on.exit(LLMR::llm_log_enable(log), add = TRUE)
        worker <- function(i) {
          if (Sys.getpid() != parent) {
            LLMR::llm_log_enable(log)
            on.exit(LLMR::llm_log_disable())
          }
          one(i)
        }
      }
      future.apply::future_lapply(seq_len(nrow(cells)), worker, future.seed = TRUE)
    })
  } else {
    lapply(seq_len(nrow(cells)), one)
  }

  cells$result   <- lapply(results, `[[`, "result")
  err <- vapply(results, function(r) r$error %||% NA_character_, character(1))
  cells$error    <- err
  cells$duration <- vapply(results, `[[`, 0, "duration")
  out <- tibble::as_tibble(cells)
  class(out) <- unique(c("agent_experiment", class(out)))
  out
}

#' @rdname agent_experiment
#' @param x An `agent_experiment` object.
#' @param ... Ignored.
#' @export
print.agent_experiment <- function(x, ...) {
  n_failed <- if ("error" %in% names(x)) sum(!is.na(x$error)) else 0L
  n_reps <- if ("rep" %in% names(x)) length(unique(x$rep)) else NA_integer_
  cat(sprintf("<agent_experiment | %d cell(s) | %d failed%s>\n",
              nrow(x), n_failed,
              if (is.na(n_reps)) "" else sprintf(" | %d replication(s)", n_reps)))
  invisible(x)
}

#' @exportS3Method as_agent_run agent_experiment
as_agent_run.agent_experiment <- function(x, ...) {
  # The cells table records a status even when a cell contributes no events.
  design_cols <- setdiff(names(x), c("result", "error", "duration"))
  rid <- .llmragent_id("run")
  spans <- list()
  participants <- list()
  utts <- list()
  templates <- vector("list", nrow(x))
  status <- rep("converted", nrow(x))
  cell_note <- rep(NA_character_, nrow(x))
  errors <- if ("error" %in% names(x)) as.character(x$error) else rep(NA_character_, nrow(x))
  for (i in seq_len(nrow(x))) {
    res <- x$result[[i]]
    if (is.null(res)) {
      status[i] <- if (!is.na(errors[i])) "failed" else "no_events"
      cell_note[i] <- errors[i]
      next
    }
    if (!.has_run_method(res)) {
      status[i] <- "no_events"
      cell_note[i] <- sprintf("the cell returned a <%s>", class(res)[1])
      next
    }
    sub <- tryCatch(as_agent_run(res), error = function(e) e)
    if (inherits(sub, "error")) {
      status[i] <- "conversion_error"
      cell_note[i] <- conditionMessage(sub)
      next
    }
    templates[[i]] <- sub$prompt_templates %||% list()
    cell_tag <- paste(vapply(design_cols, function(cn)
      paste0(cn, "=", as.character(x[[cn]][i])), character(1)), collapse = "; ")
    for (s in sub$spans) { s$run_id <- rid; s$note <- paste0("[", cell_tag, "] ", s$note %||% ""); spans[[length(spans) + 1L]] <- s }
    if (nrow(sub$participants)) {
      participants[[length(participants) + 1L]] <- sub$participants[names(.empty_participants())]
    }
    su <- tryCatch(as_tibble(sub, "utterance"), error = function(e) NULL)
    if (!is.null(su) && nrow(su)) { su$run_id <- rid; su$call_id <- cell_tag; utts[[length(utts) + 1L]] <- su }
  }
  skipped <- status != "converted"
  if (any(skipped)) {
    counts <- table(status[skipped])
    cli::cli_warn(c(
      sprintf("%d of %d experiment cell(s) contributed no events to the run.",
              sum(skipped), nrow(x)),
      i = paste(sprintf("%s: %d", names(counts), as.integer(counts)), collapse = "; "),
      i = "See `status` and `cell_note` in the run's `cells` artifact."))
  }
  # One row per experiment row, in the same order as the `design` artifact, so
  # the two join on `cell` without touching the design's own column names.
  cells_tbl <- data.frame(
    cell = seq_len(nrow(x)),
    duration = if ("duration" %in% names(x)) as.numeric(x$duration) else NA_real_,
    error = errors, status = status, cell_note = cell_note,
    stringsAsFactors = FALSE)
  prov <- list(
    run_id = rid, kind = "experiment",
    prompt_templates = if (any(lengths(templates))) list(cells = templates),
    design = list(conditions = design_cols, n_cells = nrow(x),
                  n_converted = sum(!skipped)),
    spans = spans,
    participants = if (length(participants)) tibble::as_tibble(unique(as.data.frame(do.call(rbind, participants), stringsAsFactors = FALSE))) else .empty_participants(),
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    llmr_log = LLMR::llm_log_active()$path, agents = list())
  .run_from_provenance(prov,
    utterances = if (length(utts)) do.call(rbind, utts) else NULL,
    artifacts = list(design = as.data.frame(x[, design_cols, drop = FALSE]),
                     cells = cells_tbl))
}

.has_run_method <- function(x) {
  any(vapply(class(x), function(cl)
    !is.null(utils::getS3method("as_agent_run", cl, optional = TRUE)), logical(1)))
}
