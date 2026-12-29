# Run views use recorded spans. Each table is built when requested.

#' @importFrom tibble as_tibble
NULL

# ---- construction -----------------------------------------------------------

#' @keywords internal
#' @noRd
.new_agent_run <- function(prov) {
  structure(
    list(
      run_id       = prov$run_id %||% .llmragent_id("run"),
      kind         = prov$kind %||% "run",
      design       = prov$design %||% list(),
      prompt_templates = prov$prompt_templates,
      spans        = prov$spans %||% list(),
      participants = prov$participants %||% .empty_participants(),
      utterances   = prov$utterances %||% NULL,   # kind-specific transcript rows, when supplied
      artifacts    = prov$artifacts %||% list(),
      agents       = prov$agents %||% list(),
      # A completed run keeps the messages available when it ended.
      snapshot     = prov$snapshot %||% NULL,
      created_at   = prov$created_at %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      llmr_log     = prov$llmr_log %||% NULL,
      pkg_versions = prov$pkg_versions %||% .llmragent_pkg_versions()
    ),
    class = "agent_run"
  )
}

.empty_participants <- function() {
  tibble::tibble(agent_id = character(0), name = character(0),
                 provider = character(0), model = character(0))
}

# ---- the generic ------------------------------------------------------------

#' Collect the records of a study
#'
#' Use `tibble::as_tibble(run, level = "call")` to get the call table.
#' [diagnostics()] and [report()] summarize this table. Use [saveRDS()]
#' to save the run. The `llmr_log` field gives the active log path, if any.
#'
#' Pass the [Agent] itself to collect its events and chat transcript so far.
#' The state table shows the messages that `$transcript()` returns.
#' Repeated conversions keep the same run ID. A conversation, preset or pipeline
#' keeps a copy of the available memory when the run ends. Reusing the
#' agents leaves this copy intact.
#'
#' `prompt_templates` contains the preset wording and, under `personas`,
#' the wording for persona variants in participant order. An experiment
#' keeps these lists under `cells` in design order. A workflow keeps its
#' own record. See [run_workflow()].
#'
#' The call level holds one [LLMR::llm_response_record()] row per model
#' round, including failed calls. Use `response_id` to match a call to
#' its log entry when the provider supplies an ID.
#' Calls to summarize or search [memory] appear only as events.
#' The function combines records by column name and
#' fills absent columns with missing values of the appropriate type. If a
#' call has no readable record, requesting the call level raises an error
#' that names the event. The other levels remain available.
#'
#' @param x An [Agent], an `agent_run` or the result of a conversation,
#'   preset, pipeline, experiment or [agent_fanout_synthesis()].
#' @param ... Unused by `as_agent_run()`. `tibble::as_tibble()` also
#'   accepts the level name as its second unnamed argument.
#' @return An `agent_run`. `tibble::as_tibble()` returns one table from it.
#' @aliases agent_run
#' @seealso [diagnostics()], [report()], [LLMR::llm_log_read()]
#' @export
as_agent_run <- function(x, ...) UseMethod("as_agent_run")

#' @export
as_agent_run.agent_run <- function(x, ...) x

#' @export
as_agent_run.default <- function(x, ...) {
  cls <- paste(class(x), collapse = ", ")
  stop(sprintf(paste0(
    "Cannot convert an object of class <%s> to an agent_run. Pass an Agent, a ",
    "conversation/preset result, or a pipeline/experiment/fanout result."),
    cls), call. = FALSE)
}

#' @export
as_agent_run.Agent <- function(x, ...) {
  spans <- x$internal_spans()
  # The agent keeps its identity across saves. Preserve the run id on spans
  # that already belong to a conversation or another shared run.
  rid <- sub("^agent-", "run-", x$id())
  spans <- lapply(spans, function(s) {
    if (is.na(s$run_id %||% NA_character_)) s$run_id <- rid
    s$agent_id <- s$agent_id %||% x$id()
    s
  })
  participants <- tibble::tibble(
    agent_id = x$id(), name = x$name,
    provider = x$config$provider %||% NA_character_,
    model = x$config$model %||% NA_character_)
  utt <- .utterances_from_transcript(x$transcript(), speaker = x$name, rid = rid)
  .new_agent_run(list(
    run_id = rid, kind = "chat", design = list(),
    prompt_templates = .run_templates(list(x)),
    spans = spans, participants = participants, utterances = utt,
    agents = list(x), llmr_log = LLMR::llm_log_active()$path))
}

#' @keywords internal
#' @noRd
.run_from_provenance <- function(prov, utterances = NULL, artifacts = list(),
                                 design = NULL) {
  prov$utterances <- utterances
  prov$artifacts <- artifacts
  if (!is.null(design)) prov$design <- design
  .new_agent_run(prov)
}

# ---- the tidy accessor ------------------------------------------------------

#' @rdname as_agent_run
#' @param level Choose `"utterance"` for the transcript, `"event"` for
#'   recorded events or `"call"` for model rounds. `"state"` gives the
#'   available chat memory. `"tool"` shows tool arguments and results
#'   as text. The status is `"refused"` when [agent()] skips a
#'   call because of its arguments or a truncated reply. A human rejection
#'   has status `"denied"`.
#' @exportS3Method tibble::as_tibble agent_run
as_tibble.agent_run <- function(x, ..., level = c("utterance","event","call","tool","state")) {
  valid <- c("utterance","event","call","tool","state")
  # The generic passes a positional level through `...`.
  if (missing(level)) {
    dots <- list(...)
    nm <- names(dots)
    cand <- dots[if (is.null(nm)) seq_along(dots) else which(!nzchar(nm))]
    hit <- Find(function(v) is.character(v) && length(v) == 1L && v %in% valid, cand)
    if (!is.null(hit)) level <- hit
  }
  level <- match.arg(level)
  switch(level,
    event     = .run_events(x),
    call      = .run_calls(x),
    tool      = .run_tools(x),
    state     = .run_state(x),
    utterance = .run_utterances(x))
}

# event level: the full span store as a flat tibble.
.run_events <- function(x) {
  cols <- function(s, k, default) { v <- s[[k]]; if (is.null(v) || length(v) != 1L) default else v }
  if (!length(x$spans)) {
    return(tibble::tibble(
      run_id = character(0), span_id = character(0), parent_id = character(0),
      event_type = character(0), status = character(0),
      started_at = as.POSIXct(character(0)), ended_at = as.POSIXct(character(0)),
      duration_s = numeric(0), tokens_sent = integer(0), tokens_received = integer(0),
      tool = character(0), agent_id = character(0),
      response_id = character(0), note = character(0)))
  }
  do.call(rbind, lapply(x$spans, function(s) tibble::tibble(
    run_id = s$run_id %||% x$run_id,
    span_id = cols(s, "span_id", NA_character_),
    parent_id = cols(s, "parent_id", NA_character_),
    event_type = cols(s, "event_type", NA_character_),
    status = cols(s, "status", NA_character_),
    started_at = s$started_at %||% as.POSIXct(NA),
    ended_at = s$ended_at %||% as.POSIXct(NA),
    duration_s = cols(s, "duration_s", NA_real_),
    tokens_sent = cols(s, "tokens_sent", NA_integer_),
    tokens_received = cols(s, "tokens_received", NA_integer_),
    tool = cols(s, "tool", NA_character_),
    agent_id = cols(s, "agent_id", NA_character_),
    response_id = cols(s, "response_id", NA_character_),
    note = cols(s, "note", NA_character_))))
}

.run_calls <- function(x) {
  recs <- list()
  for (s in x$spans) {
    if (identical(s$event_type, "call")) {
      rr <- s$meta$record
      if (!.usable_record(rr)) {
        stop(sprintf("Call span '%s' has no readable response record.%s",
                     s$span_id %||% "unknown",
                     if (!is.null(s$meta$record_error)) paste0(" ", s$meta$record_error) else ""),
             call. = FALSE)
      }
      rr$run_id <- s$run_id %||% x$run_id
      rr$span_id <- s$span_id
      rr$agent_id <- s$agent_id
      recs[[length(recs) + 1L]] <- rr
    }
  }
  if (!length(recs)) {
    base <- LLMR::llm_response_record(simpleError("none"))[0, , drop = FALSE]
    base$run_id <- character(0); base$span_id <- character(0); base$agent_id <- character(0)
    return(base)
  }
  .bind_records(recs)
}

# Response records can have different columns. Fill a missing column with
# NA of the type used in the other records.
.bind_records <- function(recs) {
  cols <- unique(unlist(lapply(recs, names), use.names = FALSE))
  family <- function(v) {
    if (is.logical(v) && all(is.na(v))) return(NA_character_)
    if (inherits(v, c("POSIXt", "Date", "difftime"))) return(class(v)[1])
    if (is.factor(v) || is.character(v)) return("character")
    if (is.logical(v) || is.integer(v) || is.double(v)) return("numeric")
    class(v)[1]
  }
  for (cn in cols) {
    present <- Filter(Negate(is.null), lapply(recs, function(r) r[[cn]]))
    fams <- unique(stats::na.omit(vapply(present, family, character(1))))
    if (length(fams) > 1L) {
      stop(sprintf("Call records store column '%s' with incompatible types (%s).",
                   cn, paste(fams, collapse = ", ")), call. = FALSE)
    }
    typed <- Filter(function(v) !is.na(family(v)), present)
    proto <- if (length(typed)) typed[[1]] else present[[1]]
    for (i in seq_along(recs)) {
      if (is.null(recs[[i]][[cn]])) {
        recs[[i]][[cn]] <- proto[NA_integer_][rep(1L, nrow(recs[[i]]))]
      }
    }
  }
  out <- do.call(rbind, lapply(recs, function(r) r[, cols, drop = FALSE]))
  rownames(out) <- NULL
  tibble::as_tibble(out)
}

.usable_record <- function(x) {
  is.data.frame(x) && nrow(x) == 1L && "success" %in% names(x) &&
    is.logical(x$success)
}

# tool level: tool spans expanded with governance metadata.
.run_tools <- function(x) {
  rows <- list()
  for (s in x$spans) {
    if (!identical(s$event_type %||% "", "tool")) next
    m <- s$meta %||% list()
    rows[[length(rows) + 1L]] <- tibble::tibble(
      run_id = s$run_id %||% x$run_id, span_id = s$span_id, agent_id = s$agent_id,
      round = m$round %||% NA_integer_, name = s$tool %||% NA_character_,
      arguments = m[["arguments"]] %||% NA_character_,
      result = m[["result"]] %||% s$note %||% NA_character_,
      status = s$status %||% NA_character_,
      duration_s = s$duration_s %||% NA_real_,
      ts = s$started_at %||% as.POSIXct(NA))
  }
  if (!length(rows)) {
    return(tibble::tibble(
      run_id = character(0), span_id = character(0), agent_id = character(0),
      round = integer(0), name = character(0),
      arguments = character(0), result = character(0),
      status = character(0), duration_s = numeric(0), ts = as.POSIXct(character(0))))
  }
  do.call(rbind, rows)
}

# A completed run uses its saved memory snapshot. A bare Agent uses its
# current memory.
.run_state <- function(x) {
  st <- x$snapshot$state
  if (is.data.frame(st)) {
    st$run_id <- rep(x$run_id, nrow(st))
    return(st)
  }
  .state_of_agents(x$agents %||% list(), x$run_id)
}

# Internal: the memory transcripts of `agents`, one row per message.
.state_of_agents <- function(agents, run_id) {
  rows <- list()
  for (a in agents) {
    tr <- a$transcript()
    if (is.null(tr) || !nrow(tr)) next
    for (i in seq_len(nrow(tr))) {
      rows[[length(rows) + 1L]] <- tibble::tibble(
        run_id = run_id, agent_id = a$id(), name = a$name, role = "memory",
        message_index = i, msg_role = tr$role[i], content = tr$content[i])
    }
  }
  if (!length(rows)) {
    return(tibble::tibble(
      run_id = character(0), agent_id = character(0), name = character(0),
      role = character(0), message_index = integer(0), msg_role = character(0),
      content = character(0)))
  }
  do.call(rbind, rows)
}

# utterance level: kind-specific transcript rows unioned to a stable schema.
.run_utterances <- function(x) {
  empty <- tibble::tibble(
    run_id = character(0), turn = integer(0), speaker = character(0),
    role = character(0), text = character(0), phase = character(0),
    question_id = integer(0), call_id = character(0), ts = as.POSIXct(character(0)))
  u <- x$utterances
  if (is.null(u) || !nrow(u)) return(empty)
  # fill any missing stable columns with typed NA, keep column order
  for (nm in names(empty)) if (!nm %in% names(u)) u[[nm]] <- empty[[nm]][NA_integer_][seq_len(nrow(u))]
  u$run_id <- x$run_id
  tibble::as_tibble(u[, names(empty), drop = FALSE])
}

# Build utterance rows from a (role, content) memory transcript (chat agent).
#' @keywords internal
#' @noRd
.utterances_from_transcript <- function(tr, speaker, rid) {
  if (is.null(tr) || !nrow(tr)) return(NULL)
  tibble::tibble(
    run_id = rid, turn = seq_len(nrow(tr)),
    speaker = ifelse(tr$role == "assistant", speaker, tr$role),
    role = tr$role, text = tr$content,
    phase = NA_character_, question_id = NA_integer_,
    call_id = NA_character_, ts = as.POSIXct(NA))
}

# Shared transcripts label each turn as "speaker" because message roles
# depend on whose turn the model is taking.
#' @keywords internal
#' @noRd
.utterances_from_dialogue <- function(transcript, rid) {
  if (is.null(transcript) || !nrow(transcript)) return(NULL)
  phase <- if ("phase" %in% names(transcript)) as.character(transcript$phase)
           else if ("round" %in% names(transcript)) paste0("round_", transcript$round)
           else NA_character_
  qid <- if ("question_id" %in% names(transcript)) as.integer(transcript$question_id) else NA_integer_
  tibble::tibble(
    run_id = rid,
    turn = if ("turn" %in% names(transcript)) as.integer(transcript$turn) else seq_len(nrow(transcript)),
    speaker = as.character(transcript$speaker),
    role = "speaker",
    text = as.character(transcript$text),
    phase = phase, question_id = qid,
    call_id = NA_character_, ts = as.POSIXct(NA))
}

# ---- print ------------------------------------------------------------------

#' @export
print.agent_run <- function(x, ...) {
  n_calls <- length(Filter(function(s) identical(s$event_type %||% "", "call"), x$spans))
  n_tools <- length(Filter(function(s) identical(s$event_type %||% "", "tool"), x$spans))
  cat(sprintf("<agent_run %s | kind=%s | %d agent(s) | %d call(s), %d tool call(s)>\n",
              x$run_id, x$kind, nrow(x$participants), n_calls, n_tools))
  if (nrow(x$participants)) {
    cat("  agents: ", paste(x$participants$name, collapse = ", "), "\n", sep = "")
  }
  cat("  levels: as_tibble(run, 'utterance'|'event'|'call'|'tool'|'state')\n")
  invisible(x)
}
