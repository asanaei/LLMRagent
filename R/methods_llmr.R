# Diagnostics use LLMR::llm_usage() on the recorded calls. Unreadable
# tables give NA counts and a warning.

#' Inspect a study and clear chat memory
#'
#' [diagnostics()] returns counts for analysis. [report()] returns a
#' description of the study. Both use [LLMR::llm_usage()] to summarize
#' call records for an [Agent] or a run from [as_agent_run()].
#' [reset()] clears an agent's chat memory.
#'
#' @name llmragent-methods
#' @importFrom LLMR diagnostics report reset
NULL

# These generics are available when only LLMRagent is attached.

#' @importFrom LLMR diagnostics
#' @export
LLMR::diagnostics

#' @importFrom LLMR report
#' @export
LLMR::report

#' @importFrom LLMR reset
#' @export
LLMR::reset

# ---- diagnostics ------------------------------------------------------------

#' Summarize an agent run
#'
#' `n_calls` counts rows in the call table. Check `n_unknown_tokens` before
#' reading a zero as no usage. It counts rows with missing token counts.
#' [LLMR::llm_usage()] fills in a missing total when it has both the input
#' and output counts. It excludes skipped rows from `n_unknown_tokens`.
#' [LLMR::llm_mutate()] can send several rows in one request and record
#' token counts once for the group. `n_unknown_tokens` skips rows marked
#' as the second or later row in that request (`rowpack_row > 1`).
#'
#' If a table cannot be read, the function warns and gives `NA` for the
#' figures that depend on it. An empty call table gives zero calls and
#' zero token totals. The success rate is `NA`.
#' `duration_s` adds the recorded call durations. It is `NA` if no call
#' reported a duration and the table has at least one call.
#' An agent's `$usage()` also counts calls to summarize or search [memory].
#' These calls appear only in the event table.
#'
#' @param x An `agent_run` or an [Agent]. Convert other results with
#'   [as_agent_run()] first.
#' @param ... Unused.
#' @return A one-row tibble with the following columns.
#'   \describe{
#'     \item{`run_id`, `kind`}{Run identifier and kind.}
#'     \item{`n_calls`, `n_ok`, `n_failed`, `ok_rate`}{
#'       Call counts and success rate.}
#'     \item{`n_truncated`, `n_filtered`}{Counts of recorded finish reasons.}
#'     \item{`tokens_sent`, `tokens_received`, `tokens_total`,
#'       `reasoning_tokens`}{
#'       Token sums from [LLMR::llm_usage()].}
#'     \item{`n_tool_calls`}{Rows in the tool view.}
#'     \item{`n_blocked`}{Events with status `"blocked"` or `"stopped"`.}
#'     \item{`duration_s`}{Sum of available call durations in seconds.}
#'     \item{`n_unknown_tokens`}{Calls whose sent, received, or total count
#'       is missing, as defined by [LLMR::llm_usage()].}
#'   }
#' @examples
#' a <- agent("Aria", LLMR::llm_config("groq", "openai/gpt-oss-20b"), quiet = TRUE)
#' diagnostics(a)
#'
#' \dontrun{
#' a$chat("Hello")
#' diagnostics(a)
#' }
#' @seealso [report()], [LLMR::llm_usage()]
#' @exportS3Method LLMR::diagnostics agent_run
diagnostics.agent_run <- function(x, ...) {
  run <- as_agent_run(x)
  extracted <- .read_run_level(run, "call")
  calls <- extracted$data
  u <- .call_usage(extracted)
  tools <- .read_run_level(run, "tool")
  events <- .read_run_level(run, "event")
  n_blocked <- NA_integer_
  if (is.null(events$error)) {
    if ("status" %in% names(events$data)) {
      n_blocked <- sum(events$data$status %in% c("blocked", "stopped"))
    } else if (!nrow(events$data)) {
      n_blocked <- 0L
    } else {
      warning("The 'event' level could not be summarized. Missing status column.", call. = FALSE)
    }
  }
  # Stored response records use duration_s; llm_usage() reads duration.
  # Sum the available response-record durations here.
  duration <- tryCatch({
    if (is.null(calls)) NA_real_ else if (!nrow(calls)) 0 else
      if (!"duration_s" %in% names(calls) || all(is.na(calls$duration_s))) NA_real_ else
        sum(calls$duration_s, na.rm = TRUE)
  }, error = function(e) {
    warning("The 'call' level durations could not be summarized. duration_s is NA. ",
            conditionMessage(e), call. = FALSE)
    NA_real_
  })
  tibble::tibble(
    run_id = run$run_id, kind = run$kind,
    n_calls = u$n, n_ok = u$n_ok, n_failed = u$n_failed, ok_rate = u$ok_rate,
    n_truncated = u$n_truncated, n_filtered = u$n_filtered,
    tokens_sent = u$sent_tokens, tokens_received = u$rec_tokens,
    tokens_total = u$total_tokens, reasoning_tokens = u$reasoning_tokens,
    n_tool_calls = if (is.null(tools$error)) as.integer(nrow(tools$data)) else NA_integer_,
    n_blocked = as.integer(n_blocked), duration_s = duration,
    n_unknown_tokens = u$n_unknown_tokens)
}

# Keep extraction failures separate from valid empty views.
.read_run_level <- function(run, level) {
  tryCatch(list(data = tibble::as_tibble(as_tibble(run, level = level)), error = NULL),
    error = function(e) {
      msg <- sprintf("The '%s' level could not be read. Values that depend on it are NA. %s",
                     level, conditionMessage(e))
      warning(msg, call. = FALSE)
      list(data = NULL, error = msg)
    })
}

.usage_na <- function(n = NA_integer_) {
  tibble::tibble(
    n = as.integer(n), n_ok = NA_integer_, n_failed = NA_integer_, ok_rate = NA_real_,
    n_truncated = NA_integer_, n_filtered = NA_integer_, sent_tokens = NA_integer_,
    rec_tokens = NA_integer_, total_tokens = NA_integer_, reasoning_tokens = NA_integer_,
    cached_tokens = NA_integer_, n_unknown_tokens = NA_integer_, duration_s = NA_real_)
}

.call_usage <- function(extracted) {
  if (!is.null(extracted$error)) return(.usage_na())
  calls <- extracted$data
  tryCatch(LLMR::llm_usage(calls), error = function(e) {
    warning("Call usage could not be summarized. Usage statistics are NA. ",
            conditionMessage(e), call. = FALSE)
    .usage_na(nrow(calls))
  })
}

#' @rdname diagnostics.agent_run
#' @exportS3Method LLMR::diagnostics Agent
diagnostics.Agent <- function(x, ...) {
  diagnostics.agent_run(as_agent_run(x), ...)
}

#' Summarize experiment cells
#'
#' The function counts failed cells using the `error` column.
#' `total_duration_s` is the sum of cell durations, which can overlap
#' when cells run in parallel. If `rep` is present, `n_conditions` is the
#' row count divided by the number of distinct replication numbers. Use
#' the complete experiment for this calculation.
#'
#' @param x An [agent_experiment()] result (a tibble of class
#'   `agent_experiment`).
#' @param ... Unused.
#' @return A one-row tibble with `n_cells`, `n_failed`, `n_ok`,
#'   `failure_rate`, `total_duration_s`, and (when a `rep` column is present)
#'   `n_conditions` and `reps`.
#' @seealso [agent_experiment()], [report()]
#' @exportS3Method LLMR::diagnostics agent_experiment
diagnostics.agent_experiment <- function(x, ...) {
  n_cells <- nrow(x)
  err <- if ("error" %in% names(x)) x$error else rep(NA_character_, n_cells)
  n_failed <- sum(!is.na(err))
  n_ok <- n_cells - n_failed
  dur <- if ("duration" %in% names(x)) x$duration else rep(NA_real_, n_cells)

  out <- tibble::tibble(
    n_cells          = as.integer(n_cells),
    n_failed         = as.integer(n_failed),
    n_ok             = as.integer(n_ok),
    failure_rate     = if (n_cells) n_failed / n_cells else NA_real_,
    total_duration_s = sum(dur, na.rm = TRUE)
  )
  if ("rep" %in% names(x)) {
    reps <- length(unique(stats::na.omit(x$rep)))
    out$n_conditions <- if (reps > 0L) as.integer(n_cells / reps) else NA_integer_
    out$reps <- as.integer(reps)
  }
  out
}

# ---- report -----------------------------------------------------------------

#' Describe an agent run for a methods section
#'
#' The report identifies the run and its participants, uses [LLMR::report()]
#' to summarize the call table, and notes missing token counts. If a step
#' fails, the function warns and describes what it could not report.
#'
#' @param x An `agent_run` or an [Agent]. Convert other results with
#'   [as_agent_run()] first.
#' @param ... May include `task`, a one-clause description of what the model
#'   was asked to do. It appears in the methods paragraph when the run
#'   includes model calls.
#' @param limits_note The default, `FALSE`, omits the closing note. Use `TRUE`
#'   for a note about simulated populations or supply a string of your own.
#' @return An `agent_report` character vector. Its print method uses `cat()`
#'   to print the lines.
#' @examples
#' a <- agent("Aria", LLMR::llm_config("groq", "openai/gpt-oss-20b"), quiet = TRUE)
#' report(a, limits_note = "This pilot tests the wording of survey questions.")
#'
#' \dontrun{
#' a$chat("Hello")
#' report(a, task = "to answer a factual question")
#' }
#' @seealso [diagnostics()], [LLMR::report()]
#' @exportS3Method LLMR::report agent_run
report.agent_run <- function(x, ..., limits_note = FALSE) {
  run <- as_agent_run(x)
  dots <- list(...)
  task <- dots$task %||% NULL

  agents <- run$participants$name %||% character(0)
  agents <- stats::na.omit(as.character(agents))
  agent_line <- if (length(agents)) paste(agents, collapse = ", ") else "(none recorded)"

  header <- c(
    sprintf("Agentic run: kind = %s, run_id = %s.", run$kind, run$run_id),
    sprintf("Agents (%d): %s.", length(agents), agent_line),
    paste0("Workflow: ", .workflow_summary(run), ".")
  )

  extracted <- .read_run_level(run, "call")
  if (!is.null(extracted$error)) {
    methods <- paste("Methods text is unavailable because the call records could not be read.",
                     extracted$error)
  } else {
    calls <- extracted$data
    class(calls) <- unique(c("llmr_experiment", class(calls)))
    methods <- tryCatch(LLMR::report(calls, task = task), error = function(e) {
      msg <- paste("Methods text could not be generated from the call records.", conditionMessage(e))
      warning(msg, call. = FALSE)
      msg
    })
    unknown <- .call_usage(extracted)$n_unknown_tokens
    if (!is.na(unknown) && unknown > 0L) methods <- c(methods, sprintf(
      "%d call record(s) lack a sent, received, or total token count. The token sums include reported counts only.", unknown))
  }

  body <- c(header, "", methods)
  if (isTRUE(limits_note)) {
    limits_note <- paste0(
      "These results are model-conditioned; they are not estimates of a human ",
      "population without external human validation.")
  }
  if (!isFALSE(limits_note)) {
    if (!is.character(limits_note) || length(limits_note) != 1L || is.na(limits_note))
      stop("`limits_note` must be TRUE, FALSE, or one string.", call. = FALSE)
    body <- c(body, "", limits_note)
  }

  structure(body, class = "agent_report")
}

#' @rdname report.agent_run
#' @exportS3Method LLMR::report Agent
report.Agent <- function(x, ...) {
  report.agent_run(as_agent_run(x), ...)
}

# Compact one-line description of how the run was orchestrated, from its design.
#' @keywords internal
#' @noRd
.workflow_summary <- function(run) {
  d <- run$design %||% list()
  if (!length(d)) return(run$kind %||% "single run")
  scalar <- function(v) {
    if (is.null(v) || !length(v)) return(NULL)
    if (length(v) == 1L && (is.atomic(v))) return(as.character(v))
    if (is.atomic(v)) return(paste0("[", length(v), "]"))
    NULL
  }
  parts <- character(0)
  for (nm in names(d)) {
    s <- scalar(d[[nm]])
    if (!is.null(s)) parts <- c(parts, paste0(nm, " = ", s))
  }
  if (!length(parts)) return(run$kind %||% "single run")
  paste(parts, collapse = "; ")
}

#' Draft a short report for an agent experiment
#'
#' The report counts cells and failures for the whole experiment and
#' for each condition. It groups rows by all columns except `result`,
#' `error`, `duration` and `rep`.
#'
#' @param x An [agent_experiment()] result (a tibble of class `agent_experiment`).
#' @param ... Unused.
#' @return An object of class `agent_report` (a character vector with a print
#'   method).
#' @seealso [diagnostics()], [agent_experiment()]
#' @exportS3Method LLMR::report agent_experiment
report.agent_experiment <- function(x, ...) {
  n_cells <- nrow(x)
  err <- if ("error" %in% names(x)) x$error else rep(NA_character_, n_cells)
  n_failed <- sum(!is.na(err))

  header <- sprintf("Agent experiment: %d cell(s), %d failed.", n_cells, n_failed)

  design_cols <- setdiff(names(x), c("result", "error", "duration", "rep"))
  breakdown <- character(0)
  if (length(design_cols) && n_cells) {
    grp <- tryCatch(.experiment_breakdown(x, design_cols, err),
                    error = function(e) character(0))
    if (length(grp)) breakdown <- c("Per condition:", grp)
  }

  body <- c(header, if (length(breakdown)) c("", breakdown))
  structure(body, class = "agent_report")
}

#' @keywords internal
#' @noRd
.experiment_breakdown <- function(x, design_cols, err) {
  keys <- do.call(paste, c(lapply(design_cols, function(cn) {
    paste0(cn, "=", as.character(x[[cn]]))
  }), sep = ", "))
  idx <- split(seq_len(nrow(x)), keys)
  vapply(names(idx), function(k) {
    rows <- idx[[k]]
    sprintf("  - %s: %d cell(s), %d failed", k, length(rows),
            sum(!is.na(err[rows])))
  }, character(1), USE.NAMES = FALSE)
}

#' @exportS3Method print agent_report
print.agent_report <- function(x, ...) {
  cat(paste(unclass(x), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

# ---- reset ------------------------------------------------------------------

#' Clear an agent's memory
#'
#' `reset(a)` calls `a$reset()`. It clears chat memory and keeps the
#' agent's identity, its record of past calls and its budget counters. Build separate agents
#' for independent trials.
#'
#' @param x An [Agent].
#' @param ... Unused.
#' @return The agent, invisibly.
#' @seealso [Agent]
#' @examples
#' \dontrun{
#' a <- agent("Aria", LLMR::llm_config("groq", "openai/gpt-oss-20b"))
#' a$chat("Remember the number 7.")
#' LLMR::reset(a)        # same as a$reset()
#' }
#' @exportS3Method LLMR::reset Agent
reset.Agent <- function(x, ...) {
  x$reset()
  invisible(x)
}
