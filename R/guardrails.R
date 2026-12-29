# A guardrail records its verdict before a blocking failure stops the run.

#' Define a guardrail
#'
#' A guardrail checks user text, a model reply or a tool call. The
#' agent records the decision even when the check stops the run.
#' A tool check can prevent an action before it runs. A later check
#' can inspect the result but cannot undo the action.
#'
#' @param name A short label for the guardrail (appears in events).
#' @param check A function of `payload` and `context`. Return `TRUE` to pass
#'   or a reason as text to fail. Input and output checks receive text.
#'   Tool checks receive a list with `name`, `arguments` and `result`.
#'   The context gives the agent name and stage. For tools it also gives
#'   the phase. In `"pre"`, arguments are a list and the result is `NULL`.
#'   In `"post"`, arguments are JSON text and the result is available.
#' @param on_fail The default `"block"` stops the run with
#'   `llmragent_guardrail_block`. Use `"warn"` to continue with a warning
#'   or `"flag"` to record the result without a warning.
#' @param stage Choose `"input"`, `"output"` or `"tool"`.
#' @return An object of class `agent_guardrail`.
#' @seealso [guardrails()], [agent()]
#' @examples
#' no_pii <- guardrail(
#'   "no_ssn",
#'   function(payload, context) {
#'     if (grepl("\\b\\d{3}-\\d{2}-\\d{4}\\b", payload)) "contains an SSN" else TRUE
#'   },
#'   stage = "input"
#' )
#' @export
guardrail <- function(name, check,
                      on_fail = c("block", "warn", "flag"),
                      stage = c("input", "output", "tool")) {
  stopifnot(is.character(name), length(name) == 1L, nzchar(name),
            is.function(check))
  on_fail <- match.arg(on_fail)
  stage <- match.arg(stage)
  structure(list(name = name, check = check, on_fail = on_fail, stage = stage),
            class = "agent_guardrail")
}

#' Collect guardrails
#'
#' Use `agent(..., guardrails = guardrails(...))` to attach one or more
#' [guardrail()] objects to an [agent()].
#'
#' @param ... [guardrail()] objects.
#' @return An object of class `agent_guardrails` (a list).
#' @seealso [guardrail()]
#' @export
guardrails <- function(...) {
  gs <- list(...)
  if (length(gs) == 1L && is.list(gs[[1]]) && !inherits(gs[[1]], "agent_guardrail")) {
    gs <- gs[[1]]
  }
  ok <- vapply(gs, inherits, logical(1), what = "agent_guardrail")
  if (length(gs) && !all(ok)) {
    stop("All arguments to guardrails() must be guardrail() objects.", call. = FALSE)
  }
  structure(gs, class = "agent_guardrails")
}

#' @export
print.agent_guardrail <- function(x, ...) {
  cat(sprintf("<agent_guardrail %s | stage=%s | on_fail=%s>\n",
              x$name, x$stage, x$on_fail))
  invisible(x)
}

#' @export
print.agent_guardrails <- function(x, ...) {
  cat(sprintf("<agent_guardrails | %d check(s)>\n", length(x)))
  for (g in x) cat(sprintf("  - %s (%s, %s)\n", g$name, g$stage, g$on_fail))
  invisible(x)
}

#' @keywords internal
#' @noRd
.guardrail_block <- function(name, stage, reason) {
  rlang::abort(
    message = sprintf("Guardrail '%s' blocked the %s: %s", name, stage, reason),
    class = c("llmragent_guardrail_block", "error", "condition"),
    guardrail = name, stage = stage, reason = reason)
}

# Run the guardrails for one stage over a payload. Returns a list of verdicts
# list(name=, status=, reason=) for event recording; raises on a blocking
# failure. `record` is a function(name, status, reason) the Agent installs to
# emit a guardrail span. Pure otherwise.
#' @keywords internal
#' @noRd
.run_guardrails <- function(gs, stage, payload, context = list(), record = NULL) {
  if (is.null(gs) || !length(gs)) return(invisible(list()))
  context$stage <- stage
  out <- list()
  for (g in gs) {
    if (!identical(g$stage, stage)) next
    verdict <- tryCatch(g$check(payload, context),
                        error = function(e) paste0("guardrail error: ", conditionMessage(e)))
    passed <- isTRUE(verdict)
    reason <- if (passed) NA_character_ else as.character(verdict)[1]
    status <- if (passed) "ok" else switch(g$on_fail,
      block = "blocked", warn = "warned", flag = "flagged")
    if (is.function(record)) record(g$name, status, reason)
    out[[length(out) + 1L]] <- list(name = g$name, status = status, reason = reason)
    if (!passed) {
      if (identical(g$on_fail, "block")) .guardrail_block(g$name, stage, reason)
      if (identical(g$on_fail, "warn")) {
        warning(sprintf("Guardrail '%s' (%s): %s", g$name, stage, reason),
                call. = FALSE)
      }
    }
  }
  invisible(out)
}
