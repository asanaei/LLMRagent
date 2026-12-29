#' Give an agent an R function with limits
#'
#' The model can ask the agent to call `fn`. You can require approval
#' and limit how often the function runs. The `side_effects` setting
#' describes the function without restricting what the R code can do.
#'
#' Use the `"tool"` table from [as_agent_run()] to see the
#' arguments and results. Some fields, including duration, can be `NA`.
#'
#' @param fn The R function given to the agent. It is called with the model's
#'   arguments by name, exactly as in [LLMR::llm_tool()].
#' @param name Tool name shown to the model.
#' @param description One or two sentences for the model.
#' @param parameters A named list of JSON-Schema properties, or a full schema
#'   object (as in [LLMR::llm_tool()]).
#' @param required Names of required arguments. A full schema supplies
#'   its own requirements.
#' @param side_effects Use `"read"` (the default), `"write"`, `"external"`
#'   for a network or service call, or `"none"`.
#' @param requires_approval Set this to `TRUE` to pause before each call
#'   and wait for a human decision. See [human_gate()].
#' @param timeout_s Optional elapsed-time limit per call (seconds). For timed
#'   calls, `callr` starts a separate R process, which is terminated at the limit.
#' @param max_calls Maximum calls to this tool object. The default is
#'   unlimited. Each call beyond the limit returns a refusal message.
#'   Agents that share a tool also share its counter.
#'   Build a separate tool in each experiment cell for independent limits.
#' @param max_bytes Maximum size of the result text in bytes,
#'   including any truncation marker. The limit does not apply to the
#'   refusal message for `max_calls`.
#' @return An object of class `agent_tool` and `llmr_tool`, with its rules
#'   and settings in the `governance` field.
#' @seealso [LLMR::llm_tool()], [guardrail()], [human_gate()]
#' @examples
#' lookup <- agent_tool(
#'   function(city) unname(c(Chicago = 12, Detroit = 8)[city]),
#'   name = "sample_size",
#'   description = "Sample size by city in a pilot survey.",
#'   parameters = list(city = list(type = "string")),
#'   side_effects = "read", max_calls = 5
#' )
#' @export
agent_tool <- function(fn, name, description, parameters = NULL, required = NULL,
                       side_effects = c("read", "write", "external", "none"),
                       requires_approval = FALSE,
                       timeout_s = NULL, max_calls = Inf, max_bytes = Inf) {
  stopifnot(is.function(fn))
  side_effects <- match.arg(side_effects)
  if (!rlang::is_bool(requires_approval))
    stop("requires_approval must be TRUE or FALSE.", call. = FALSE)
  .check_tool_bytes(max_bytes)
  if (!is.null(timeout_s) && is.null(.agent_tool_timeout_backend())) {
    stop("`timeout_s` requires the 'callr' package.", call. = FALSE)
  }
  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L
  gov <- list(side_effects = side_effects,
              requires_approval = requires_approval,
              timeout_s = timeout_s, max_calls = max_calls,
              max_bytes = max_bytes, state = state)

  wrapped <- function(...) {
    args <- list(...)
    state$n_calls <- state$n_calls + 1L
    if (state$n_calls > max_calls) {
      return(sprintf("BLOCKED: tool '%s' exceeded max_calls = %s.", name,
                     format(max_calls)))
    }
    res <- if (!is.null(timeout_s)) {
      log <- LLMR::llm_log_active()
      # The caller waits for this child. With reuse, hand it the current
      # position in the log and take back the position after its calls.
      reuse <- isTRUE(log$reuse) || identical(log$reuse, "only")
      if (reuse) {
        log <- LLMR::llm_log_disable()
        returned <- FALSE
        on.exit({
          LLMR::llm_log_enable(log)
          if (!returned) warning("The timed tool did not return its log position. ",
                                 "Reuse resumes where the tool started.", call. = FALSE)
        })
      } else if (isTRUE(log$active)) {
        # Only the owner collects completed files. A tool inside a parallel
        # cell must leave that cell's own log open.
        on.exit(LLMR::llm_log_active())
      }
      tryCatch({
        result <- callr::r(
          function(fn, args, log, reuse) {
            if (reuse) {
              LLMR::llm_log_enable(log)
              value <- tryCatch(do.call(fn, args),
                                error = function(e) paste0("ERROR: ", conditionMessage(e)))
              return(list(value = value, log = LLMR::llm_log_disable()))
            }
            if (isTRUE(log$active)) {
              LLMR::llm_log_enable(log)
              on.exit(LLMR::llm_log_disable())
            }
            do.call(fn, args)
          },
          args = list(fn = fn, args = args, log = log, reuse = reuse),
          timeout = timeout_s, spinner = FALSE)
        if (reuse) {
          log <- result$log
          returned <- TRUE
          result$value
        } else result
      },
        callr_timeout_error = function(e)
          sprintf("BLOCKED: tool '%s' timed out after %ss.", name, timeout_s),
        error = function(e) paste0("ERROR: ", conditionMessage(e)))
    } else {
      tryCatch(do.call(fn, args), error = function(e) paste0("ERROR: ", conditionMessage(e)))
    }
    out <- if (is.character(res) && length(res) == 1L) res else
      tryCatch(as.character(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null", digits = 17)),
               error = function(e) paste(utils::capture.output(print(res)), collapse = "\n"))
    .limit_tool_result(out, max_bytes)
  }

  tool <- LLMR::llm_tool(wrapped, name = name, description = description,
                         parameters = parameters, required = required)
  tool$governance <- gov
  class(tool) <- unique(c("agent_tool", class(tool)))
  tool
}

.check_tool_bytes <- function(max_bytes) {
  if (!is.numeric(max_bytes) || length(max_bytes) != 1L || is.na(max_bytes) || max_bytes < 0)
    stop("max_bytes must be a nonnegative number or Inf.", call. = FALSE)
}

# Keep the truncation marker inside the byte limit.
.limit_tool_result <- function(out, max_bytes) {
  if (!is.finite(max_bytes) || nchar(out, type = "bytes") <= max_bytes) return(out)
  truncate_bytes <- function(x, limit) {
    limit <- max(0L, as.integer(floor(limit)))
    if (!limit || !nzchar(x)) return("")
    keep <- substr(x, 1L, min(nchar(x), limit))
    while (nchar(keep, type = "bytes") > limit) {
      chars <- nchar(keep)
      next_chars <- floor(as.double(chars) * limit / nchar(keep, type = "bytes"))
      if (next_chars >= chars) next_chars <- chars - 1L
      keep <- if (next_chars > 0L) substr(keep, 1L, next_chars) else ""
    }
    keep
  }

  marker <- truncate_bytes(" [truncated]", max_bytes)
  keep <- truncate_bytes(out, max_bytes - nchar(marker, type = "bytes"))
  paste0(keep, marker)
}

#' @keywords internal
#' @noRd
.agent_tool_timeout_backend <- function() {
  if (requireNamespace("callr", quietly = TRUE)) "callr" else NULL
}

# Internal: the governance record for a tool (or a default for a plain
# llm_tool, which is treated as an unguarded external tool).
#' @keywords internal
#' @noRd
.tool_governance <- function(tool) {
  gov <- tool$governance %||% attr(tool, "governance")
  if (is.null(gov)) {
    return(list(side_effects = "external", requires_approval = FALSE,
                timeout_s = NULL, max_calls = Inf, max_bytes = Inf))
  }
  gov
}
