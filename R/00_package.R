#' Language model agents for research
#'
#' Create an [agent()] with a model configuration from [LLMR::llm_config()].
#' Use [conversation()] for a shared discussion or [interview()] for a
#' series of questions. [agent_experiment()] repeats a procedure across
#' conditions and keeps a result or an error for each replication.
#'
#' [as_agent_run()] collects a study's records for [diagnostics()] and
#' [report()]. Call [LLMR::llm_log_enable()] before the study to record
#' the messages and the provider's replies.
#'
#' @keywords internal
#' @importFrom rlang %||%
#' @importFrom R6 R6Class
"_PACKAGE"

utils::globalVariables(c("speaker", "turn", "text"))

# Render dialogue for moderator and judge calls, summaries, and flat messages.
.render_dialogue <- function(transcript) {
  if (!nrow(transcript)) return("")
  paste(sprintf("%s: %s", transcript$speaker, transcript$text), collapse = "\n\n")
}

# Validate replacements before the first call. Only slots in the original
# entry are available, and text inserted into a slot is never parsed again.
.prompt_slot <- "\\{\\{[^{}]*\\}\\}"

.prompt_templates <- function(overrides, ...) {
  defaults <- list(...)
  if (is.null(overrides) || identical(overrides, list())) return(defaults)
  keys <- names(overrides)
  if (!is.list(overrides) || is.null(keys) || anyNA(keys) ||
      any(!nzchar(keys)) || anyDuplicated(keys)) {
    stop("`prompt_templates` must be a named list with unique names.", call. = FALSE)
  }
  slots <- function(s) regmatches(s, gregexpr(.prompt_slot, s))[[1]]
  for (key in keys) {
    if (!key %in% names(defaults))
      stop("Unknown template '", key, "'. Choose from ",
           paste(names(defaults), collapse = ", "), ".", call. = FALSE)
    value <- overrides[[key]]
    if (!is.character(value) || length(value) != 1L || is.na(value))
      stop("Template '", key, "' must be one string.", call. = FALSE)
    unknown <- setdiff(slots(value), slots(defaults[[key]]))
    if (length(unknown))
      stop("Unknown placeholder ", unknown[1], " in template '", key, "'.",
           call. = FALSE)
    defaults[[key]] <- unname(value)
  }
  defaults
}

.prompt_text <- function(template, ...) {
  matches <- gregexpr(.prompt_slot, template)
  slots <- regmatches(template, matches)[[1]]
  keys <- substring(slots, 3L, nchar(slots) - 2L)
  values <- list(...)
  regmatches(template, matches) <- list(vapply(keys, function(k)
    paste0(values[[k]]), character(1)))
  template
}

.dialogue_heading <- "Dialogue so far:"

# "roleflip" renders the speaker's earlier turns as assistant messages and
# other speakers' turns as labeled user messages. "flat" puts the transcript
# in one user message.
.msg_mode <- function(mode = NULL) {
  m <- mode %||% getOption("LLMRagent.msg_mode", "roleflip")
  m <- match.arg(as.character(m), c("roleflip", "flat"))
  m
}

# A supplied message mode overrides the session setting for this call.
.with_msg_mode <- function(msg_mode, code) {
  resolved <- .msg_mode(msg_mode)
  old <- getOption("LLMRagent.msg_mode")
  options(LLMRagent.msg_mode = resolved)
  on.exit(options(LLMRagent.msg_mode = old), add = TRUE)
  force(code)
}

# The persona and role go in the system message. The current turn cue goes
# in the last user message.
.dialogue_messages <- function(transcript, speaker, sys = NULL, turn = NULL,
                               mode = NULL, heading = .dialogue_heading) {
  mode <- .msg_mode(mode)
  if (identical(mode, "flat")) {
    usr <- if (nrow(transcript)) {
      paste0(heading, "\n\n", .render_dialogue(transcript),
             if (!is.null(turn)) paste0("\n\n", turn) else "")
    } else {
      turn %||% ""
    }
    out <- list()
    if (!is.null(sys) && nzchar(sys)) out <- c(out, list(list(role = "system", content = sys)))
    c(out, list(list(role = "user", content = usr)))
  } else {
    LLMR::transcript_as_messages(
      transcript  = transcript[, c("speaker", "text"), drop = FALSE],
      speaker     = speaker,
      system      = sys,
      instruction = turn
    )
  }
}

.check_config <- function(config, arg = "config") {
  if (!inherits(config, "llm_config")) {
    stop(sprintf("`%s` must be an LLMR::llm_config() object.", arg), call. = FALSE)
  }
  invisible(config)
}

# Like LLMR, recognize an embedding config by its flag or model name.
.check_embed_config <- function(config, arg = "embed_config") {
  .check_config(config, arg)
  is_embed <- isTRUE(config$embedding) ||
    (is.null(config$embedding) &&
       grepl("embedding", config$model %||% "", ignore.case = TRUE))
  if (!is_embed) {
    stop(sprintf(paste0(
      "`%s` must be an embedding config (e.g. llm_config(..., embedding ",
      "= TRUE) or a model whose name contains \"embedding\")."), arg),
      call. = FALSE)
  }
  invisible(config)
}

.add_na0 <- function(a, b) {
  b <- suppressWarnings(as.integer(b %||% 0L))
  if (length(b) != 1L || is.na(b)) b <- 0L
  a + b
}
