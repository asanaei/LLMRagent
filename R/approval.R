# The agent keeps the executable tools and its policy outside the loop state.
.make_checkpoint <- function(agent, response, text, quiet, started_at) {
  state <- response$tool_loop$state
  loop <- state$loop
  pending <- state$pending[[1L]]
  usage <- agent$usage()
  agent_state <- list(
    name = agent$name, persona = agent$persona_frame() %||% agent$persona,
    config = agent$config, memory = agent$memory$state(), agent_id = agent$id(),
    embed_config = if (is.function(agent$memory$.embed_config)) agent$memory$.embed_config(),
    usage = as.list(usage[c("calls", "tokens_sent", "tokens_received", "tokens_total", "tool_calls", "n_unknown_usage")]),
    started_at = started_at, seconds = usage$seconds, quiet = quiet, budget = agent$budget,
    spans = agent$internal_spans(), guardrails = agent$guardrail_set())

  # The checkpoint format keeps partial Anthropic results in their own field.
  convo <- response$messages
  blocks <- list()
  anthropic <- identical(state$route, "anthropic")
  if (anthropic && length(convo) > length(state$messages)) {
    blocks <- convo[[length(convo)]]$content
    convo <- state$messages
  }
  cp <- structure(list(
    schema = "llmragent_checkpoint/1",
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    agent_state = agent_state, config = agent$config, tools = agent$tools,
    state = state, chat_text = text,
    convo = convo, history = loop$history, round = loop$round,
    is_anthropic = anthropic, result_blocks = blocks,
    agg = list(model_calls = loop$model_calls, sent = loop$sent, rec = loop$rec,
               saw = !is.na(loop$sent) || !is.na(loop$rec),
               tool_calls = loop$tool_calls, n_unknown_usage = loop$n_unknown_usage,
               accounted_model_calls = loop$model_calls, accounted_sent = loop$sent,
               accounted_rec = loop$rec, accounted_tool_calls = loop$tool_calls,
               accounted_unknown_usage = loop$n_unknown_usage),
    max_rounds = state$max_rounds, tries = state$tries, wait_seconds = state$wait_seconds,
    remaining = state$pending, pending = pending, decision = NULL
  ), class = "llmragent_checkpoint")
  cp$binding <- .approval_binding(cp)
  cp
}

# Include the entire queue and tool list. A change to a later tool can
# remove its gate just as a change to the first can replace its action.
.approval_binding <- function(cp) {
  list(pending = cp$pending, queue = cp$state$pending %||% cp$remaining,
       tools = cp$tools, round = cp$round, position = length(cp$history),
       conversation = if (is.null(cp$state)) cp$convo)
}

.pause_for_approval <- function(cp) {
  cp$decision <- cp$authorization <- NULL
  rlang::abort(
    message = sprintf("Tool '%s' requires human approval; run paused. Use approve_tool_call() then resume_run().", cp$pending$name),
    class = c("llmragent_pending_approval", "condition"), checkpoint = cp)
}

# Read saved calls through the same decoder as live calls. A saved flag
# cannot distinguish an empty array from an empty object.
# Use the argument text in the call when available. Otherwise look it
# up in the turn that requested it.
.checkpoint_call <- function(cl, convo) {
  if (is.character(cl$arguments_raw) && !is.na(cl$arguments_raw)) {
    tc <- list(id = cl$id, "function" = list(name = cl$name, arguments = cl$arguments_raw))
    convo <- list(list(tool_calls = list(tc)))
  }
  for (m in rev(convo)) {
    if (length(m$tool_calls)) {
      raw <- list(choices = list(list(message = m)))
    } else if (identical(m$role, "assistant") && is.list(m$content)) {
      raw <- list(content = m$content)
    } else next
    reply <- structure(list(raw = raw), class = "llmr_response")
    for (call in LLMR::tool_calls(reply)) if (identical(call$id, cl$id)) return(call)
  }
  cl$arguments_ok <- is.list(cl$arguments) && !is.null(names(cl$arguments))
  cl
}

# A checkpoint without a loop state stores completed chat results in the
# conversation and Anthropic results in a separate list for this turn.
.checkpoint_state <- function(cp) {
  agg <- cp$agg
  if (isFALSE(agg$saw)) agg$sent <- agg$rec <- NA_integer_
  history <- cp$history %||% list()
  first <- length(history) - length(cp$result_blocks) + 1L
  for (i in seq_along(cp$result_blocks))
    history[[first + i - 1L]]$id <- cp$result_blocks[[i]]$tool_use_id
  pending <- lapply(cp$remaining, .checkpoint_call, convo = cp$convo)
  # Only the model turn survives, so a limit reached here has no reply text.
  last <- structure(list(text = NA_character_, finish_reason = "tool"),
                    class = "llmr_response")
  list(version = 1L, route = if (isTRUE(cp$is_anthropic)) "anthropic" else "chat",
       messages = cp$convo, pending = pending, first_result = first, response = last,
       max_rounds = cp$max_rounds, max_tool_calls = Inf, tries = cp$tries,
       wait_seconds = cp$wait_seconds,
       loop = list(round = agg$model_calls, model_calls = agg$model_calls,
                   sent = agg$sent, rec = agg$rec, tool_calls = agg$tool_calls,
                   n_unknown_usage = agg$n_unknown_usage %||% NA_integer_,
                   seconds = 0, records = list(), history = history))
}

#' Approve, reject, or edit a pending tool call
#'
#' When a tool requires approval, the agent raises
#' `llmragent_pending_approval`. Its `checkpoint` field holds the proposed
#' call. Inspect `checkpoint$pending` for the tool name and arguments.
#' Record one decision and pass the result to [resume_run()].
#'
#' Each decision covers one call with the saved arguments and tool policy.
#' A change to the call or tools requires another decision.
#' The agent skips calls with invalid arguments. If a checkpoint contains
#' such a call, reject it or supply the arguments with `decision = "edit"`.
#'
#' @param checkpoint A `llmragent_checkpoint`.
#' @param decision Use `"approve"` to run the tool, `"reject"` to tell
#'   the model the call was denied, or `"edit"` to replace the arguments.
#' @param edit For `decision = "edit"`, the replacement argument list.
#' @return The checkpoint with the decision recorded.
#' @seealso [human_gate()], [resume_run()], [agent_tool()]
#' @export
approve_tool_call <- function(checkpoint, decision = c("approve", "reject", "edit"),
                              edit = NULL) {
  stopifnot(inherits(checkpoint, "llmragent_checkpoint"))
  decision <- match.arg(decision)
  if (identical(decision, "edit") && !is.list(edit)) {
    stop("decision = \"edit\" needs `edit` (a replacement argument list).", call. = FALSE)
  }
  pend <- if (is.null(checkpoint$state)) .checkpoint_call(checkpoint$pending, checkpoint$convo)
          else checkpoint$pending
  if (isTRUE(pend$precision_loss) && decision == "approve")
    stop("R cannot represent the pending arguments exactly. Reject the call or edit its arguments.",
         call. = FALSE)
  if (identical(decision, "approve") && !isTRUE(pend$arguments_ok)) {
    stop(sprintf(paste0(
      "The arguments of the pending call to '%s' are not valid JSON, so it cannot ",
      "be approved as sent: %s. Reject it, or supply the arguments with ",
      "decision = \"edit\"."), pend$name, .show_arguments(pend$arguments_raw)),
      call. = FALSE)
  }
  checkpoint$decision <- list(decision = decision, edit = edit)
  auth <- new.env(parent = emptyenv())
  auth$binding <- checkpoint$binding %||% .approval_binding(checkpoint)
  auth$decision <- checkpoint$decision
  auth$used <- FALSE
  lockBinding("decision", auth)
  lockBinding("binding", auth)
  checkpoint$authorization <- auth
  checkpoint
}

#' Mark a point or a tool as requiring human approval
#'
#' `human_gate(tool)` requires approval before the agent runs the tool.
#' You can also set `requires_approval = TRUE` in [agent_tool()].
#' Pass a name to create a workflow gate. Add it to the workflow with
#' [add_node()] and use [resume_workflow()] to continue past it.
#'
#' @param x A tool (an `llmr_tool` / [agent_tool()]) to require approval
#'   for, or a name (label) for a workflow gate.
#' @param prompt Optional text stored with the tool or workflow gate.
#' @return The tool requiring approval, or a gate marker of class
#'   `llmragent_human_gate`.
#' @seealso [approve_tool_call()], [resume_run()], [agent_tool()],
#'   [run_workflow()]
#' @export
human_gate <- function(x, prompt = NULL) {
  if (inherits(x, "llmr_tool")) {
    gov <- .tool_governance(x) %||% list(side_effects = "external",
      requires_approval = FALSE, timeout_s = NULL, max_calls = Inf, max_bytes = Inf,
      state = local({ e <- new.env(parent = emptyenv()); e$n_calls <- 0L; e }))
    gov$requires_approval <- TRUE
    gov$approval_prompt <- prompt
    x$governance <- gov
    attr(x, "governance") <- NULL
    class(x) <- unique(c("agent_tool", class(x)))
    return(x)
  }
  structure(list(name = as.character(x)[1], prompt = prompt),
            class = "llmragent_human_gate")
}

#' Resume a paused run after a tool-approval decision
#'
#' The agent applies the decision and finishes the paused turn.
#' Each round counts once toward the original limits. The agent checks
#' the final reply before adding a completed `$chat()` turn to memory.
#' `$chat()` saves the user's message in `checkpoint$chat_text`.
#' `$reply()` sets it to `NULL`. The agent leaves memory unchanged when
#' the field is missing or `NULL`.
#' Another call requiring approval raises `llmragent_pending_approval`
#' with its own checkpoint. If the resumed tool loop fails, the error's
#' `agent` field holds the restored agent.
#'
#' @param checkpoint A `llmragent_checkpoint` with a decision recorded by
#'   [approve_tool_call()].
#' @param ... Reserved.
#' @return An object of class `agent_resume_result` with `text` (the final
#'   reply), `agent` (the restored agent, or `NULL` when the checkpoint carries
#'   no agent state), and `checkpoint` (the checkpoint that was resumed).
#' @seealso [human_gate()], [approve_tool_call()]
#' @export
resume_run <- function(checkpoint, ...) {
  stopifnot(inherits(checkpoint, "llmragent_checkpoint"))
  if (is.null(checkpoint$decision)) {
    stop("No decision recorded; call approve_tool_call() first.", call. = FALSE)
  }
  cp <- checkpoint
  auth <- cp$authorization
  pend <- if (is.null(cp$state)) .checkpoint_call(cp$pending, cp$convo) else cp$pending
  invalid <- is.null(cp$state) && is.null(cp$binding) && !isTRUE(pend$arguments_ok) &&
    identical(cp$decision$decision, "approve")
  if (!invalid && (!is.environment(auth) || !isFALSE(auth$used) ||
      !identical(auth$decision, cp$decision) ||
      !identical(auth$binding, .approval_binding(cp)))) {
    # An approval applies only to the saved call and its position in the turn.
    binding <- cp$binding %||% auth$binding
    if (!is.null(binding)) {
      cp$pending <- binding$pending
      cp$tools <- binding$tools
      cp$remaining <- binding$queue
      if (is.null(cp$state)) cp$convo <- binding$conversation
      else cp$state$pending <- binding$queue
    }
    .pause_for_approval(cp)
  }
  if (is.null(cp$state)) {
    cp$state <- .checkpoint_state(cp)
    cp$restore_history <- TRUE
  }
  if (invalid) {
    warning(sprintf("The approved call to '%s' was not run. Its arguments are invalid.",
                    pend$name), call. = FALSE)
    cp$decision <- NULL
  } else {
    auth$used <- TRUE
    lockBinding("used", auth)
    # An invalid saved call requires a rejection or edited arguments.
    pend$arguments_ok <- TRUE
    pend$precision_loss <- NULL
  }
  cp$state$pending[[1L]] <- pend
  st <- cp$agent_state
  if (!is.null(st) && is.null(st$started_at) && is.finite(st$budget$max_seconds %||% Inf)) {
    at <- as.POSIXct(cp$created_at, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
    if (length(at) != 1L || is.na(at)) stop("The checkpoint time is unavailable.", call. = FALSE)
    cp$agent_state$started_at <- at - (st$seconds %||% 0)
  }
  ag <- Agent$new(st$name %||% "Agent", cp$config, persona = st$persona,
                  tools = cp$tools, budget = st$budget %||% budget(),
                  memory = if (is.null(st)) memory_buffer() else memory_restore(st$memory, st$embed_config),
                  guardrails = st$guardrails, quiet = st$quiet %||% TRUE, .resume = cp)
  text <- as.character(ag$last_response)
  structure(list(text = text, agent = if (!is.null(st)) ag, checkpoint = checkpoint),
            class = "agent_resume_result")
}

#' @rdname resume_run
#' @param x An `agent_resume_result` object.
#' @export
as.character.agent_resume_result <- function(x, ...) x$text

#' @rdname resume_run
#' @export
print.agent_resume_result <- function(x, ...) {
  cat(x$text, "\n", sep = "")
  invisible(x)
}

# Argument text for a reviewer, quoted so that empty or blank text is visible.
.show_arguments <- function(raw) {
  if (is.null(raw) || !length(raw) || is.na(raw[1])) return("(none)")
  txt <- as.character(raw[1])
  if (nchar(txt) > 500L) txt <- paste0(substr(txt, 1L, 500L), "...")
  encodeString(txt, quote = "\"")
}

#' @export
print.llmragent_checkpoint <- function(x, ...) {
  cat(sprintf("<llmragent_checkpoint | pending tool: %s | %s>\n",
              x$pending$name, x$created_at))
  pend <- if (is.null(x$state)) .checkpoint_call(x$pending, x$convo) else x$pending
  if (!isTRUE(pend$arguments_ok)) {
    cat("  arguments (not valid JSON; approving would not run the tool):",
        .show_arguments(pend$arguments_raw), "\n")
  } else if (is.character(pend$arguments_raw) && !is.na(pend$arguments_raw)) {
    cat("  arguments as sent:", .show_arguments(pend$arguments_raw), "\n")
  } else {
    cat("  arguments:", as.character(jsonlite::toJSON(pend$arguments, auto_unbox = TRUE, digits = 17)), "\n")
  }
  cat("  decision: ", if (is.null(x$decision)) "none (call approve_tool_call())" else x$decision$decision, "\n")
  invisible(x)
}
