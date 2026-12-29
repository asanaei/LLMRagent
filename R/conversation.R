# Participants share a transcript, with one row per utterance.

#' Run a multi-agent conversation
#'
#' Each speaker receives the discussion so far, and each reply is added
#' to the transcript. The discussion ends at `max_turns` or when
#' `stop_when(transcript)` returns `TRUE`.
#'
#' By default, agents speak in list order. With `turn_policy = "random"`
#' the function samples a speaker other than the last one. Set a seed
#' before the call to reproduce the order.
#'
#' With `turn_policy = "moderator"` the moderator chooses the speaker
#' before each turn, including the first. Each choice adds one model call.
#' If the reply fails to name an eligible speaker, the function draws
#' one at random, warns and records a `fallback` event with status
#' `random_speaker`. Use the event table from [as_agent_run()] to see it.
#'
#' Speakers use `$reply()`, so their chat memory stays separate from the
#' discussion. Their budget counters still accumulate across runs.
#'
#' @param agents A list of at least two [Agent] objects with distinct names.
#' @param topic Topic each speaker receives.
#' @param opening Optional opening statement placed on the transcript before
#'   the first turn (attributed to `opening_by`).
#' @param opening_by Name to attribute the opening to. Default "Facilitator".
#' @param turn_policy One of `"round_robin"`, `"random"`, `"moderator"`.
#' @param moderator An [Agent] that chooses speakers for the moderator policy.
#' @param max_turns Maximum number of replies. The opening statement
#'   appears as turn zero and does not count toward this limit.
#' @param stop_when Optional function of the transcript. The discussion
#'   ends if it returns `TRUE` after a turn.
#' @param instruction Text to add to each speaker's system message.
#' @param msg_mode Use `"roleflip"` or `"flat"`. The default, `NULL`,
#'   uses `getOption("LLMRagent.msg_mode")` or `"roleflip"` if unset.
#'   An explicit value applies only to this run.
#' @param quiet If FALSE (default), utterances print as they arrive.
#' @param ... Passed to each agent's underlying LLMR call.
#' @section Message construction:
#' By default, each speaker's own turns appear as `assistant` messages
#' and other speakers' turns as labeled `user` messages. With
#' `msg_mode = "flat"`, one user message contains the entire transcript.
#' The same setting applies to [debate()], [focus_group()], [interview()]
#' and [deliberate()].
#'
#' @return An `agent_conversation` list with `transcript`, `topic`,
#'   `agents` (names) and `provenance`. The transcript has columns
#'   `turn`, `speaker` and `text`.
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.8)
#' a <- agent("Rosa",  cfg, persona = "A pragmatic city planner.")
#' b <- agent("Hugo",  cfg, persona = "A skeptical economist.")
#' conv <- conversation(list(a, b),
#'                      topic = "Should the city pedestrianize its center?",
#'                      max_turns = 6)
#' conv$transcript
#' }
#' @seealso [debate()], [focus_group()], [interview()], [deliberate()]
#' @export
conversation <- function(agents, topic,
                         opening = NULL, opening_by = "Facilitator",
                         turn_policy = c("round_robin", "random", "moderator"),
                         moderator = NULL,
                         max_turns = 2L * length(agents),
                         stop_when = NULL,
                         instruction = NULL,
                         msg_mode = NULL,
                         quiet = FALSE, ...) {
  turn_policy <- match.arg(turn_policy)
  .with_msg_mode(msg_mode, .conversation_impl(
    agents = agents, topic = topic, opening = opening, opening_by = opening_by,
    turn_policy = turn_policy, moderator = moderator, max_turns = max_turns,
    stop_when = stop_when, instruction = instruction, quiet = quiet, ...))
}

.conversation_impl <- function(agents, topic, opening, opening_by, turn_policy,
                               moderator, max_turns, stop_when, instruction,
                               quiet, ...) {
  stopifnot(is.list(agents), length(agents) >= 2L)
  for (a in agents) {
    if (!inherits(a, "Agent")) stop("`agents` must be a list of Agent objects.", call. = FALSE)
  }
  nms <- vapply(agents, function(a) a$name, character(1))
  if (anyDuplicated(nms)) stop("Agent names must be unique.", call. = FALSE)
  names(agents) <- nms
  if (identical(turn_policy, "moderator") && !inherits(moderator, "Agent")) {
    stop("The moderator policy needs `moderator = agent(...)`.", call. = FALSE)
  }

  # The moderator shares the run ID with the participants.
  run_agents <- if (inherits(moderator, "Agent")) c(unname(agents), list(moderator)) else unname(agents)
  rc <- .run_open("conversation",
                  design = list(topic = topic, turn_policy = turn_policy,
                                max_turns = max_turns, agents = nms,
                                instruction = instruction),
                  agents = run_agents)
  on.exit(for (a in rc$agents) a$bind_run(NULL), add = TRUE)

  transcript <- tibble::tibble(turn = integer(0), speaker = character(0),
                               text = character(0))
  if (!is.null(opening)) {
    transcript <- rbind(transcript, tibble::tibble(
      turn = 0L, speaker = opening_by, text = as.character(opening)))
    if (!quiet) cli::cli_text("{.strong {opening_by}}: {opening}")
  }

  last_speaker <- NA_character_
  rr_index <- 0L

  pick_next <- function() {
    if (turn_policy == "round_robin") {
      rr_index <<- rr_index %% length(agents) + 1L
      return(nms[rr_index])
    }
    if (turn_policy == "random") {
      pool <- setdiff(nms, last_speaker)
      return(sample(pool, 1L))
    }
    choice <- moderator$ask_structured(
      paste0("You moderate a conversation on: ", topic,
             "\n\nDialogue so far:\n", .render_dialogue(transcript),
             "\n\nWho should speak next? Choose exactly one of: ",
             paste(nms, collapse = ", "),
             if (!is.na(last_speaker)) paste0(". Do not pick ", last_speaker, ".") else "."),
      schema = list(type = "object",
                    properties = list(next_speaker = list(type = "string",
                                                          enum = as.list(nms))),
                    required = list("next_speaker")),
      ...)
    cand <- choice[["next_speaker"]]
    pool <- setdiff(nms, last_speaker)
    if (!is.character(cand) || length(cand) != 1L || !cand %in% pool) {
      cand <- sample(pool, 1L)
      .record_fallback(rc, moderator, "random_speaker",
        sprintf("The moderator did not choose an eligible speaker for turn %d. A random draw selected %s.", t, cand))
    }
    cand
  }

  for (t in seq_len(max_turns)) {
    who <- pick_next()
    spk <- agents[[who]]
    sys <- paste(c(
      spk$persona,
      paste0("You are taking part in a conversation on: ", topic, "."),
      paste0("You are ", who, ". Reply in character, in your own voice."),
      "Do not write lines for other participants and do not prefix your reply with your name.",
      instruction
    ), collapse = "\n")
    turn_cue <- if (nrow(transcript)) {
      paste0("It is your turn, ", who, ".")
    } else {
      paste0("You speak first, ", who, ". Open the conversation.")
    }
    text <- spk$reply(.dialogue_messages(transcript, who, sys, turn_cue), ...)
    transcript <- rbind(transcript, tibble::tibble(
      turn = t, speaker = who, text = text))
    if (!quiet) cli::cli_text("{.strong {who}}: {text}")
    last_speaker <- who
    if (!is.null(stop_when) && isTRUE(stop_when(transcript))) break
  }

  structure(list(transcript = transcript, topic = topic, agents = nms,
                 provenance = .run_close(rc)),
            class = "agent_conversation")
}

#' @exportS3Method as_agent_run agent_conversation
as_agent_run.agent_conversation <- function(x, ...) {
  prov <- x$provenance
  utt <- .utterances_from_dialogue(x$transcript, prov$run_id)
  .run_from_provenance(prov, utterances = utt)
}

#' @export
as.data.frame.agent_conversation <- function(x, ...) {
  as.data.frame(x$transcript, ...)
}

#' @export
print.agent_conversation <- function(x, ...) {
  cat(sprintf("<agent_conversation | %d turn(s) | %s>\n",
              max(c(0L, x$transcript$turn)), paste(x$agents, collapse = ", ")))
  cat("Topic:", x$topic, "\n\n")
  for (i in seq_len(nrow(x$transcript))) {
    cat(sprintf("[%d] %s: %s\n", x$transcript$turn[i],
                x$transcript$speaker[i], x$transcript$text[i]))
  }
  invisible(x)
}
