#' Structured debate between two agents
#'
#' Each agent opens the debate, responds once per round and closes.
#' The transcript labels each statement by phase. You can ask a third
#' agent to judge the debate.
#'
#' @param pro,con [Agent]s arguing for and against the motion.
#' @param topic The motion being debated.
#' @param rounds Number of rebuttal exchanges (default 2).
#' @param judge Optional [Agent] that chooses a winner or a tie and
#'   gives its confidence and reasoning.
#' @param msg_mode Use `"roleflip"` or `"flat"`. By default, `NULL` uses
#'   `getOption("LLMRagent.msg_mode")` or `"roleflip"`. See [conversation()].
#' @param quiet Set to `TRUE` to hide statements as they arrive.
#' @param ... Arguments to the agents' LLMR calls.
#' @param prompt_templates A named list of strings. Each replaces one entry.
#'   Keep any placeholders you need, such as `{{topic}}`. The result stores
#'   the complete set in `provenance$prompt_templates`, and [as_agent_run()]
#'   exposes it as `prompt_templates`. Each entry in `as_agent_run(d)$spans`
#'   records one event in debate `d`. For a model call (`event_type = "call"`),
#'   `meta$request` holds the messages with the placeholders filled in.
#'   Debate entries are `motion` (topic), `side` (side), `statement` (phase),
#'   `rebuttal`, `brevity`, `turn_cue` (phase), `judge_motion` (topic),
#'   `judge_transcript` (transcript), `judge_decision`, and `dialogue_heading`
#'   for flat messages. For example, use
#'   `list(turn_cue = "Give the {{phase}} statement.")`.
#' @return An `agent_debate` list with the motion, transcript, verdict
#'   and provenance. The transcript has columns `turn`, `phase`, `speaker`
#'   and `text`. The verdict is `NULL` without a judge or if parsing fails.
#'   `as.data.frame()` returns the transcript.
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.7)
#' d <- debate(
#'   pro = agent("Pro", cfg, persona = "You argue FOR the motion, rigorously."),
#'   con = agent("Con", cfg, persona = "You argue AGAINST the motion, rigorously."),
#'   topic = "Social media does more harm than good to democratic discourse.",
#'   judge = agent("Judge", cfg, persona = "A strict, impartial debate judge.")
#' )
#' d$verdict
#' }
#' @export
debate <- function(pro, con, topic, rounds = 2L, judge = NULL,
                   msg_mode = NULL, quiet = FALSE, ..., prompt_templates = NULL) {
  stopifnot(inherits(pro, "Agent"), inherits(con, "Agent"))
  old_mm <- getOption("LLMRagent.msg_mode")
  options(LLMRagent.msg_mode = .msg_mode(msg_mode))
  on.exit(options(LLMRagent.msg_mode = old_mm), add = TRUE)
  # The judge shares the run ID with the participants.
  run_agents <- if (inherits(judge, "Agent")) list(pro, con, judge) else list(pro, con)
  rc <- .run_open("debate",
                  design = list(motion = topic, rounds = rounds,
                                judged = inherits(judge, "Agent")),
                  agents = run_agents)
  on.exit(for (a in rc$agents) a$bind_run(NULL), add = TRUE)
  tpl <- .prompt_templates(prompt_templates,
    dialogue_heading = .dialogue_heading,
    motion = "You are debating the motion: {{topic}}",
    side = "You argue {{side}} the motion.",
    statement = "This is your {{phase}} statement.",
    rebuttal = "Address the strongest opposing points; do not strawman.",
    brevity = "Be concise.",
    turn_cue = "Deliver your {{phase}} statement.",
    judge_motion = "Judge this debate on the motion: {{topic}}",
    judge_transcript = "Full transcript:\n\n{{transcript}}",
    judge_decision = "Decide the winner on argument quality alone.")
  rc$prompt_templates <- tpl
  # full speaking order: pro/con alternate within each phase
  order <- list()
  order[[1]] <- list(agent = pro, phase = "opening")
  order[[2]] <- list(agent = con, phase = "opening")
  for (r in seq_len(max(0L, as.integer(rounds)))) {
    order[[length(order) + 1L]] <- list(agent = pro, phase = "rebuttal")
    order[[length(order) + 1L]] <- list(agent = con, phase = "rebuttal")
  }
  order[[length(order) + 1L]] <- list(agent = pro, phase = "closing")
  order[[length(order) + 1L]] <- list(agent = con, phase = "closing")

  transcript <- tibble::tibble(turn = integer(0), phase = character(0),
                               speaker = character(0), text = character(0))
  for (t in seq_along(order)) {
    spk <- order[[t]]$agent
    phase <- order[[t]]$phase
    side <- if (identical(spk, pro)) "FOR" else "AGAINST"
    sys <- paste(c(
      spk$persona,
      .prompt_text(tpl$motion, topic = topic),
      paste(.prompt_text(tpl$side, side = side),
            .prompt_text(tpl$statement, phase = phase)),
      paste(tpl$rebuttal, tpl$brevity)), collapse = "\n")
    turn_cue <- .prompt_text(tpl$turn_cue, phase = phase)
    text <- spk$reply(
      .dialogue_messages(transcript, spk$name, sys, turn_cue, heading = tpl$dialogue_heading),
      ...)
    transcript <- rbind(transcript, tibble::tibble(
      turn = t, phase = phase, speaker = spk$name, text = text))
    if (!quiet) cli::cli_text("{.strong {spk$name}} ({phase}): {text}")
  }

  verdict <- NULL
  if (inherits(judge, "Agent")) {
    verdict <- judge$ask_structured(
      paste(.prompt_text(tpl$judge_motion, topic = topic),
            .prompt_text(tpl$judge_transcript, transcript = .render_dialogue(transcript)),
            tpl$judge_decision, sep = "\n\n"),
      schema = list(
        type = "object",
        properties = list(
          winner = list(type = "string", enum = list(pro$name, con$name, "tie")),
          confidence = list(type = "number"),
          reasoning = list(type = "string")
        ),
        required = list("winner", "confidence", "reasoning")
      ), ...)
  }
  structure(list(transcript = transcript, verdict = verdict, motion = topic,
                 provenance = .run_close(rc)),
            class = "agent_debate")
}

#' @exportS3Method as_agent_run agent_debate
as_agent_run.agent_debate <- function(x, ...) {
  prov <- x$provenance
  utt <- .utterances_from_dialogue(x$transcript, prov$run_id)
  arts <- list()
  if (!is.null(x$verdict)) {
    arts$verdict <- tibble::tibble(
      winner = as.character(x$verdict$winner %||% NA_character_),
      confidence = as.numeric(x$verdict$confidence %||% NA_real_),
      reasoning = as.character(x$verdict$reasoning %||% NA_character_))
  }
  .run_from_provenance(prov, utterances = utt, artifacts = arts)
}

#' @export
print.agent_debate <- function(x, ...) {
  cat(sprintf("<agent_debate | %d statement(s)>\nMotion: %s\n",
              nrow(x$transcript), x$motion))
  if (!is.null(x$verdict)) {
    cat(sprintf("Verdict: %s (confidence %s)\n",
                x$verdict$winner %||% "?",
                format(x$verdict$confidence %||% NA)))
  }
  cat("Transcript in $transcript; full reasoning in $verdict$reasoning.\n")
  invisible(x)
}

#' @export
as.data.frame.agent_debate <- function(x, ...) as.data.frame(x$transcript, ...)

#' A moderated focus group
#'
#' Each participant answers each question and sees the discussion so far.
#' Speaking order rotates after each question. The moderator summarizes
#' the discussion at the end.
#'
#' Use [focus_group()] for a fixed question list or one the moderator
#' drafts. Use `FocusGroup::run_focus_group()` to vary who speaks next
#' or to introduce an intervention during the discussion.
#'
#' @param moderator An [Agent] running the group.
#' @param participants A list of at least two [Agent]s.
#' @param topic Topic for the participants and the moderator's summary.
#' @param questions Questions to ask. If `NULL`, the moderator drafts them.
#' @param n_questions Number of questions to draft when `questions` is NULL.
#' @inheritParams debate
#' @param quiet FALSE prints the session live.
#' @param ... Passed to the underlying LLMR calls.
#' @param prompt_templates A named list of replacement strings. See
#'   [debate()] for the placeholder syntax and where the result stores them.
#'   Entries are `draft` (n_questions, topic), `neutrality`, `participant`
#'   (name, topic), `answer`, `reaction`, `question` (question), `turn_cue`
#'   (name), `summary_system`, `summary_topic` (topic), `summary_transcript`
#'   (transcript), and `dialogue_heading`.
#' @return An `agent_focus_group` list with `transcript`, `questions`,
#'   `summary`, `topic` and `provenance`. The transcript has columns
#'   `turn`, `question_id`, `speaker` and `text`. `as.data.frame()`
#'   returns the transcript.
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.9)
#' fg <- focus_group(
#'   moderator = agent("Moderator", cfg, persona = "A neutral focus-group moderator."),
#'   participants = list(
#'     agent("Maya", cfg, persona = "A 34-year-old nurse, prudent with money."),
#'     agent("Tom",  cfg, persona = "A 22-year-old gig worker, risk-tolerant."),
#'     agent("Ines", cfg, persona = "A 58-year-old teacher nearing retirement.")
#'   ),
#'   topic = "Attitudes toward a 4-day work week",
#'   questions = c("What would a 4-day week change in your daily life?",
#'                 "What worries you about it?")
#' )
#' fg$summary
#' }
#' @export
focus_group <- function(moderator, participants, topic,
                        questions = NULL, n_questions = 3L,
                        msg_mode = NULL, quiet = FALSE, ..., prompt_templates = NULL) {
  stopifnot(inherits(moderator, "Agent"), is.list(participants),
            length(participants) >= 2L)
  old_mm <- getOption("LLMRagent.msg_mode")
  options(LLMRagent.msg_mode = .msg_mode(msg_mode))
  on.exit(options(LLMRagent.msg_mode = old_mm), add = TRUE)
  for (p in participants) {
    if (!inherits(p, "Agent")) stop("`participants` must be Agent objects.", call. = FALSE)
  }
  nms <- vapply(participants, function(a) a$name, character(1))

  run_agents <- c(list(moderator), participants)
  rc <- .run_open("focus_group",
                  design = list(topic = topic, n_questions = n_questions),
                  agents = run_agents)
  on.exit(for (a in rc$agents) a$bind_run(NULL), add = TRUE)

  tpl <- .prompt_templates(prompt_templates,
    dialogue_heading = .dialogue_heading,
    draft = "Draft {{n_questions}} open-ended focus-group questions on: {{topic}}.",
    neutrality = "Questions must be neutral and non-leading.",
    participant = "You are {{name}}, a participant in a focus group on: {{topic}}.",
    answer = "Answer the moderator's question honestly, in character, in a few sentences.",
    reaction = "React to other participants when you genuinely agree or disagree.",
    question = "The moderator's current question is: {{question}}",
    turn_cue = "Your answer, {{name}}:",
    summary_system = paste("Synthesize the discussion: main themes, points of agreement,",
                           "points of disagreement, and notable individual differences.", sep = "\n"),
    summary_topic = "Focus group on: {{topic}}",
    summary_transcript = "Full transcript:\n\n{{transcript}}")
  rc$prompt_templates <- tpl
  if (is.null(questions)) {
    drafted <- moderator$ask_structured(
      paste(.prompt_text(tpl$draft, n_questions = n_questions, topic = topic),
            tpl$neutrality),
      schema = list(type = "object",
                    properties = list(questions = list(
                      type = "array", items = list(type = "string"))),
                    required = list("questions")), ...)
    if (is.null(drafted) || !length(drafted$questions)) {
      stop("The moderator's question drafting returned no parseable questions; ",
           "supply `questions =` explicitly (or retry).", call. = FALSE)
    }
    questions <- vapply(drafted$questions, as.character, character(1))
  }

  transcript <- tibble::tibble(turn = integer(0), question_id = integer(0),
                               speaker = character(0), text = character(0))
  t <- 0L
  for (q in seq_along(questions)) {
    t <- t + 1L
    transcript <- rbind(transcript, tibble::tibble(
      turn = t, question_id = q, speaker = moderator$name,
      text = questions[[q]]))
    if (!quiet) cli::cli_text("{.strong {moderator$name}}: {questions[[q]]}")

    order <- ((seq_along(participants) + q - 2L) %% length(participants)) + 1L
    for (i in order) {
      spk <- participants[[i]]
      sys <- paste(c(
        spk$persona,
        .prompt_text(tpl$participant, name = spk$name, topic = topic),
        tpl$answer, tpl$reaction), collapse = "\n")
      turn_cue <- paste(.prompt_text(tpl$question, question = questions[[q]]),
                        .prompt_text(tpl$turn_cue, name = spk$name), sep = "\n")
      text <- spk$reply(
        .dialogue_messages(transcript, spk$name, sys, turn_cue, heading = tpl$dialogue_heading),
        ...)
      t <- t + 1L
      transcript <- rbind(transcript, tibble::tibble(
        turn = t, question_id = q, speaker = spk$name, text = text))
      if (!quiet) cli::cli_text("{.strong {spk$name}}: {text}")
    }
  }

  summary <- moderator$reply(c(
    system = paste(moderator$persona %||% "", tpl$summary_system, sep = "\n"),
    user = paste(.prompt_text(tpl$summary_topic, topic = topic),
                 .prompt_text(tpl$summary_transcript, transcript = .render_dialogue(transcript)),
                 sep = "\n\n")), ...)
  if (!quiet) cli::cli_text("{.strong {moderator$name} (summary)}: {summary}")

  structure(list(transcript = transcript, questions = questions,
                 summary = summary, topic = topic,
                 provenance = .run_close(rc)),
            class = "agent_focus_group")
}

#' @exportS3Method as_agent_run agent_focus_group
as_agent_run.agent_focus_group <- function(x, ...) {
  prov <- x$provenance
  utt <- .utterances_from_dialogue(x$transcript, prov$run_id)
  arts <- list(
    questions = tibble::tibble(question = as.character(x$questions)),
    summary = tibble::tibble(summary = as.character(x$summary %||% NA_character_)))
  .run_from_provenance(prov, utterances = utt, artifacts = arts)
}

#' @export
print.agent_focus_group <- function(x, ...) {
  cat(sprintf("<agent_focus_group | %d question(s), %d utterance(s)>\nTopic: %s\n\n",
              length(x$questions), nrow(x$transcript), x$topic))
  cat("Moderator's synthesis:\n", x$summary, "\n", sep = "")
  invisible(x)
}

#' @export
as.data.frame.agent_focus_group <- function(x, ...) {
  as.data.frame(x$transcript, ...)
}

#' A semi-structured interview
#'
#' The interviewer asks each question in order and can propose one
#' follow-up per answer. The function skips the follow-up if the
#' interviewer replies `NONE` or leaves the reply blank. It ignores case
#' and surrounding whitespace.
#'
#' @param interviewer,respondent [Agent]s.
#' @param topic Interview topic.
#' @param questions Questions to ask. If `NULL`, the interviewer drafts them.
#' @param n_questions Number of questions to draft when `questions` is NULL.
#' @param follow_up If TRUE (default), the interviewer may ask one follow-up
#'   to each planned question, based on the answer.
#' @inheritParams debate
#' @param quiet FALSE prints the exchange live.
#' @param ... Passed to the underlying LLMR calls.
#' @param prompt_templates A named list of replacement strings. See
#'   [debate()] for the placeholder syntax and where the result stores them.
#'   Entries are `draft` (n_questions, topic), `order`, `topic` (topic),
#'   `answer`, `interviewer`, `probe`, `skip_probe`, `probe_question` (question),
#'   `probe_answer` (answer), and `dialogue_heading`. Keep `NONE` in
#'   `skip_probe` so the interviewer can skip a follow-up.
#' @return An `agent_interview` list with `qa`, `topic` and `provenance`.
#'   The `qa` table has columns `order`, `type`, `question` and `answer`.
#'   `as.data.frame()` returns this table. An empty question vector
#'   gives `qa = NULL`.
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.8)
#' iv <- interview(
#'   interviewer = agent("Interviewer", cfg,
#'                       persona = "A careful qualitative researcher."),
#'   respondent  = agent("Respondent", cfg,
#'                       persona = "A first-generation college student, reflective."),
#'   topic = "Experiences with online learning",
#'   n_questions = 3
#' )
#' iv
#' }
#' @export
interview <- function(interviewer, respondent, topic,
                      questions = NULL, n_questions = 5L,
                      follow_up = TRUE, msg_mode = NULL, quiet = FALSE, ..., prompt_templates = NULL) {
  stopifnot(inherits(interviewer, "Agent"), inherits(respondent, "Agent"))
  old_mm <- getOption("LLMRagent.msg_mode")
  options(LLMRagent.msg_mode = .msg_mode(msg_mode))
  on.exit(options(LLMRagent.msg_mode = old_mm), add = TRUE)

  run_agents <- list(interviewer, respondent)
  rc <- .run_open("interview",
                  design = list(topic = topic, n_questions = n_questions,
                                follow_up = follow_up),
                  agents = run_agents)
  on.exit(for (a in rc$agents) a$bind_run(NULL), add = TRUE)

  tpl <- .prompt_templates(prompt_templates,
    dialogue_heading = .dialogue_heading,
    draft = "Draft {{n_questions}} open-ended interview questions on: {{topic}}.",
    order = "Order them from general to specific.",
    topic = "You are being interviewed about: {{topic}}.",
    answer = "Answer in character, concretely, with examples from your life.",
    interviewer = "Interviewer",
    probe = paste("You ask exactly one short follow-up question that probes",
                  "the most analytically interesting part of the answer.", sep = "\n"),
    skip_probe = "If no follow-up is warranted, reply with exactly: NONE",
    probe_question = "Question asked: {{question}}",
    probe_answer = "Answer received: {{answer}}")
  rc$prompt_templates <- tpl
  if (is.null(questions)) {
    drafted <- interviewer$ask_structured(
      paste(.prompt_text(tpl$draft, n_questions = n_questions, topic = topic), tpl$order),
      schema = list(type = "object",
                    properties = list(questions = list(
                      type = "array", items = list(type = "string"))),
                    required = list("questions")), ...)
    if (is.null(drafted) || !length(drafted$questions)) {
      stop("The interviewer's question drafting returned no parseable questions; ",
           "supply `questions =` explicitly (or retry).", call. = FALSE)
    }
    questions <- vapply(drafted$questions, as.character, character(1))
  }

  rows <- list()
  # Shared transcript (Interviewer / respondent turns) so the respondent's own
  # prior answers role-flip to assistant and the interviewer's questions are
  # labeled user turns.
  history <- tibble::tibble(speaker = character(0), text = character(0))
  ask_one <- function(question, type, ord) {
    sys <- paste(c(respondent$persona, .prompt_text(tpl$topic, topic = topic),
                   tpl$answer), collapse = "\n")
    hist_now <- rbind(history, tibble::tibble(speaker = tpl$interviewer, text = question))
    ans <- respondent$reply(
      .dialogue_messages(hist_now, respondent$name, sys, heading = tpl$dialogue_heading), ...)
    history <<- rbind(history,
                      tibble::tibble(speaker = tpl$interviewer, text = question),
                      tibble::tibble(speaker = respondent$name, text = ans))
    if (!quiet) {
      cli::cli_text("{.strong Q{ord}}: {question}")
      cli::cli_text("{.strong {respondent$name}}: {ans}")
    }
    rows[[length(rows) + 1L]] <<- tibble::tibble(
      order = ord, type = type, question = question, answer = ans)
    ans
  }

  ord <- 0L
  for (q in questions) {
    ord <- ord + 1L
    ans <- ask_one(q, "scripted", ord)
    if (isTRUE(follow_up)) {
      probe <- interviewer$reply(c(
        system = paste(interviewer$persona %||% "", tpl$probe, tpl$skip_probe, sep = "\n"),
        user = paste(.prompt_text(tpl$probe_question, question = q),
                     .prompt_text(tpl$probe_answer, answer = ans), sep = "\n\n")), ...)
      probe <- trimws(probe)
      if (!identical(toupper(probe), "NONE") && nzchar(probe)) {
        ord <- ord + 1L
        ask_one(probe, "probe", ord)
      }
    }
  }
  qa <- do.call(rbind, rows)
  structure(list(qa = qa, topic = topic, provenance = .run_close(rc)),
            class = "agent_interview")
}

#' @export
print.agent_interview <- function(x, ...) {
  cat(sprintf("<agent_interview | %d Q/A row(s) | topic: %s>\n",
              nrow(x$qa), x$topic %||% "?"))
  print(x$qa)
  invisible(x)
}

#' @export
as.data.frame.agent_interview <- function(x, ...) as.data.frame(x$qa, ...)

#' @exportS3Method as_agent_run agent_interview
as_agent_run.agent_interview <- function(x, ...) {
  prov <- x$provenance
  qa <- x$qa
  utt <- NULL
  if (!is.null(qa) && nrow(qa)) {
    rows <- list()
    turn <- 0L
    for (i in seq_len(nrow(qa))) {
      turn <- turn + 1L
      rows[[length(rows) + 1L]] <- tibble::tibble(
        run_id = prov$run_id, turn = turn, speaker = "interviewer",
        role = "speaker", text = as.character(qa$question[i]),
        phase = as.character(qa$type[i]), question_id = as.integer(qa$order[i]),
        call_id = NA_character_, ts = as.POSIXct(NA))
      turn <- turn + 1L
      rows[[length(rows) + 1L]] <- tibble::tibble(
        run_id = prov$run_id, turn = turn, speaker = "respondent",
        role = "speaker", text = as.character(qa$answer[i]),
        phase = as.character(qa$type[i]), question_id = as.integer(qa$order[i]),
        call_id = NA_character_, ts = as.POSIXct(NA))
    }
    utt <- do.call(rbind, rows)
  }
  .run_from_provenance(prov, utterances = utt)
}

#' Group deliberation with a recorded vote
#'
#' Every agent speaks once per round and sees the discussion so far.
#' Each agent then votes without seeing the other votes. Compare the
#' votes with the positions in the transcript.
#'
#' @param agents A list of at least two [Agent]s.
#' @param proposal The proposal under deliberation, as a single string.
#' @param rounds Discussion rounds before the vote (default 2). `rounds = 0`
#'   sends the panel straight to the vote.
#' @param options Vote options. Default `c("yes", "no", "abstain")`.
#' @inheritParams debate
#' @param quiet If `FALSE`, print the discussion and the vote totals.
#' @param ... Passed to the underlying LLMR calls.
#' @param prompt_templates A named list of replacement strings. See
#'   [debate()] for the placeholder syntax and where the result stores them.
#'   Entries are `participant` (name), `proposal` (proposal), `position`,
#'   `brevity`, `round` (round), `turn_cue` (name), `vote_system`,
#'   `vote_proposal` (proposal), `vote_cue` (options), `vote_position`, and
#'   `dialogue_heading`.
#' @return An `agent_deliberation` list with `transcript`, `votes`, `tally`,
#'   `decision`, `proposal` and `provenance`. The transcript has columns
#'   `turn`, `round`, `speaker` and `text`. The vote table has columns
#'   `voter`, `vote` and `reason`. The decision is the most frequent choice,
#'   or `NA` for a tie or no valid votes. `as.data.frame()` returns the
#'   transcript.
#'
#'   An unreadable vote or a choice outside `options` counts as missing.
#'   The function warns and records a `fallback` event with status `unparsed`.
#'   Use `tibble::as_tibble(as_agent_run(d), level = "event")` to see the
#'   event and its `note` for result `d`. See [as_agent_run()].
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.9)
#' panel <- list(
#'   agent("Aila", cfg, persona = "Data-driven, cautious about side effects."),
#'   agent("Bo",   cfg, persona = "Mission-driven, impatient with delay."),
#'   agent("Cyn",  cfg, persona = "A budget hawk.")
#' )
#' d <- deliberate(panel, "Adopt a four-day work week for one pilot year.")
#' d$tally
#' d$decision
#' }
#' @export
deliberate <- function(agents, proposal, rounds = 2L,
                       options = c("yes", "no", "abstain"),
                       msg_mode = NULL, quiet = FALSE, ..., prompt_templates = NULL) {
  stopifnot(is.list(agents), length(agents) >= 2L)
  # `options` is a formal here (the vote choices), shadowing base::options, so
  # qualify the option set/restore explicitly.
  old_mm <- getOption("LLMRagent.msg_mode")
  base::options(LLMRagent.msg_mode = .msg_mode(msg_mode))
  on.exit(base::options(LLMRagent.msg_mode = old_mm), add = TRUE)
  for (a in agents) {
    if (!inherits(a, "Agent")) stop("`agents` must be Agent objects.", call. = FALSE)
  }
  nms <- vapply(agents, function(a) a$name, character(1))

  rc <- .run_open("deliberation",
                  design = list(proposal = proposal, rounds = rounds,
                                options = options),
                  agents = agents)
  on.exit(for (a in agents) a$bind_run(NULL), add = TRUE)

  tpl <- .prompt_templates(prompt_templates,
    dialogue_heading = .dialogue_heading,
    participant = "You are {{name}}, deliberating with colleagues on a proposal.",
    proposal = "Proposal: {{proposal}}",
    position = "State your current position and engage the strongest argument you disagree with.",
    brevity = "A few sentences only.",
    round = "Round {{round}}.",
    turn_cue = "Your contribution, {{name}}:",
    vote_system = "The deliberation has ended.",
    vote_proposal = "Proposal: {{proposal}}",
    vote_cue = "Cast your vote now ({{options}}) with a one-sentence reason.",
    vote_position = "Vote your honest position, which may differ from what you said publicly.")
  rc$prompt_templates <- tpl
  transcript <- tibble::tibble(turn = integer(0), round = integer(0),
                               speaker = character(0), text = character(0))
  t <- 0L
  # rounds = 0 means no discussion: the panel goes straight to the vote.
  for (r in seq_len(max(0L, as.integer(rounds)))) {
    for (i in seq_along(agents)) {
      spk <- agents[[i]]
      sys <- paste(c(
        spk$persona,
        .prompt_text(tpl$participant, name = spk$name),
        .prompt_text(tpl$proposal, proposal = proposal),
        tpl$position, tpl$brevity), collapse = "\n")
      turn_cue <- paste(.prompt_text(tpl$round, round = r),
                        .prompt_text(tpl$turn_cue, name = spk$name))
      text <- spk$reply(
        .dialogue_messages(transcript, spk$name, sys, turn_cue, heading = tpl$dialogue_heading),
        ...)
      t <- t + 1L
      transcript <- rbind(transcript, tibble::tibble(
        turn = t, round = r, speaker = spk$name, text = text))
      if (!quiet) cli::cli_text("{.strong {spk$name}} (round {r}): {text}")
    }
  }

  vote_schema <- list(
    type = "object",
    properties = list(
      vote = list(type = "string", enum = as.list(options)),
      reason = list(type = "string")
    ),
    required = list("vote", "reason")
  )
  votes <- lapply(agents, function(a) {
    # A private vote is the agent continuing from its own prior turns, so the
    # transcript role-flips (the agent's own contributions -> assistant) while
    # the vote framing leads as system.
    vote_sys <- paste(c(a$persona, paste(tpl$vote_system,
      .prompt_text(tpl$vote_proposal, proposal = proposal))), collapse = "\n")
    vote_cue <- paste(.prompt_text(tpl$vote_cue, options = paste(options, collapse = "/")),
                      tpl$vote_position)
    v <- a$ask_structured(
      .dialogue_messages(transcript, a$name, vote_sys, vote_cue, heading = tpl$dialogue_heading),
      schema = vote_schema, ...)
    vote <- v[["vote"]]
    reason <- v[["reason"]]
    if (!is.character(vote) || length(vote) != 1L || !vote %in% options) {
      vote <- NA_character_
      .record_fallback(rc, a, "unparsed",
        sprintf("The vote from %s could not be parsed and was left out of the tally.", a$name))
    }
    if (!is.character(reason) || length(reason) != 1L) reason <- NA_character_
    tibble::tibble(voter = a$name, vote = vote, reason = reason)
  })
  votes <- do.call(rbind, votes)
  tally <- table(factor(votes$vote, levels = options))
  top <- names(tally)[tally == max(tally)]
  decision <- if (sum(tally) && length(top) == 1L) top else NA_character_
  if (!quiet) {
    cli::cli_text("{.strong Vote}: {paste(sprintf('%s=%d', names(tally), as.integer(tally)), collapse = ', ')}")
  }
  structure(list(transcript = transcript, votes = votes, tally = tally,
                 decision = decision, proposal = proposal,
                 provenance = .run_close(rc)),
            class = "agent_deliberation")
}

#' @exportS3Method as_agent_run agent_deliberation
as_agent_run.agent_deliberation <- function(x, ...) {
  prov <- x$provenance
  utt <- .utterances_from_dialogue(x$transcript, prov$run_id)
  arts <- list(votes = x$votes, tally = as.data.frame(x$tally))
  .run_from_provenance(prov, utterances = utt, artifacts = arts)
}

#' @export
print.agent_deliberation <- function(x, ...) {
  cat(sprintf("<agent_deliberation | %d utterance(s), %d voter(s)>\nProposal: %s\n",
              nrow(x$transcript), nrow(x$votes), x$proposal))
  cat("Tally:",
      paste(sprintf("%s=%d", names(x$tally), as.integer(x$tally)), collapse = ", "),
      "| decision:", if (!sum(x$tally)) "no valid votes" else
        if (is.na(x$decision)) "tie" else x$decision, "\n")
  if (anyNA(x$votes$vote)) cat("Unparsed votes:", sum(is.na(x$votes$vote)), "\n")
  cat("Transcript in $transcript; votes with reasons in $votes.\n")
  invisible(x)
}

#' @export
as.data.frame.agent_deliberation <- function(x, ...) {
  as.data.frame(x$transcript, ...)
}
