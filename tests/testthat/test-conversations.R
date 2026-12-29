test_that("Speakers take turns with their own settings until the stopping rule fires", {
  sent <- local_replies("Bike", "Bus", "Both")
  walkers <- test_config(temperature = 0.2)
  riders <- test_config()
  pair <- list(agent("Jo", walkers), agent("Sam", riders))
  talk <- conversation(pair, "Commuting", opening = "How do you travel?",
                       stop_when = function(x) nrow(x) == 4, quiet = TRUE)
  expect_s3_class(talk, "agent_conversation")
  expect_equal(as.data.frame(talk)$speaker, c("Facilitator", "Jo", "Sam", "Jo"))
  expect_equal(talk$transcript$turn, 0:3)
  expect_equal(tibble::as_tibble(as_agent_run(talk))$text,
               c("How do you travel?", "Bike", "Bus", "Both"))
  expect_equal(lapply(sent$configs, "[[", "model_params"),
               list(walkers$model_params, riders$model_params, walkers$model_params))
})

test_that("An ineligible moderator choice warns and records a random selection", {
  local_replies('{"next_speaker":"Jo"}', "Bike", '{"next_speaker":"Jo"}', "Bus")
  pair <- list(test_agent("Jo"), test_agent("Sam"))
  expect_warning(talk <- conversation(pair, "Travel", turn_policy = "moderator",
                                      moderator = test_agent(), max_turns = 2, quiet = TRUE))
  expect_equal(talk$transcript$speaker, c("Jo", "Sam"))
  events <- tibble::as_tibble(as_agent_run(talk), "event")
  expect_equal(events$status[events$event_type == "fallback"], "random_speaker")
})

test_that("A debate keeps the chosen wording and the judge's verdict", {
  sent <- local_replies("Yes", "No", "Cheap", "Slow", "Build", "Wait",
                        '{"winner":"Jo","confidence":0.7,"reasoning":"Cost"}')
  result <- debate(test_agent("Jo"), test_agent("Sam"), "Build a bridge",
                   rounds = 1, judge = test_agent(), quiet = TRUE,
                   prompt_templates = list(brevity = "Use six words."))
  expect_equal(as.data.frame(result)$phase, rep(c("opening", "rebuttal", "closing"), each = 2))
  expect_equal(result$verdict$winner, "Jo")
  expect_true(any(grepl("Use six words.", unlist(sent$messages[[1]]), fixed = TRUE)))
  expect_equal(as_agent_run(result)$prompt_templates$brevity, "Use six words.")
})

test_that("A focus group rotates the first speaker and keeps the moderator's summary", {
  local_replies("Bike", "Bus", "Cost", "Speed", "Both avoid traffic")
  group <- focus_group(test_agent(), list(test_agent("Jo"), test_agent("Sam")),
                       "Travel", questions = c("How?", "Why?"), quiet = TRUE)
  expect_equal(group$transcript$speaker, c("Ada", "Jo", "Sam", "Ada", "Sam", "Jo"))
  expect_equal(group$transcript$question_id, rep(1:2, each = 3))
  expect_equal(group$summary, "Both avoid traffic")
})

test_that("An interview pairs each answer with its question and includes requested follow-ups", {
  local_replies("By bus", "Which route?", "Seven", "At noon", "NONE")
  out <- interview(test_agent(), test_agent("Jo"), "Travel",
                   questions = c("How?", "When?"), quiet = TRUE)
  expect_equal(out$qa$type, c("scripted", "probe", "scripted"))
  expect_equal(out$qa$question, c("How?", "Which route?", "When?"))
  expect_equal(out$qa$answer, c("By bus", "Seven", "At noon"))
})

test_that("An invalid vote stays missing and a tied vote has no winner", {
  local_replies('{"vote":"yes"}', '{"vote":"maybe"}', '{"vote":"yes"}', '{"vote":"no"}')
  pair <- list(test_agent("Jo"), test_agent("Sam"))
  expect_warning(v <- deliberate(pair, "Build", rounds = 0, quiet = TRUE))
  expect_equal(v$votes$vote, c("yes", NA))
  expect_equal(v$decision, "yes")
  events <- tibble::as_tibble(as_agent_run(v), "event")
  expect_equal(events$status[events$event_type == "fallback"], "unparsed")

  tie <- deliberate(pair, "Build", rounds = 0, quiet = TRUE)
  expect_equal(as.integer(tie$tally), c(1, 1, 0))
  expect_true(is.na(tie$decision))
})
