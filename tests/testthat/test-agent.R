test_that("Chat remembers the last exchange and a separate reply leaves it intact", {
  sent <- local_replies("North", "East", "West")
  a <- test_agent(persona = "A guide", memory = memory_buffer(keep = 2))
  expect_equal(a$chat("Where?"), "North")
  expect_equal(a$reply("Aside"), "East")
  a$chat("Next?")

  context <- sent$messages[[3]]
  expect_equal(vapply(context, "[[", "", "content"),
               c("A guide", "Where?", "North", "Next?"))
  expect_equal(a$transcript()$content, c("Next?", "West"))
  reset(a)
  expect_equal(nrow(a$transcript()), 0)
  expect_equal(a$usage()$calls, 3)
  expect_equal(a$usage()$tokens_total, 45)
})

test_that("A streamed chat saves one complete answer and charges one call", {
  stream <- function(config, messages, callback, ...) {
    callback("North")
    callback("west")
    model_reply("Northwest")
  }
  local_mocked_bindings(call_llm_stream = stream, .package = "LLMR")
  a <- test_agent()
  expect_equal(a$chat("Where?", stream = TRUE), "Northwest")
  expect_equal(a$transcript()$content, c("Where?", "Northwest"))
  expect_equal(a$usage()$calls, 1)
})

test_that("A failed call keeps its error and leaves memory untouched", {
  outage <- rlang::error_cnd("service_unavailable", message = "Offline")
  local_replies("Kept", outage)
  a <- test_agent()
  a$chat("First")
  expect_error(a$chat("Second"), class = "service_unavailable")
  expect_equal(a$transcript()$content, c("First", "Kept"))

  calls <- tibble::as_tibble(as_agent_run(a), "call")
  expect_equal(calls$success, c(TRUE, FALSE))
  expect_equal(calls$response_text, c("Kept", NA))
  expect_equal(a$trace()$note[2], "service_unavailable")
  expect_equal(diagnostics(a)$n_failed, 1)
})

test_that("A token budget warns about missing counts and stops at recorded use", {
  sent <- local_replies("Yes", model_reply("No", sent = NA_integer_))
  a <- test_agent(budget = budget(max_tokens = 20))
  a$chat("First")
  a$chat("Second")
  expect_equal(a$usage()$n_unknown_usage, 1)
  expect_equal(diagnostics(a)$n_unknown_tokens, 1)
  expect_warning(expect_error(a$chat("Third"), class = "llmragent_budget_error"))
  expect_length(sent$messages, 2)
})

test_that("Summarizing older messages uses a call and keeps the recent exchange", {
  sent <- local_replies("Blue", "Large", "Blue house", "Oak Street")
  a <- test_agent(memory = memory_summary(threshold_chars = 10, keep_last = 2),
                  budget = budget(max_calls = 4))
  a$chat("Color?")
  a$chat("Size?")
  a$chat("Address?")
  context <- a$transcript()$content
  expect_match(context[1], "Blue house")
  expect_equal(context[-1], c("Size?", "Large", "Address?", "Oak Street"))
  expect_error(a$chat("Owner?"), class = "llmragent_budget_error")
  expect_length(sent$messages, 4)
})

test_that("Recall retrieves the closest older message and charges for embeddings", {
  # Each text lies on one of two axes, depending on whether it mentions a bus.
  embed <- function(texts, ...) {
    bus <- grepl("bus", texts)
    cbind(as.numeric(bus), as.numeric(!bus))
  }
  local_mocked_bindings(get_batched_embeddings = embed, .package = "LLMR")
  sent <- local_replies("Take the bus", "Monday", "At noon")
  cfg <- LLMR::llm_config("gemini", "offline", embedding = TRUE)
  a <- test_agent(memory = memory_recall(cfg, keep_recent = 2, k = 1))
  a$chat("How?")
  a$chat("Which day?")
  a$chat("When is the bus?")
  expect_match(sent$messages[[3]][[1]]$content, "Take the bus")
  expect_equal(sum(a$trace()$event == "embed"), 2)
  expect_equal(a$usage()$calls, 5)
})

test_that("A saved agent keeps its conversation and remaining call budget", {
  sent <- local_replies("Paris", "France")
  a <- test_agent(budget = budget(max_calls = 2))
  a$chat("City?")
  path <- tempfile()
  save_agent(a, path)
  b <- load_agent(path)
  expect_equal(b$transcript(), a$transcript())
  expect_equal(b$reply("Country?"), "France")
  expect_error(b$reply("Region?"), class = "llmragent_budget_error")
  expect_length(sent$messages, 2)
})

test_that("An absent count of calls with missing usage stays unknown on load", {
  # This file format records totals without a count of unreported usage.
  path <- tempfile()
  saveRDS(list(name = "Ada", config = test_config(),
               memory = list(class = "MemoryBuffer", msgs = list(), params = list(keep = 2L)),
               usage = list(calls = 1L, tokens_sent = 10L, tokens_received = 5L)),
          path)
  usage <- load_agent(path)$usage()
  expect_equal(usage$calls, 1)
  expect_true(is.na(usage$n_unknown_usage))
})

test_that("Saving refuses a literal key even in the summary model", {
  literal <- suppressWarnings(test_config(api_key = "placeholder"))
  path <- tempfile()
  expect_error(save_agent(agent("Ada", literal), path))
  expect_error(save_agent(test_agent(memory = memory_summary(config = literal)), path))
  expect_false(file.exists(path))
})
