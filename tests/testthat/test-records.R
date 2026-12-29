test_that("An agent keeps its run ID across conversions", {
  local_replies("Bus")
  a <- test_agent()
  a$chat("Travel?")
  run <- as_agent_run(a)
  expect_s3_class(run, "agent_run")
  expect_equal(as_agent_run(a)$run_id, run$run_id)
})

test_that("A completed conversation keeps its participants' memory after reset", {
  local_replies("Private reply", "Public answer")
  a <- test_agent()
  a$chat("Aside")
  talk <- conversation(list(a, test_agent("Bo")), "Travel", max_turns = 1, quiet = TRUE)
  reset(a)
  run <- as_agent_run(talk)
  expect_equal(tibble::as_tibble(run, "state")$content, c("Aside", "Private reply"))
  expect_equal(tibble::as_tibble(run, "call")$response_text, "Public answer")
})

test_that("An unavailable record leaves the reply visible and call counts unknown", {
  local_replies("Kept")
  local_mocked_bindings(llm_response_record = function(...) stop("Record unavailable"),
                        .package = "LLMR")
  a <- test_agent()
  expect_warning(answer <- a$chat("Question"))
  expect_equal(answer, "Kept")
  run <- as_agent_run(a)
  expect_equal(tibble::as_tibble(run, "event")$status, "unrecorded")
  expect_error(tibble::as_tibble(run, "call"))
  expect_warning(counts <- diagnostics(run))
  expect_true(is.na(counts$n_calls))
})

test_that("Reports include a closing note only on request", {
  local_replies("Yes")
  a <- test_agent()
  a$chat("Support?")
  run <- as_agent_run(a)
  note <- "This sample covers only riders."
  text <- report(run, limits_note = note)
  expect_s3_class(text, "agent_report")
  expect_true(note %in% text)
  expect_identical(report(a), report(run, limits_note = FALSE))
  expect_lt(length(report(a)), length(text))
  expect_lt(length(report(a)), length(report(run, limits_note = TRUE)))
})

test_that("The viewer escapes HTML in replies", {
  local_replies("<b>Unformatted</b>")
  a <- test_agent()
  a$chat("Example")
  page <- view_run(a, open = FALSE)
  expect_s3_class(page, "agent_inspector_path")
  html <- paste(readLines(page, warn = FALSE), collapse = "\n")
  expect_match(html, "&lt;b&gt;Unformatted&lt;/b&gt;", fixed = TRUE)
  expect_false(grepl("<b>Unformatted</b>", html, fixed = TRUE))
})
