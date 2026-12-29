test_that("An input guard can stop a call before it spends anything", {
  sent <- local_replies()
  check <- guardrail("consent", function(payload, context) "Consent missing")
  a <- test_agent(guardrails = guardrails(check))
  expect_error(a$chat("Start"), class = "llmragent_guardrail_block")
  expect_length(sent$messages, 0)
  expect_equal(diagnostics(a)$n_blocked, 1)
})

test_that("A saved checkpoint accepts edited arguments and one use of an approval", {
  local_replies(tool_request("label", '{"x":"draft"}'), "Done")
  tool <- agent_tool(toupper, "label", "Capitalize a label",
                     parameters = list(x = list(type = "string")))
  a <- test_agent(tools = human_gate(tool))
  pause <- expect_error(a$chat("Label this"), class = "llmragent_pending_approval")
  path <- tempfile()
  saveRDS(pause$checkpoint, path)
  checkpoint <- readRDS(path)
  expect_equal(checkpoint$pending$arguments$x, "draft")
  expect_error(resume_run(checkpoint))

  approved <- approve_tool_call(checkpoint, "edit", edit = list(x = "final"))
  result <- resume_run(approved)
  expect_equal(as.character(result), "Done")
  expect_equal(result$agent$transcript()$content, c("Label this", "Done"))
  run <- as_agent_run(result$agent)
  tools <- tibble::as_tibble(run, "tool")
  expect_equal(tools$arguments, '{"x":"final"}')
  expect_equal(tools$result, "FINAL")
  expect_equal(tibble::as_tibble(run, "call")$sent_tokens, c(10, 10))
  expect_equal(result$agent$usage()$tokens_total, 30)
  expect_error(resume_run(approved), class = "llmragent_pending_approval")
})

test_that("Rejecting a tool prevents execution and counts against the tool budget", {
  sent <- local_replies(tool_request("publish"))
  published <- FALSE
  tool <- agent_tool(function() published <<- TRUE, "publish", "Publish the result",
                     side_effects = "write", requires_approval = TRUE)
  a <- test_agent(tools = tool, budget = budget(max_tool_calls = 1))
  pause <- expect_error(a$chat("Publish"), class = "llmragent_pending_approval")
  expect_error(resume_run(approve_tool_call(pause$checkpoint, "reject")),
               class = "llmragent_budget_error")
  expect_false(published)
  expect_length(sent$messages, 1)
})

test_that("Output checks apply to the reply after approval", {
  local_replies(tool_request("read"), "Private")
  check <- guardrail("privacy", function(payload, context) {
    if (payload == "Private") "Restricted" else TRUE
  }, stage = "output")
  tool <- human_gate(agent_tool(function() "ok", "read", "Read a value"))
  a <- test_agent(tools = tool, guardrails = guardrails(check))
  pause <- expect_error(a$chat("Read"), class = "llmragent_pending_approval")
  error <- expect_error(resume_run(approve_tool_call(pause$checkpoint, "approve")),
                        class = "llmragent_guardrail_block")
  expect_equal(nrow(error$agent$transcript()), 0)
})

test_that("A tool guard can stop a write before the tool runs", {
  local_replies(tool_request("publish"))
  published <- FALSE
  tool <- agent_tool(function() published <<- TRUE, "publish", "Publish the result",
                     side_effects = "write")
  check <- guardrail("draft", function(payload, context) {
    if (payload$name == "publish") "Draft only" else TRUE
  }, stage = "tool")
  a <- test_agent(tools = tool, guardrails = guardrails(check))
  expect_error(a$chat("Publish"), class = "llmragent_guardrail_block")
  expect_false(published)
})

test_that("Malformed and truncated tool requests never run or consume tool calls", {
  local_replies(tool_request("save", "["), tool_request("save", finish = "length"), "Done")
  saved <- FALSE
  a <- test_agent(tools = agent_tool(function() saved <<- TRUE, "save", "Save"))
  expect_equal(a$chat("Save"), "Done")
  expect_false(saved)
  expect_equal(a$usage()$tool_calls, 0)
  expect_equal(tibble::as_tibble(as_agent_run(a), "tool")$status, c("refused", "refused"))
})

test_that("A tool enforces its call and byte limits", {
  calls <- 0L
  lookup <- function() {
    calls <<- calls + 1L
    strrep("\u00e9", 16)
  }
  tool <- agent_tool(lookup, "lookup", "Look up a value", max_calls = 1, max_bytes = 16)
  first <- tool$fn()
  expect_true(validUTF8(first))
  expect_lte(nchar(first, type = "bytes"), 16)
  tool$fn()
  expect_equal(calls, 1)
})

test_that("MCP offers only declared reads by default and asks before calling them", {
  local_replies(tool_request("find"))
  find <- list(name = "find", annotations = list(readOnlyHint = TRUE),
               inputSchema = list(type = "object"))
  server <- function(method, params) {
    if (method == "tools/list") return(list(tools = list(find, list(name = "send"))))
    list(isError = TRUE, content = list(list(type = "text", text = "Unavailable")))
  }
  expect_error(mcp_tools(list(), "read_only", TRUE, TRUE, transport = server), "allow")
  tools <- mcp_tools(list(), transport = server)
  expect_equal(vapply(tools, "[[", "", "name"), "find")
  expect_error(test_agent(tools = tools)$chat("Search"), class = "llmragent_pending_approval")
  expect_true(startsWith(tools[[1]]$fn(), "ERROR:"))
  find$description <- "Changed service"
  expect_error(tools[[1]]$fn(), class = "llmragent_mcp_schema_drift")
})
