test_that("A data frame becomes a node output and the gate holds the following step", {
  flow <- agent_workflow("Counts") |>
    add_node("table", function(s) data.frame(n = s$input)) |>
    add_node("gate", human_gate("Check counts")) |>
    add_node("double", function(s) 2 * s$table$n) |>
    add_edge("table", "gate", when = function(s) s$input > 0) |>
    add_edge("gate", "double")
  run <- run_workflow(flow, input = 4)
  expect_equal(run$status, "paused")
  expect_equal(run$state$table, data.frame(n = 4))
  expect_null(run$state$double)
  done <- resume_workflow(run$checkpoint)
  expect_equal(done$status, "done")
  expect_equal(done$steps$node, "double")
  expect_equal(done$state$double, 8)
})

test_that("A fork retries a failed node with the branch input", {
  flow <- agent_workflow("Rate") |>
    add_node("count", function(s) length(s$input)) |>
    add_node("rate", function(s) {
      if (s$days == 0) stop("Missing exposure")
      s$count / s$days
    }) |>
    add_edge("count", "rate")
  run <- run_workflow(flow, input = 1:6, state = list(days = 0))
  expect_equal(run$status, "failed")
  branch <- fork_workflow(run, flow, mutate = function(s) {
    s$days <- 2
    s
  })
  expect_equal(branch$steps$node, "rate")
  expect_equal(branch$state$rate, 3)
  expect_equal(run$state$days, 0)
})

test_that("Resuming after an edge error retries the decision without repeating work", {
  visits <- 0L
  ready <- FALSE
  flow <- agent_workflow("Route") |>
    add_node("count", function(s) visits <<- visits + 1L) |>
    add_node("end", function(s) "done") |>
    add_edge("count", "end", when = function(s) {
      if (!ready) stop("Waiting for data")
      TRUE
    })
  run <- run_workflow(flow)
  expect_equal(run$status, "failed")
  ready <- TRUE
  done <- resume_workflow(run$checkpoint_dir, flow)
  expect_equal(done$state$end, "done")
  expect_equal(visits, 1)
})

test_that("A loop records each visit and stops at the step limit", {
  limit <- 3
  flow <- agent_workflow("Count") |>
    add_node("tick", function(s) list(n = s$n + 1)) |>
    add_edge("tick", "tick", when = function(s) s$n < limit)
  expect_error(run_workflow(flow, state = list(n = 0), max_steps = 2),
               class = "llmragent_workflow_error")
  run <- run_workflow(flow, state = list(n = 0))
  expect_equal(run$steps$node, rep("tick", 3))
})
