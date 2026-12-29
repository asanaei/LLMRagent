test_that("Each result or failure stays with its condition and replication", {
  design <- data.frame(site = c("East", "West"))
  sample_site <- function(cond, rep) {
    if (cond$site == "East" && rep == 2) stop("Closed")
    paste(cond$site, rep)
  }
  out <- agent_experiment(design, sample_site, reps = 2, quiet = TRUE)
  expect_s3_class(out, "agent_experiment")
  expect_equal(out$site, c("East", "East", "West", "West"))
  expect_equal(out$rep, c(1, 2, 1, 2))
  expect_equal(out$result, list("East 1", NULL, "West 1", "West 2"))
  expect_equal(which(!is.na(out$error)), 2)
  expect_equal(diagnostics(out)$failure_rate, 1/4)
  expect_s3_class(report(out), "agent_report")
  expect_error(agent_experiment(design, sample_site, reps = 1.5), "reps")
  expect_error(agent_experiment(data.frame(result = 1), sample_site))
})

test_that("Parallel replications preserve the caller's random stream", {
  skip_if_not_installed("future.apply")
  withr::local_seed(17)
  draw <- function(cond, rep) runif(1)
  out <- agent_experiment(data.frame(x = 1), draw, reps = 2, parallel = TRUE, quiet = TRUE)
  next_draw <- runif(1)
  set.seed(17)
  expect_equal(next_draw, runif(1))
  expect_true(all(is.na(out$error)))
  expect_false(identical(out$result[[1]], out$result[[2]]))
})

test_that("Leakage checks distinguish independent cells from shared agents", {
  a <- test_agent()
  expect_true(check_state_leakage(list(a, test_agent()))$clean)
  shared <- check_state_leakage(list(a, a))
  expect_false(shared$clean)
  expect_equal(shared$leaks$kind, "shared_agent_instance")
  a$memory$add("user", "Bus")
  expect_true("memory_bleed" %in% check_state_leakage(list(a, a))$leaks$kind)
})

test_that("An incomplete experiment keeps successful calls and cannot rule out leakage", {
  local_replies("North")
  trial <- function(cond, rep) {
    if (rep == 2) stop("Unavailable")
    a <- test_agent()
    a$chat(cond$question)
    a
  }
  out <- agent_experiment(data.frame(question = "Where?"), trial, reps = 2, quiet = TRUE)
  expect_warning(run <- as_agent_run(out))
  expect_equal(tibble::as_tibble(run, "call")$response_text, "North")
  expect_warning(partial <- check_state_leakage(out))
  expect_true(is.na(partial$clean))
  expect_equal(partial$unexamined$cell, 2)
})

test_that("Numeric comparisons use the first level of each axis as the baseline", {
  score <- function(cond, rep, perturb) {
    cfg <- perturb$config
    offset <- if (cfg$model == "large") 10 else 0
    offset + cfg$model_params$temperature
  }
  out <- agent_robustness(score, config = test_config(),
                          vary = list(model = vary_models("small", "large"),
                                      temperature = vary_temperature(0, 1)))
  rows <- out$by_axis
  expect_equal(rows$delta_mean[rows$axis == "model"], c(0, 10))
  expect_equal(rows$delta_mean[rows$axis == "temperature"], c(0, 1))
})

test_that("Each cell uses the selected wording, persona and option order", {
  choose <- function(cond, rep, perturb) {
    if (!grepl("commuter", perturb$persona("Rider"))) stop("Missing persona")
    paste(perturb$prompt("Travel"), perturb$reorder(c("bus", "rail"))[1])
  }
  out <- agent_robustness(choose, vary = list(
    persona = vary_persona("commuter"),
    prompt = vary_prompt(short = "How?", long = "How do you travel?"),
    option_order = vary_option_order("as_is", "reverse")
  ))
  expect_setequal(out$cells$measure_value, c(
    "How? bus", "How? rail", "How do you travel? bus", "How do you travel? rail"
  ))
  expect_equal(out$by_axis$delta_mean, rep(NA_real_, 5))
})

test_that("Failed runs and missing measurements cannot establish stability", {
  score <- function(cond, rep) {
    if (cond$model == "large") stop("Unavailable")
    NA_real_
  }
  expect_warning(out <- agent_robustness(score, vary = list(model = c("small", "large"))))
  expect_equal(diagnostics(out)$failure_rate, 1)
  expect_equal(out$by_axis$dispersion, c(NA_real_, NA_real_))
  expect_true(is.na(out$overall$fragile))
})

test_that("A dropped setting leaves the comparison unknown", {
  run <- function(cond, rep) {
    reply <- model_reply("yes")
    reply$adjustments <- data.frame(param = "temperature", action = "dropped",
                                    declared = as.character(cond$temperature), sent = NA_character_)
    reply
  }
  expect_warning(out <- agent_robustness(run, vary = list(temperature = c(0, 1)),
                                         measure = "text"))
  expect_equal(out$axis_status[["temperature"]], "not applied")
  expect_equal(out$by_axis$instability, c(NA_real_, NA_real_))
})
