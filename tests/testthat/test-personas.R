test_that("An agent uses the brief and keeps the persona frame", {
  p <- persona_frame("A cyclist", source = "survey", id = "A")
  expect_s3_class(p, "llmragent_persona_frame")
  expect_s3_class(p, "persona_frame")

  sent <- local_replies("Yes")
  a <- test_agent(persona = p)
  a$reply("Do you ride?")
  expect_equal(sent$messages[[1]][["system"]], as.character(p))
  expect_equal(a$persona_frame(), p)
})

test_that("Persona variants cover every combination and identify their parent", {
  p <- persona_frame("A commuter", id = "rider")
  variants <- persona_variants(p, list(age = c(25, 60), route = c("bus", "rail")),
                               prompt_templates = list(attributes = "Profile {{attributes}}"))
  expect_setequal(paste(variants$age, variants$route),
                  c("25 bus", "25 rail", "60 bus", "60 rail"))
  expect_equal(variants$variant_of, rep(p$id, 4))
  expect_equal(variants$id, persona_audit(variants)$id)
  expect_equal(anyDuplicated(variants$id), 0L)
  expect_match(as.character(variants$persona[[1]]), "Profile")
})

test_that("Lexical flags remain available when model scores are missing", {
  people <- list(persona_frame("A nurse who works nights."),
                 persona_frame("All women naturally prefer comfort over risk."))
  flags <- persona_audit(people)
  expect_equal(flags$flag_lexical, c(FALSE, TRUE))
  expect_equal(flags$caricature_score, c(NA_real_, NA_real_))
  expect_equal(diagnostics(flags)$n_model_failures, 0)

  local_mocked_bindings(llm_judge = function(...) stop("Offline"), .package = "LLMR")
  expect_warning(unscored <- persona_audit(people, config = test_config()))
  expect_equal(unscored$flag_lexical, flags$flag_lexical)
  expect_equal(unscored$essentialism_score, c(NA_real_, NA_real_))
  expect_equal(diagnostics(unscored)$n_model_failures, 2)
})
