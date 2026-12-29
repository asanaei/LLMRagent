# Saved configurations can refer to keys by environment variable name.

#' Save an agent to disk
#'
#' The RDS file holds the agent's persona, configuration, memory, budget
#' counters, trace and any guardrail functions. Reattach tools with
#' `load_agent(tools = ...)`. Use a trusted file because it can contain R
#' functions.
#'
#' `save_agent()` rejects literal API keys in the model configurations of
#' the agent, its memory and any specialists from [agent_as_tool()].
#' It also checks configurations that saved functions capture in their
#' local environments. It cannot detect keys stored as ordinary text.
#' Use [LLMR::llm_api_key_env()] to refer to an environment variable.
#'
#' @param x An [Agent].
#' @param path File path (`.rds`).
#' @return `path`, invisibly.
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' a <- agent("Ada", cfg, persona = "Terse.", quiet = TRUE)
#' a$memory$add("user", "The project deadline is March 3.")
#' path <- tempfile(fileext = ".rds")
#' save_agent(a, path)
#'
#' ada <- load_agent(path)
#' ada$transcript()   # the memory came along
#' unlink(path)
#'
#' \dontrun{
#' # Set GROQ_API_KEY before asking the agent.
#' ada$chat("When is the deadline?")
#' }
#' @seealso [load_agent()]
#' @export
save_agent <- function(x, path) {
  stopifnot(inherits(x, "Agent"))
  state <- list(
    llmragent_version = as.character(utils::packageVersion("LLMRagent")),
    name = x$name,
    persona = if (!is.null(x$persona_frame())) x$persona_frame() else x$persona,
    config = x$config,
    memory = x$memory$state(),
    spans = x$internal_spans(),
    agent_id = x$id(),
    usage = as.list(x$usage()[1, c("calls", "tokens_sent",
                                   "tokens_received", "tokens_total", "tool_calls", "n_unknown_usage")]),
    budget = x$budget,
    guardrails = x$guardrail_set()
  )
  # Serialized closures carry their local bindings and enclosing environments.
  visited <- list(globalenv(), baseenv(), emptyenv())
  check_keys <- function(value) {
    if (inherits(value, "llmr_secret_literal")) {
      stop("A config carries a literal API key. Use LLMR::llm_api_key_env() ",
           "and save again.", call. = FALSE)
    }
    if (is.function(value)) check_keys(environment(value))
    if (is.environment(value)) {
      if (isNamespace(value) || startsWith(environmentName(value), "package:") ||
          any(vapply(visited, identical, logical(1), value))) return()
      visited[[length(visited) + 1L]] <<- value
      check_keys(parent.env(value))
      for (name in ls(value, all.names = TRUE)) {
        binding <- if (bindingIsActive(name, value)) activeBindingFunction(name, value) else
          get(name, envir = value, inherits = FALSE)
        check_keys(binding)
      }
    }
    if (is.list(value)) for (item in value) check_keys(item)
    for (attr in attributes(value)) check_keys(attr)
  }
  # A delegate can refer back to its supervisor.
  seen <- list()
  check_agent <- function(a, data) {
    if (any(vapply(seen, identical, logical(1), a))) return()
    seen[[length(seen) + 1L]] <<- a
    check_keys(data)
    if (is.function(a$memory$.embed_config)) check_keys(a$memory$.embed_config())
    for (delegate in .delegate_agents(a))
      check_agent(delegate, list(delegate$config, delegate$memory$state(), delegate$guardrail_set()))
  }
  check_agent(x, state)
  saveRDS(state, path)
  invisible(path)
}

#' Load an agent from disk
#'
#' The agent keeps its memory and budget counters. The elapsed time
#' limit starts again on its first call after loading. If the file
#' lacks a count of calls with incomplete usage, `n_unknown_usage`
#' is `NA`.
#'
#' @param path File path written by [save_agent()].
#' @param tools Tools to attach to the restored agent.
#' @param embed_config Required only when the saved agent used
#'   [memory_recall()]. Without it, the agent uses a plain buffer
#'   and the function warns.
#' @return An [Agent].
#' @examples
#' path <- tempfile(fileext = ".rds")
#' save_agent(agent("Ada", LLMR::llm_config("groq", "openai/gpt-oss-20b"),
#'                  quiet = TRUE), path)
#' load_agent(path)
#' unlink(path)
#' @seealso [save_agent()], [budget()]
#' @export
load_agent <- function(path, tools = list(), embed_config = NULL) {
  state <- readRDS(path)
  if (!is.list(state) || is.null(state$name) || is.null(state$config)) {
    stop("File does not contain a saved LLMRagent agent.", call. = FALSE)
  }
  mem <- memory_restore(state$memory, embed_config = embed_config)
  out <- agent(name = state$name, config = state$config,
               persona = state$persona, tools = tools, memory = mem,
               budget = state$budget %||% budget(),
               guardrails = state$guardrails)
  out$restore_accounting(usage = state$usage, spans = state$spans,
                         agent_id = state$agent_id)
  out
}
