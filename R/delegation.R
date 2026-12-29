#' Use an agent as a tool for other agents
#'
#' A supervisor agent can ask a specialist agent a question with this tool.
#' The specialist receives the question through `$reply()` and answers
#' without using chat memory.
#'
#' The supervisor records the tool call. The specialist records its own
#' model calls in `$usage()` and `$trace()`. When the specialist exhausts
#' its [budget()], the tool returns an error message to the supervisor.
#'
#' @param x The [Agent] to use as a tool.
#' @param name Tool name shown to the calling model. The default starts
#'   with `ask_` and adds the agent's name in lowercase. Each run of
#'   characters outside `a-z`, `0-9` and `_` becomes one underscore.
#'   For example, `"City - Planner"` becomes `"ask_city_planner"`.
#' @param description Tell the supervisor when to consult the specialist.
#'   The default names the specialist and asks for a self-contained question.
#'   It includes the first sentence of the persona if available.
#' @return An `LLMR::llm_tool()` object, ready for `agent(tools = ...)`.
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.3)
#'
#' statistician <- agent("Stat", cfg,
#'   persona = "A PhD statistician. Precise about assumptions and pitfalls.",
#'   budget  = budget(max_calls = 5))   # the specialist has its own ceiling
#' historian <- agent("Hist", cfg,
#'   persona = "An economic historian. Strong on institutional context.")
#'
#' supervisor <- agent("Lead", cfg,
#'   persona = "A research lead. Consult your specialists, then synthesize.",
#'   tools = list(agent_as_tool(statistician), agent_as_tool(historian)))
#'
#' supervisor$chat(
#'   "We observe falling crime and rising policing budgets across cities.
#'    What would it take to argue causality here?")
#' statistician$usage()   # Check whether the lead consulted this agent.
#' }
#' @seealso [agent()], [agent_pipeline()], [agent_fanout_synthesis()]
#' @export
agent_as_tool <- function(x, name = NULL, description = NULL) {
  stopifnot(inherits(x, "Agent"))
  nm <- name %||% paste0("ask_", gsub("[^a-z0-9_]+", "_", tolower(x$name)))
  desc <- description %||% {
    brief <- if (is.null(x$persona)) "" else {
      first <- sub("([.!?]).*$", "\\1", trimws(x$persona))
      paste0(" ", first)
    }
    paste0("Consult ", x$name, ".", brief,
           " Send one complete, self-contained question;",
           " it sees nothing but your message.")
  }
  tool <- LLMR::llm_tool(
    function(question) x$reply(as.character(question)[1]),
    name = nm,
    description = desc,
    parameters = list(question = list(
      type = "string",
      description = "A complete, self-contained question or task."))
  )
  # Link the specialist so a run that includes the supervisor also binds the
  # specialist: its consultation spans then nest in the same run's event graph.
  attr(tool, "delegate_agent") <- x
  tool
}

# Collect direct specialists so their consultations can share the run ID.
#' @keywords internal
#' @noRd
.delegate_agents <- function(agent) {
  tls <- tryCatch(agent$tools, error = function(e) list())
  out <- list()
  for (t in tls) {
    da <- attr(t, "delegate_agent")
    if (inherits(da, "Agent")) out[[length(out) + 1L]] <- da
  }
  out
}
