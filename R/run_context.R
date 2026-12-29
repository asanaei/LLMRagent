# Each shared run stamps its agents' events with one run ID and collects
# them when the run ends.

# Time keeps IDs sortable. The process ID and counter distinguish IDs
# created in the same second.
.llmragent_id_counter <- local({
  n <- 0L
  function() { n <<- n + 1L; n }
})

#' Mint a short, unique id with a kind prefix
#' @keywords internal
#' @noRd
.llmragent_id <- function(prefix = "id") {
  ts <- format(Sys.time(), "%Y%m%d%H%M%S")
  sprintf("%s-%s-%d-%06d", prefix, ts, Sys.getpid(), .llmragent_id_counter())
}

#' Open a run context
#'
#' Mints a run id, ensures each participating agent has a stable id, and binds
#' each agent so its subsequently-created spans carry this run id. Returns a
#' handle (a small environment) the closing call and the materializer read.
#' @keywords internal
#' @noRd
.run_open <- function(kind, design = list(), agents = list()) {
  if (inherits(agents, "Agent")) agents <- list(agents)
  # Pull in specialists reachable through delegate-tools so their consultation
  # spans land in the same run. De-duplicate by agent id (an agent may appear as
  # both a participant and a delegate).
  delegates <- unlist(lapply(agents, .delegate_agents), recursive = FALSE)
  all_agents <- c(agents, delegates)
  if (length(all_agents)) {
    ids <- vapply(all_agents, function(a) a$id(), character(1))
    all_agents <- all_agents[!duplicated(ids)]
  }
  rc <- new.env(parent = emptyenv())
  rc$run_id <- .llmragent_id("run")
  rc$kind <- kind
  rc$design <- design
  rc$agents <- all_agents
  rc$fallbacks <- list()
  rc$created_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  rc$llmr_log <- LLMR::llm_log_active()$path
  # Save the starting event counts so the run collects only its own events.
  rc$marks <- vapply(all_agents, function(a) length(a$internal_spans()), integer(1))
  for (a in all_agents) a$bind_run(rc$run_id)
  rc
}

.record_fallback <- function(rc, agent, status, note) {
  at <- Sys.time()
  rc$fallbacks[[length(rc$fallbacks) + 1L]] <- list(
    span_id = .llmragent_id("span"), run_id = rc$run_id, agent_id = agent$id(),
    event_type = "fallback", status = status, note = note,
    started_at = at, ended_at = at)
  warning(note, call. = FALSE)
}

.run_templates <- function(agents, templates = NULL) {
  personas <- lapply(unname(agents), function(a) a$persona_frame()$prompt_templates)
  if (any(lengths(personas))) templates$personas <- personas
  templates
}

#' Close a run context: unbind agents and return consolidated provenance
#'
#' Returns a list carrying the run id, kind, design, the participants tibble,
#' and the events recorded during the run. [as_agent_run()] reads this
#' list from the result's `provenance` field.
#' @keywords internal
#' @noRd
.run_close <- function(rc) {
  agents <- rc$agents
  for (a in agents) a$bind_run(NULL)

  ev_rows <- list()
  for (i in seq_along(agents)) {
    a <- agents[[i]]
    sp <- a$internal_spans()
    from <- rc$marks[[i]] + 1L
    if (from <= length(sp)) {
      run_sp <- sp[from:length(sp)]
      run_sp <- Filter(function(s) identical(s$run_id %||% NA_character_, rc$run_id), run_sp)
      ev_rows <- c(ev_rows, run_sp)
    }
  }

  participants <- if (length(agents)) {
    do.call(rbind, lapply(agents, function(a) tibble::tibble(
      agent_id = a$id(), name = a$name,
      provider = a$config$provider %||% NA_character_,
      model = a$config$model %||% NA_character_)))
  } else .empty_participants()

  list(
    run_id = rc$run_id,
    kind = rc$kind,
    design = rc$design,
    created_at = rc$created_at,
    llmr_log = rc$llmr_log,
    participants = participants,
    spans = c(ev_rows, rc$fallbacks),
    prompt_templates = .run_templates(agents, rc$prompt_templates),
    agents = agents,
    snapshot = list(state = .state_of_agents(agents, rc$run_id)),
    pkg_versions = .llmragent_pkg_versions()
  )
}

.llmragent_pkg_versions <- function() {
  list(
    LLMRagent = as.character(utils::packageVersion("LLMRagent")),
    LLMR      = as.character(utils::packageVersion("LLMR")),
    R         = as.character(getRversion())
  )
}
