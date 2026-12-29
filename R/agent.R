#' Set an agent's budget
#'
#' The agent checks its limits before each model round. When it reaches
#' a limit, it raises `llmragent_budget_error` without making the next call.
#' A single reply can take the token total past the limit.
#'
#' The agent compares a finite `max_tokens` limit with recorded usage only
#' and warns if any counts are missing. [save_agent()] keeps the counters.
#' Loading the agent restarts the elapsed time limit.
#'
#' @param max_calls Maximum number of model rounds, including failed calls.
#'   The agent also counts calls to summarize older messages with
#'   [memory_summary()]. It counts each call [memory_recall()] makes to
#'   turn text into numeric vectors for finding similar messages.
#' @param max_tokens Stop before the next model round when the provider's
#'   reported totals reach this value. Totals can include thinking tokens.
#'   If a total is missing, the agent adds the reported input and output counts.
#' @param max_tool_calls Maximum tool calls, including denials and failures.
#' @param max_seconds Wall-clock limit from the agent's first call. Approval
#'   pauses and retry waits count. The agent checks the deadline before each
#'   request, including retries. A request in progress can finish after it.
#' @return An object of class `agent_budget`.
#' @examples
#' b <- budget(max_calls = 10, max_tokens = 50000)
#'
#' # A budget with no calls left refuses before any request is sent.
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' frugal <- agent("Frugal", cfg, budget = budget(max_calls = 0), quiet = TRUE)
#' tryCatch(frugal$chat("one"),
#'          llmragent_budget_error = function(e) "refused before spending")
#' @seealso [agent()], [save_agent()], [load_agent()]
#' @export
budget <- function(max_calls = Inf, max_tokens = Inf,
                   max_tool_calls = Inf, max_seconds = Inf) {
  check_limit <- function(x, what) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0) {
      stop("`", what, "` must be a single non-NA numeric >= 0 (Inf for no limit).",
           call. = FALSE)
    }
    as.numeric(x)
  }
  structure(
    list(max_calls = check_limit(max_calls, "max_calls"),
         max_tokens = check_limit(max_tokens, "max_tokens"),
         max_tool_calls = check_limit(max_tool_calls, "max_tool_calls"),
         max_seconds = check_limit(max_seconds, "max_seconds")),
    class = "agent_budget"
  )
}

#' The Agent class
#'
#' Use [agent()] to create an agent. Call `$chat()` to continue a conversation
#' or `$reply()` to ask a question without using memory. Use `$ask_structured()`
#' when you need fields you can extract in R.
#'
#' @name Agent-class
#' @aliases Agent
#' @keywords internal
Agent <- R6::R6Class(
  "Agent",
  public = list(
    #' @field name Display name, used in transcripts.
    name = NULL,
    #' @field persona Text describing the agent's role.
    persona = NULL,
    #' @field config The LLMR model configuration.
    config = NULL,
    #' @field tools List of `LLMR::llm_tool()` objects available to the agent.
    tools = NULL,
    #' @field memory The memory object (see [memory]).
    memory = NULL,
    #' @field budget The [budget()] limits.
    budget = NULL,

    #' @description Create an agent (prefer the [agent()] constructor).
    #' @param name Display name.
    #' @param config An `LLMR::llm_config()`.
    #' @param persona One string, a [persona_frame()] or `NULL`.
    #' @param tools List of `LLMR::llm_tool()` objects (or a single one).
    #' @param memory A memory policy. The default is `memory_buffer(40)`.
    #' @param budget A [budget()] object.
    #' @param guardrails Optional [guardrails()] checks on inputs, outputs, and
    #'   tool calls.
    #' @param quiet If TRUE, `chat()` does not print replies.
    #' @param caller Optional function for testing with signature
    #'   `(config, messages, tools, ...)` returning an `llmr_response`.
    #' @param .resume Internal continuation supplied by [resume_run()].
    #' @param stream_caller Optional function for testing with signature
    #'   `(config, messages, callback, ...)` returning an `llmr_response`.
    initialize = function(name, config, persona = NULL, tools = list(),
                          memory = memory_buffer(), budget = LLMRagent::budget(),
                          guardrails = NULL,
                          quiet = FALSE, caller = NULL, stream_caller = NULL,
                          .resume = NULL) {
      if (!is.null(.resume) && !is.null(private$stream_caller))
        stop("Use resume_run() to continue a checkpoint.", call. = FALSE)
      stopifnot(is.character(name), length(name) == 1L, nzchar(name))
      .check_config(config)
      if (inherits(tools, "llmr_tool")) tools <- list(tools)
      stopifnot(is.list(tools))
      if (!inherits(budget, "agent_budget")) {
        stop("`budget` must be created with budget().", call. = FALSE)
      }
      if (!is.null(guardrails) && !inherits(guardrails, "agent_guardrails")) {
        if (inherits(guardrails, "agent_guardrail")) {
          guardrails <- LLMRagent::guardrails(guardrails)
        } else {
          stop("`guardrails` must be built with guardrails().", call. = FALSE)
        }
      }
      private$guardrails <- guardrails
      self$name <- name
      self$config <- config
      # Use the persona text in requests and keep the frame for provenance.
      if (inherits(persona, "persona_frame")) {
        private$.persona_frame <- persona
        self$persona <- persona$text
      } else {
        self$persona <- persona
      }
      # A saved MCP closure can carry the original listing in a pin table.
      # Rebuild its call from that listing and keep any policy refusal intact.
      for (i in seq_along(tools)) {
        tool <- tools[[i]]
        if (is.null(.tool_governance(tool)$mcp)) next
        saved <- environment(tool$fn)
        if (is.null(saved$pins) || isTRUE(saved$refuse)) next
        tools[[i]]$fn <- .mcp_function(
          saved$name, saved$description, saved$schema, saved$pins[[saved$name]]$annotations,
          saved$tr, saved$pin_schemas, saved$max_bytes)
      }
      self$tools <- tools
      self$memory <- memory
      self$budget <- budget
      private$quiet <- isTRUE(quiet)
      private$caller <- caller
      private$stream_caller <- stream_caller %||% private$default_stream_caller
      private$spans <- list()
      private$agent_id <- .llmragent_id("agent")
      # Retrieval memory embeds through the agent so those provider calls are
      # budgeted and recorded like any other; a standalone memory embeds
      # directly.
      if (is.function(self$memory$bind_embedder)) {
        self$memory$bind_embedder(function(texts, embed_config) {
          private$assert_budget()
          if (is.null(private$t_first)) private$t_first <- Sys.time()
          t0 <- Sys.time()
          private$n_calls <- private$n_calls + 1L
          out <- tryCatch(LLMR::get_batched_embeddings(texts, private$timed_config(embed_config)),
                          error = identity, interrupt = identity)
          if (inherits(out, "condition")) {
            private$account(out, t0, texts, embed_config, event = "embed")
            stop(out)
          }
          private$n_unknown_usage <- private$n_unknown_usage + 1L
          private$span_add(
            "embed",
            duration = as.numeric(difftime(Sys.time(), t0, units = "secs")),
            note = sprintf("memory recall: %d text(s)", length(texts)))
          out
        })
      }
      if (!is.null(.resume)) {
        st <- .resume$agent_state
        if (!is.null(st)) self$restore_accounting(st$usage, st$spans, st$agent_id)
        private$t_first <- st$started_at %||% (Sys.time() - (st$seconds %||% 0))
        # The restored agent is the only copy with the charges incurred
        # during continuation. Keep it available if the exchange stops.
        failed <- function(e) {
          if (!inherits(e, "llmragent_pending_approval")) e$agent <- self
          stop(e)
        }
        tryCatch({
          resp <- private$call_tools(NULL, .resume$chat_text, .resume)
          private$finish(resp, .resume$chat_text)
        }, error = failed, interrupt = failed)
      }
      invisible(self)
    },

    #' @description Ask a question using chat memory. The agent adds the
    #' message and reply to memory after a completed turn. A tool can pause
    #' the turn for approval.
    #' @param text User message (character scalar).
    #' @param ... Passed to the underlying LLMR call (e.g. `tries`).
    #' @param stream If `TRUE`, print text as it arrives unless `quiet` is
    #'   set. With tools, the agent warns and uses the regular tool loop.
    #' @return The reply text, invisibly. The full `llmr_response` of the last
    #'   exchange is available as `$last_response`.
    chat = function(text, ..., stream = FALSE) {
      stopifnot(is.character(text), length(text) == 1L, !is.na(text))
      private$assert_budget()
      private$run_guardrails("input", text)
      if (self$memory$needs_compaction()) {
        if (is.null(private$t_first)) private$t_first <- Sys.time()
        t0 <- Sys.time()
        private$n_calls <- private$n_calls + 1L
        cres <- tryCatch(self$memory$compact(private$timed_config(self$config)),
                         error = identity, interrupt = identity)
        if (inherits(cres, "condition")) {
          private$account(cres, t0, event = "compact")
          stop(cres)
        }
        cdur <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        if (inherits(cres, "llmr_response")) {
          private$account(cres, t0, event = "compact")
        } else {
          # The memory policy kept every message and made no request.
          private$n_calls <- private$n_calls - 1L
          private$trace_add("compact", duration = cdur)
        }
        private$assert_budget()
      }
      if (isTRUE(stream) && length(self$tools)) {
        warning("Streaming is unavailable for agents with tools; ",
                "using the regular tool loop instead.", call. = FALSE)
        stream <- FALSE
      }
      msgs <- private$context_for(text)
      resp <- private$call_model(msgs, ..., .chat_text = text, .stream = isTRUE(stream))
      invisible(private$finish(resp, text, stream))
    },

    #' @description Return a reply without reading or changing chat memory.
    #' The agent can use tools and the call counts toward its budget.
    #' @param messages A character scalar, named character vector, or message
    #'   list as accepted by `LLMR::call_llm()`. The persona is prepended as a
    #'   system message when the input does not carry one.
    #' @param ... Passed to the underlying LLMR call.
    #' @return The reply text (character scalar).
    reply = function(messages, ...) {
      if (inherits(messages, "llmragent_checkpoint"))
        stop("Use resume_run() to continue a checkpoint.", call. = FALSE)
      private$assert_budget()
      private$run_guardrails("input", private$payload_text(messages))
      msgs <- private$with_persona(messages)
      resp <- private$call_model(msgs, ...)
      private$finish(resp)
    },

    #' @description Ask for a structured reply without chat memory or
    #' agent tools. The agent parses the reply in R.
    #' @param text A question or a message list accepted by [LLMR::call_llm()].
    #'   The agent adds its persona if the messages lack a system message.
    #' @param schema A JSON Schema (R list).
    #' @param ... Passed to the underlying LLMR call.
    #' @return A list, or `NULL` if parsing fails. The response stays
    #'   available in `$last_response`.
    ask_structured = function(text, schema, ...) {
      stopifnot(is.list(schema))
      private$assert_budget()
      private$run_guardrails("input", private$payload_text(text))
      cfg <- LLMR::enable_structured_output(self$config, schema = schema)
      msgs <- private$with_persona(text)
      resp <- private$call_model(msgs, ..., .config_override = cfg,
                                 .tools_override = list())
      private$run_guardrails("output", as.character(resp))
      LLMR::llm_parse_structured(resp)
    },

    #' @description List model calls and tool events, along with memory
    #' operations and budget stops. The token and duration columns are `NA`
    #' when unavailable. Use `tibble::as_tibble(as_agent_run(a), level = "event")`
    #' for guardrail checks and event IDs.
    trace = function() {
      empty <- tibble::tibble(
        ts = as.POSIXct(character(0)), event = character(0),
        tokens_sent = integer(0), tokens_received = integer(0),
        tool = character(0), duration = numeric(0), note = character(0))
      legacy <- c("call", "compact", "tool", "embed", "budget_stop")
      rows <- Filter(function(s) (s$event_type %||% "") %in% legacy, private$spans)
      if (!length(rows)) return(empty)
      do.call(rbind, lapply(rows, function(s) {
        tibble::tibble(
          ts = s$started_at %||% Sys.time(),
          event = s$event_type,
          tokens_sent = s$tokens_sent %||% NA_integer_,
          tokens_received = s$tokens_received %||% NA_integer_,
          tool = s$tool %||% NA_character_,
          duration = s$duration_s %||% NA_real_,
          note = s$note %||% NA_character_)
      }))
    },

    #' @description Return the event records that [as_agent_run()] uses.
    internal_spans = function() private$spans,

    #' @description Tag the agent's events with the current run and parent IDs.
    #' @param run_id The active run's id, or NULL to unbind.
    #' @param parent A parent span id for nesting (e.g. a supervisor's tool span).
    #' @param context Unused.
    bind_run = function(run_id = NULL, parent = NA_character_, context = NULL) {
      private$.run_id <- run_id
      private$.run_parent <- parent
      invisible(self)
    },

    #' @description Return the ID used by [check_state_leakage()].
    id = function() private$agent_id,

    #' @description Return the agent's [persona_frame()] or `NULL` if the agent has none.
    persona_frame = function() private$.persona_frame,

    #' @description Return the agent's [guardrails()] or `NULL` if the agent has none.
    guardrail_set = function() private$guardrails,

    #' @description Summarize usage since the agent's first call.
    #' @return A one-row tibble with `calls`, `tokens_sent`, `tokens_received`,
    #'   `tokens_total`, `tool_calls`, `seconds`, and `n_unknown_usage`.
    #' @details
    #' The agent sums provider totals separately from input and output counts.
    #' A total can include thinking tokens absent from visible output.
    #' `n_unknown_usage` counts operations with missing input or output
    #' counts. It is `NA` if the saved agent or checkpoint lacks that count.
    #' The agent also counts calls to summarize or search [memory].
    #' [diagnostics()] counts only the model rounds in the call table.
    usage = function() {
      tibble::tibble(
        calls = private$n_calls,
        tokens_sent = private$tok_sent,
        tokens_received = private$tok_rec,
        tokens_total = private$tok_total,
        tool_calls = private$n_tool_calls,
        seconds = if (is.null(private$t_first)) 0 else
          as.numeric(difftime(Sys.time(), private$t_first, units = "secs")),
        n_unknown_usage = private$n_unknown_usage
      )
    },

    #' @description Return the messages the memory policy supplies without
    #' a search query. With retrieval memory this includes only recent messages.
    #' @return A tibble with columns `role` and `content`.
    transcript = function() {
      msgs <- self$memory$get()
      tibble::tibble(
        role = vapply(msgs, `[[`, "", "role"),
        content = vapply(msgs, `[[`, "", "content")
      )
    },

    #' @description Clear chat memory and keep the trace and usage counters.
    reset = function() { self$memory$clear(); invisible(self) },

    #' @description Restore the saved counters. Loading restarts the time
    #' limit. If the saved data lack `n_unknown_usage`, its value is `NA`.
    #' @param usage A list or one-row frame with `calls`, `tokens_sent`,
    #'   `tokens_received` and `tool_calls`. It can also supply `tokens_total`
    #'   and `n_unknown_usage`.
    #' @param spans A list of span records as returned by `$internal_spans()`.
    #' @param agent_id The agent's persisted id (so a reloaded agent keeps its
    #'   identity for leakage checks).
    #' @return The agent, invisibly.
    restore_accounting = function(usage = NULL, spans = NULL, agent_id = NULL) {
      if (!is.null(usage)) {
        private$n_calls      <- as.integer(usage$calls %||% 0L)
        private$tok_sent     <- .add_na0(0L, usage$tokens_sent)
        private$tok_rec      <- .add_na0(0L, usage$tokens_received)
        private$tok_total <- usage$tokens_total
        if (is.null(private$tok_total)) {
          # Restore any billed tokens beyond visible output from saved spans.
          private$tok_total <- private$tok_sent + private$tok_rec
          for (span in spans) {
            u <- span$meta$usage
            total <- .usage_count(u$total)
            if (is.na(total)) next
            visible <- .add_na0(.add_na0(0L, u$sent), u$rec)
            private$tok_total <- private$tok_total + max(0L, total - visible)
          }
        }
        private$n_tool_calls <- as.integer(usage$tool_calls %||% 0L)
      }
      private$n_unknown_usage <- as.integer(usage$n_unknown_usage %||% NA_integer_)
      if (is.list(spans) && length(spans)) private$spans <- spans
      if (!is.null(agent_id) && nzchar(agent_id)) private$agent_id <- agent_id
      invisible(self)
    },

    #' @description Compact printout. When some usage was not reported, a
    #'   line says that the token totals include only recorded usage.
    #' @param ... Ignored.
    #' @return The agent, invisibly.
    print = function(...) {
      u <- self$usage()
      cat(sprintf("<Agent %s | %s/%s | %d tool(s) | %s memory>\n",
                  self$name, self$config$provider, self$config$model,
                  length(self$tools), class(self$memory)[1]))
      cat(sprintf("  calls: %d | tokens: %d sent, %d received | tool calls: %d\n",
                  u$calls, u$tokens_sent, u$tokens_received, u$tool_calls))
      if (is.na(u$n_unknown_usage)) cat("  Unknown-usage count unavailable.\n") else
        if (u$n_unknown_usage > 0L) cat("  Token totals include only recorded usage.\n")
      if (!is.null(self$persona)) {
        p <- self$persona
        if (nchar(p) > 80) p <- paste0(substr(p, 1, 77), "...")
        cat("  persona: ", p, "\n", sep = "")
      }
      invisible(self)
    },

    #' @field last_response The most recent model response or `NULL` before a reply.
    last_response = NULL
  ),

  private = list(
    quiet = FALSE,
    caller = NULL,
    stream_caller = NULL,
    spans = list(),
    agent_id = NA_character_,
    .persona_frame = NULL,
    guardrails = NULL,
    .run_id = NULL,
    .run_parent = NA_character_,
    n_calls = 0L,
    n_tool_calls = 0L,
    tok_sent = 0L,
    tok_rec = 0L,
    tok_total = 0L,
    n_unknown_usage = 0L,
    t_first = NULL,

    default_stream_caller = function(config, messages, callback, ...) {
      LLMR::call_llm_stream(config, messages, callback = callback, ...)
    },

    # Best-effort user-text extraction from any message shape, for input
    # guardrails (a bare string, a named vector, or a list of role/content).
    payload_text = function(messages) {
      if (is.character(messages)) {
        nm <- names(messages)
        if (is.null(nm)) return(paste(messages, collapse = "\n"))
        u <- messages[nm %in% c("user", "")]
        return(paste(if (length(u)) u else messages, collapse = "\n"))
      }
      if (is.list(messages)) {
        txt <- vapply(messages, function(m) {
          if (is.list(m) && identical(m$role, "user") && is.character(m$content))
            m$content[1] else ""
        }, character(1))
        txt <- txt[nzchar(txt)]
        if (length(txt)) return(paste(txt, collapse = "\n"))
      }
      ""
    },

    with_persona = function(messages) {
      if (is.character(messages) && is.null(names(messages))) {
        messages <- c(user = unname(messages)[1])
      }
      has_system <- (is.character(messages) && "system" %in% names(messages)) ||
        (is.list(messages) && any(vapply(messages, function(m)
          identical(m$role, "system"), logical(1))))
      if (!is.null(self$persona) && !has_system) {
        if (is.character(messages)) {
          messages <- c(system = self$persona, messages)
        } else {
          messages <- c(list(list(role = "system", content = self$persona)), messages)
        }
      }
      messages
    },

    context_for = function(text) {
      msgs <- list()
      if (!is.null(self$persona)) {
        msgs <- c(msgs, list(list(role = "system", content = self$persona)))
      }
      msgs <- c(msgs, self$memory$get(query = text))
      c(msgs, list(list(role = "user", content = text)))
    },

    # Check the reply before adding either half of a chat exchange.
    finish = function(resp, text = NULL, stream = FALSE) {
      reply <- as.character(resp)
      private$run_guardrails("output", reply)
      if (!is.null(text) && length(reply) == 1L && !is.na(reply) &&
          !identical(resp$tool_loop$status, "limit") &&
          !isTRUE(resp$finish_reason %in% c("tool", "length", "filter"))) {
        self$memory$add("user", text)
        self$memory$add("assistant", reply)
        if (!private$quiet && !isTRUE(stream)) cli::cli_text("{.strong {self$name}}: {reply}")
      }
      reply
    },

    call_model = function(messages, ..., .config_override = NULL,
                          .tools_override = NULL, .chat_text = NULL, .stream = FALSE) {
      # Summarization and retrieval may have spent the rest of the budget.
      private$assert_budget()
      cfg <- .config_override %||% self$config
      tls <- .tools_override %||% self$tools
      if (is.null(private$t_first)) private$t_first <- Sys.time()
      if (length(tls) && is.null(private$caller)) {
        if ("checkpoint" %in% ...names())
          stop("Use approve_tool_call() and resume_run() to continue a checkpoint.", call. = FALSE)
        return(private$call_tools(messages, .chat_text, checkpoint = NULL, ...))
      }

      cfg <- private$timed_config(cfg)
      started <- Sys.time()
      private$n_calls <- private$n_calls + 1L
      resp <- tryCatch({
        if (.stream) {
          if (!private$quiet) cli::cli_text("{.strong {self$name}}:")
          cb <- if (private$quiet) function(chunk) invisible(NULL) else function(chunk) cat(chunk)
          out <- private$stream_caller(cfg, messages, callback = cb, ...)
          if (!private$quiet) cat("\n")
          out
        } else if (is.null(private$caller)) {
          LLMR::call_llm_robust(cfg, messages, ...)
        } else private$caller(cfg, messages, tls, ...)
      }, error = identity, interrupt = identity)
      private$account(resp, started, messages, cfg, streamed = .stream)
      if (inherits(resp, "condition")) stop(resp)
      self$last_response <- resp
      resp
    },

    call_tools = function(messages, text, checkpoint, ...) {
      state <- checkpoint$state
      decision <- checkpoint$decision
      if (!is.null(checkpoint)) private$check_time()
      tools <- self$tools
      index <- stats::setNames(tools, vapply(tools, `[[`, "", "name"))
      if (isTRUE(checkpoint$restore_history)) {
        # Checkpoints with aggregate charges alone still need tool spans.
        for (h in state$loop$history) {
          if (!is.null(h$arguments_raw) || startsWith(h$result, "ERROR: the reply was cut off"))
            h$status <- "refused"
          private$record_tool(h)
        }
      }

      # Reserve each call before control passes to the model or tool.
      # An interrupt can leave the result unavailable after a side effect.
      hook <- function(call, loop) {
        if (is.null(call)) {
          private$assert_budget()
          private$n_calls <- private$n_calls + 1L
          return(NULL)
        }
        private$check_time()
        if (private$n_tool_calls + 1L > self$budget$max_tool_calls)
          private$budget_fail("max_tool_calls", sprintf("%d tool calls made", private$n_tool_calls))

        args <- call$arguments
        choice <- NULL
        if (!is.null(decision)) {
          # The decision covers only the first pending call, even if the
          # model requests the same tool several times in the same turn.
          d <- decision
          decision <<- NULL
          if (!isTRUE(d$decision %in% c("approve", "reject", "edit")))
            stop("Invalid tool approval decision.", call. = FALSE)
          if (d$decision == "reject") choice <- list(action = "deny",
            message = sprintf("DENIED: the human reviewer rejected the call to '%s'.", call$name))
          if (d$decision == "edit") {
            args <- d$edit
            choice <- list(action = "edit", arguments = args)
          }
        } else if (isTRUE(.tool_governance(index[[call$name]])$requires_approval)) {
          return(list(action = "pause"))
        }
        if (!identical(choice$action, "deny"))
          private$run_tool_guardrails(call$name, args, phase = "pre")
        private$check_time()
        private$n_tool_calls <- private$n_tool_calls + 1L
        choice
      }
      attr(hook, "on_record") <- function(round = NULL, tool = NULL) {
        if (!is.null(tool)) return(private$record_tool(tool))
        cfg <- self$config
        cfg$model_params$tools <- round$tools
        private$account(NULL, round$started_at, round$request, cfg, round = round)
      }

      resp <- LLMR::call_llm_tools(private$timed_config(self$config), messages, tools,
                                   ..., on_tool_call = hook, state = state)
      if (identical(resp$tool_loop$status, "paused")) {
        cp <- .make_checkpoint(self, resp, text, private$quiet, private$t_first)
        .pause_for_approval(cp)
      }
      self$last_response <- resp
      resp
    },

    record_tool = function(h) {
      args <- h$arguments_raw %||% as.character(jsonlite::toJSON(
        h$arguments, auto_unbox = TRUE, null = "null", digits = 17))
      private$span_add("tool", tool = h$name, status = h$status %||% NA_character_,
        note = substr(h$result, 1L, 200L),
        meta = list(arguments = args, result = h$result, round = h$round))
      if (!isTRUE(h$status %in% c("refused", "denied", "interrupted")))
        private$run_tool_guardrails(h$name, args, h$result, phase = "post")
    },

    account = function(resp, started, messages = NULL, cfg = self$config,
                       event = "call", streamed = FALSE, round = NULL) {
      ended <- round$ended_at %||% Sys.time()
      u <- round$usage %||% LLMR::tokens(resp)
      sent <- .usage_count(u$sent)
      rec <- .usage_count(u$rec)
      total <- .usage_count(u$total)
      if (is.na(total)) total <- .add_na0(.add_na0(0L, sent), rec)
      private$tok_total <- private$tok_total + total
      private$n_unknown_usage <- private$n_unknown_usage + as.integer(is.na(sent) || is.na(rec))
      private$tok_sent <- .add_na0(private$tok_sent, sent)
      private$tok_rec <- .add_na0(private$tok_rec, rec)

      record_error <- round$record_error
      row <- if (!is.null(round)) round$record else tryCatch({
        rr <- LLMR::llm_response_record(
          resp, config = cfg, started_at = started, ended_at = ended)
        if (!.usable_record(rr)) stop("The response record is not a usable call row.")
        rr
      }, error = function(e) { record_error <<- conditionMessage(e); NULL })
      error_class <- round$error_class %||% if (inherits(resp, "condition")) class(resp)[1L]
      failed <- !is.null(error_class) || isFALSE(row$success)
      adjustments <- round$adjustments %||% resp$adjustments
      private$span_add(
        event, tokens_sent = sent, tokens_received = rec,
        duration = as.numeric(difftime(ended, started, units = "secs")),
        started_at = started, ended_at = ended,
        status = if (failed) "error" else if (is.null(row)) "unrecorded" else "ok",
        note = error_class %||% record_error %||% NA_character_,
        response_id = row$response_id %||% NA_character_,
        meta = list(record = row, record_error = record_error, error_class = error_class,
                    streamed = isTRUE(streamed), request = messages,
                    round = round$round,
                    params = cfg$model_params %||% list(), provider = cfg$provider,
                    model = cfg$model, model_version = row$model_version %||% resp$model_version,
                    finish_reason = row$finish_reason %||% resp$finish_reason,
                    text = row$response_text %||% resp$text, usage = u,
                    adjustments = adjustments))
      if (is.null(round) && !is.null(record_error)) warning(
        "The call record could not be constructed. ", record_error, call. = FALSE)
      invisible(NULL)
    },

    # The run uses these IDs to link events across agents.
    span_add = function(event_type, tokens_sent = NA_integer_,
                        tokens_received = NA_integer_, tool = NA_character_,
                        duration = NA_real_, note = NA_character_,
                        status = NA_character_, started_at = NULL, ended_at = NULL,
                        response_id = NA_character_,
                        meta = NULL) {
      now <- Sys.time()
      private$spans[[length(private$spans) + 1L]] <- list(
        span_id = .llmragent_id("span"),
        parent_id = private$.run_parent %||% NA_character_,
        run_id = private$.run_id %||% NA_character_,
        agent_id = private$agent_id,
        event_type = event_type,
        status = status,
        started_at = started_at %||% now,
        ended_at = ended_at %||% now,
        duration_s = duration,
        tokens_sent = tokens_sent,
        tokens_received = tokens_received,
        tool = tool,
        response_id = response_id,
        note = note,
        meta = meta)
      invisible(NULL)
    },

    # Guardrail checks appear in the event table.
    guard_record = function(name, status, reason) {
      private$span_add("guardrail", tool = name, status = status, note = reason)
    },

    # Run input/output guardrails for this agent over `payload`. Raises
    # llmragent_guardrail_block on a blocking failure; records every verdict.
    run_guardrails = function(stage, payload) {
      gs <- private$guardrails
      if (is.null(gs) || !length(gs)) return(invisible(NULL))
      .run_guardrails(gs, stage = stage, payload = as.character(payload)[1],
                      context = list(agent = self$name),
                      record = function(n, s, r) private$guard_record(n, s, r))
    },

    # Run tool-stage guardrails immediately before execution or over the
    # resulting value afterward.
    run_tool_guardrails = function(name, arguments, result = NULL,
                                   phase = c("pre", "post")) {
      phase <- match.arg(phase)
      gs <- private$guardrails
      if (is.null(gs) || !length(gs)) return(invisible(NULL))
      payload <- list(name = name, arguments = arguments, result = result)
      .run_guardrails(gs, stage = "tool", payload = payload,
                      context = list(agent = self$name, phase = phase),
                      record = function(n, s, r) private$guard_record(n, s, r))
    },

    # These events carry usage counts without a model response.
    trace_add = function(event, tokens_sent = NA_integer_,
                         tokens_received = NA_integer_, tool = NA_character_,
                         duration = NA_real_, note = NA_character_) {
      private$span_add(event, tokens_sent = tokens_sent,
                       tokens_received = tokens_received, tool = tool,
                       duration = duration, note = note)
    },

    budget_fail = function(what, detail) {
      private$trace_add("budget_stop", note = what)
      rlang::abort(
        message = sprintf("Agent '%s' budget exceeded: %s (%s).",
                          self$name, what, detail),
        class = c("llmragent_budget_error", "error", "condition"))
    },

    assert_budget = function() {
      b <- self$budget
      fail <- function(what, detail) {
        private$budget_fail(what, detail)
      }
      if (private$n_calls + 1L > b$max_calls) {
        fail("max_calls", sprintf("%d calls made", private$n_calls))
      }
      if (is.finite(b$max_tokens) &&
          (is.na(private$n_unknown_usage) || private$n_unknown_usage > 0L)) {
        warning(sprintf("Token usage is incomplete for agent '%s'; max_tokens is checked against recorded tokens only.",
                        self$name), call. = FALSE)
      }
      if (private$tok_total >= b$max_tokens)
        fail("max_tokens", sprintf("%s tokens used", private$tok_total))
      if (private$n_tool_calls >= b$max_tool_calls) {
        fail("max_tool_calls", sprintf("%d tool calls made",
                                       private$n_tool_calls))
      }
      private$check_time()
    },

    timed_config = function(cfg) {
      if (is.finite(self$budget$max_seconds)) attr(cfg, "before_send") <- private$check_time
      cfg
    },

    check_time = function() {
      el <- if (is.null(private$t_first)) 0 else
        as.numeric(difftime(Sys.time(), private$t_first, units = "secs"))
      if (el >= self$budget$max_seconds)
        private$budget_fail("max_seconds", sprintf("%.1f s elapsed", el))
      invisible(NULL)
    }
  )
)

#' Create an agent
#'
#' An agent answers questions with a model you choose. Give it a role
#' with `persona` and use `$chat()` to carry on a conversation. `$reply()`
#' leaves chat memory unchanged. `$ask_structured()` requests a JSON reply
#' and returns a list or `NULL` if parsing fails.
#'
#' Each model round counts toward the [budget()], including rounds in a
#' tool loop. A failed call raises an error and records the error class
#' in an event's `note`. Failed calls stay out of chat memory.
#' If a reply arrives but its call record cannot be built, the agent
#' warns and records an event with status `"unrecorded"`.
#'
#' @param name Display name (used in transcripts).
#' @param config An `LLMR::llm_config()` for a generative model.
#' @param persona A string describing the agent's role, a [persona_frame()]
#'   or `NULL` for no role. The agent uses the string or the frame's `text`
#'   field as its system message. A system message you supply to `$reply()`
#'   or `$ask_structured()` takes precedence.
#' @param tools A tool or list of tools from [agent_tool()] or
#'   [LLMR::llm_tool()]. A tool with `requires_approval = TRUE` pauses
#'   the run before execution. See [approve_tool_call()] and [resume_run()].
#'   A human denial has status `"denied"` and counts toward the tool budget.
#'   The agent refuses tool calls in a reply cut short by the output limit.
#'   It also refuses calls when it cannot read the arguments as a JSON
#'   object or R would lose numeric precision. These calls have status
#'   `"refused"` and do not count toward the tool budget.
#' @param memory A [memory] policy. The default supplies the last 40 messages.
#' @param budget Limits from [budget()]. Defaults to unlimited.
#' @param guardrails Checks from [guardrails()]. A block raises
#'   `llmragent_guardrail_block` and leaves a record in the event table.
#' @param quiet If TRUE, `chat()` does not echo replies to the console.
#' @return An [Agent] (R6) object.
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b", temperature = 0.7)
#' ada <- agent("Ada", cfg,
#'              persona = "You are Ada, a meticulous statistician. Be brief.")
#' ada
#' ada$usage()
#'
#' \dontrun{
#' ada$chat("What is overfitting? Answer in one sentence.")
#' ada$chat("And how would you detect it?")
#' ada$chat("Walk me through cross-validation.", stream = TRUE)
#' ada$usage()
#' }
#' @seealso [budget()], [memory], [agent_as_tool()], [agent_pipeline()],
#'   [conversation()], [agent_experiment()], [save_agent()]
#' @export
agent <- function(name, config, persona = NULL, tools = list(),
                  memory = memory_buffer(), budget = LLMRagent::budget(),
                  guardrails = NULL, quiet = FALSE) {
  Agent$new(name = name, config = config, persona = persona, tools = tools,
            memory = memory, budget = budget, guardrails = guardrails,
            quiet = quiet)
}

# Normalize absent counts before storing spans or comparing recorded totals.
.usage_count <- function(x) {
  if (length(x) != 1L || is.na(x)) NA_integer_ else as.integer(x)
}
