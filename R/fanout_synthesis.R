#' Combine independent drafts into one answer
#'
#' The coordinator proposes approaches to a problem. Each worker receives
#' the problem and one approach. The coordinator combines successful drafts
#' and can check the answer. The function stops if the coordinator returns
#' no approaches or every worker fails.
#'
#' The coordinator makes two calls without verification. A check adds one
#' call and a revision adds another. Each approach the coordinator returns
#' adds one worker call. These counts exclude retries.
#'
#' @param problem A single string that each worker can use on its own.
#' @param strong_config An [LLMR::llm_config()] for the coordinator.
#'   Choose a model that supports structured output.
#' @param cheap_config An [LLMR::llm_config()] for the workers.
#' @param n_approaches A whole number of at least two. The default is four.
#' @param verify If `TRUE`, ask the coordinator to check its answer.
#'   It revises once if it reports `sound = FALSE` and lists any flaws.
#' @param quiet Set to `TRUE` to hide progress messages.
#' @param ... Arguments to [LLMR::call_llm_par()] for the workers, such as `tries`.
#' @return An `agent_fanout_result` list with these fields.
#'   \describe{
#'     \item{`answer`}{The final answer (character).}
#'     \item{`plan`}{A tibble with `title` and `instructions` for each approach.}
#'     \item{`workers`}{Worker results with `approach`, `response_text`,
#'       `success` and token counts from [LLMR::call_llm_par()].}
#'     \item{`verification`}{The verifier's critique, or `NULL` if verification
#'       was off. An unreadable verdict has `status = "unparsed"` and
#'       `sound = NA`. The function warns and keeps the draft.}
#'     \item{`revised`}{TRUE when the revision pass ran.}
#'     \item{`provenance`}{Run details and the coordinator's call records.}
#'   }
#' @examples
#' \dontrun{
#' strong <- LLMR::llm_config("groq", "openai/gpt-oss-120b")
#' cheap <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' out <- agent_fanout_synthesis(
#'   "How can a university test ways to get more course evaluations?",
#'   strong_config = strong, cheap_config = cheap, n_approaches = 3
#' )
#' cat(out$answer)
#' out$workers[, c("approach", "success")]
#' }
#' @export
agent_fanout_synthesis <- function(problem, strong_config, cheap_config,
                                   n_approaches = 4L, verify = TRUE,
                                   quiet = FALSE, ...) {
  stopifnot(is.character(problem), length(problem) == 1L, nzchar(problem))
  .check_config(strong_config, "strong_config")
  .check_config(cheap_config, "cheap_config")
  n_approaches <- as.integer(n_approaches)
  if (length(n_approaches) != 1L || is.na(n_approaches) || n_approaches < 2L)
    stop("`n_approaches` must be at least 2.", call. = FALSE)

  # ---- 1. plan ----------------------------------------------------------------
  if (!quiet) cli::cli_text("{.strong [1/4]} planning with {strong_config$model} ...")
  plan_schema <- list(
    type = "object",
    properties = list(
      approaches = list(
        type = "array",
        items = list(
          type = "object",
          properties = list(
            title = list(type = "string"),
            instructions = list(type = "string")
          ),
          required = list("title", "instructions")
        )
      )
    ),
    required = list("approaches")
  )
  # Worker records come from the parallel result. Coordinator records are
  # collected here with their request messages.
  strong_calls <- list()
  record_strong <- function(resp, request, stage) {
    rr <- tryCatch(LLMR::llm_response_record(resp, config = strong_config), error = identity)
    record_error <- NULL
    if (!.usable_record(rr)) {
      record_error <- if (inherits(rr, "error")) conditionMessage(rr) else
        "The response record is not a usable call row."
      rr <- NULL
      warning("The reply was received, but its call record could not be constructed. ",
              record_error, call. = FALSE)
    } else rr$stage <- stage
    strong_calls[[length(strong_calls) + 1L]] <<- list(
      record = rr, record_error = record_error, stage = stage, request = request,
      provider = strong_config$provider %||% NA_character_,
      model = strong_config$model %||% NA_character_,
      model_version = if (inherits(resp, "llmr_response")) resp$model_version else NA_character_,
      finish_reason = if (inherits(resp, "llmr_response")) resp$finish_reason else NA_character_,
      text = if (inherits(resp, "llmr_response")) resp$text else NA_character_,
      usage = if (inherits(resp, "llmr_response")) resp$usage else NULL)
    resp
  }

  plan_msg <- c(system = paste(
        "You decompose hard problems for a team of independent solvers.",
        sprintf("Produce exactly %d approaches that are genuinely DIFFERENT:", n_approaches),
        "different framings, methods, or bodies of evidence, not paraphrases.",
        "Each instructions field must be self-contained: the solver sees only",
        "the problem text and that field."),
      user = problem)
  plan_resp <- record_strong(LLMR::call_llm_robust(
    LLMR::enable_structured_output(strong_config, schema = plan_schema),
    plan_msg), plan_msg, "plan")
  plan_parsed <- LLMR::llm_parse_structured(plan_resp)
  approaches <- plan_parsed$approaches %||% list()
  if (!length(approaches)) {
    stop("The planning model returned no usable approaches. Check `strong_config`.", call. = FALSE)
  }
  plan_tbl <- tibble::tibble(
    title = vapply(approaches, function(a) as.character(a$title %||% ""), character(1)),
    instructions = vapply(approaches, function(a) as.character(a$instructions %||% ""), character(1))
  )

  # ---- 2. work (parallel, cheap) ------------------------------------------------
  if (!quiet) cli::cli_text("{.strong [2/4]} {nrow(plan_tbl)} workers on {cheap_config$model} ...")
  experiments <- tibble::tibble(
    approach = plan_tbl$title,
    config = rep(list(cheap_config), nrow(plan_tbl)),
    messages = lapply(seq_len(nrow(plan_tbl)), function(i) {
      c(system = paste(
          "You are one of several independent solvers attacking the same problem",
          "from different angles. Pursue ONLY your assigned approach, thoroughly.",
          "End with your best concrete answer under the heading FINDINGS."),
        user = paste0("PROBLEM:\n", problem,
                      "\n\nYOUR ASSIGNED APPROACH: ", plan_tbl$title[i],
                      "\n", plan_tbl$instructions[i]))
    })
  )
  workers <- LLMR::call_llm_par(experiments, ...)

  ok <- workers$success %in% TRUE
  if (!any(ok)) stop("All worker calls failed. Check `cheap_config`.", call. = FALSE)
  drafts <- paste(sprintf("### Worker %d: %s\n\n%s",
                          seq_len(sum(ok)),
                          workers$approach[ok],
                          workers$response_text[ok]),
                  collapse = "\n\n---\n\n")

  # ---- 3. synthesize (strong) ----------------------------------------------------
  if (!quiet) cli::cli_text("{.strong [3/4]} synthesizing ...")
  synth_msg <- c(system = paste(
        "You are the lead analyst. Several independent workers attacked the",
        "problem from different angles. Weigh their drafts against each other,",
        "discard what does not survive scrutiny, resolve contradictions",
        "explicitly, and write the best final answer. Do not mention the",
        "workers; just answer the problem, completely and concretely."),
      user = paste0("PROBLEM:\n", problem, "\n\nWORKER DRAFTS:\n\n", drafts))
  synth <- record_strong(LLMR::call_llm_robust(strong_config, synth_msg),
                         synth_msg, "synthesize")
  answer <- as.character(synth)

  # ---- 4. verify + one revision (strong) ----------------------------------------
  verification <- NULL
  revised <- FALSE
  if (isTRUE(verify)) {
    if (!quiet) cli::cli_text("{.strong [4/4]} verifying ...")
    verdict_schema <- list(
      type = "object",
      properties = list(
        sound = list(type = "boolean"),
        flaws = list(type = "array", items = list(type = "string"))
      ),
      required = list("sound", "flaws")
    )
    vmsg <- c(system = paste(
          "You are a hostile reviewer. Find substantive flaws in the answer:",
          "errors of fact or arithmetic, unsupported leaps, ignored constraints",
          "from the problem statement. Style is not a flaw. If the answer is",
          "sound, say so."),
        user = paste0("PROBLEM:\n", problem, "\n\nANSWER UNDER REVIEW:\n", answer))
    vresp <- record_strong(LLMR::call_llm_robust(
      LLMR::enable_structured_output(strong_config, schema = verdict_schema),
      vmsg), vmsg, "verify")
    verification <- LLMR::llm_parse_structured(vresp)
    sound <- verification[["sound"]]
    flaws <- verification[["flaws"]]
    if (!(isTRUE(sound) || isFALSE(sound)) || !is.list(flaws) ||
        !is.null(names(flaws)) || !all(vapply(flaws, is.character, logical(1)))) {
      verification <- list(status = "unparsed", sound = NA, flaws = NULL)
      warning("The verifier's reply could not be read as a verdict. Soundness is unknown.",
              call. = FALSE)
    } else if (!sound && length(flaws)) {
      rmsg <- c(system = "Revise the answer to repair the listed flaws. Keep everything that was right.",
          user = paste0("PROBLEM:\n", problem,
                        "\n\nCURRENT ANSWER:\n", answer,
                        "\n\nFLAWS TO REPAIR:\n- ",
                        paste(vapply(flaws, as.character, character(1)),
                              collapse = "\n- ")))
      rresp <- record_strong(LLMR::call_llm_robust(strong_config, rmsg),
                             rmsg, "revise")
      answer <- as.character(rresp)
      revised <- TRUE
    }
  }

  structure(
    list(answer = answer, plan = plan_tbl, workers = workers,
         verification = verification, revised = revised,
         provenance = list(
           run_id = .llmragent_id("run"),
           kind = "agent_fanout_synthesis",
           design = list(n_approaches = n_approaches, verify = verify,
                         strong_model = strong_config$model,
                         cheap_model = cheap_config$model),
           strong_calls = strong_calls,
           created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
           llmr_log = LLMR::llm_log_active()$path)),
    class = "agent_fanout_result"
  )
}

#' @exportS3Method as_agent_run agent_fanout_result
as_agent_run.agent_fanout_result <- function(x, ...) {
  prov <- x$provenance
  spans <- lapply(prov$strong_calls, function(sc) {
    rr <- sc$record
    note <- sc$stage
    if (identical(sc$stage, "verify") && identical(x$verification$status, "unparsed"))
      note <- "verify: unparsed"
    list(span_id = .llmragent_id("span"), parent_id = NA_character_,
         run_id = prov$run_id, agent_id = "strong",
         event_type = "call", status = if (!.usable_record(rr)) "unrecorded" else
           if (isTRUE(rr$success[[1]])) "ok" else "error",
         started_at = as.POSIXct(NA), ended_at = as.POSIXct(NA),
         duration_s = rr[["duration_s"]][[1]] %||% NA_real_,
         tokens_sent = rr[["sent_tokens"]][[1]] %||% .usage_count(sc$usage$sent),
         tokens_received = rr[["rec_tokens"]][[1]] %||% .usage_count(sc$usage$rec),
         tool = NA_character_,
         response_id = rr[["response_id"]][[1]] %||% NA_character_,
         note = sc$record_error %||% note %||% NA_character_,
         meta = list(record = if (.usable_record(rr)) rr[, setdiff(names(rr), "stage"), drop = FALSE] else NULL,
                     record_error = sc$record_error,
                     stage = sc$stage, request = sc$request,
                     provider = sc$provider, model = sc$model,
                     model_version = sc$model_version, finish_reason = sc$finish_reason,
                     text = sc$text, usage = sc$usage))
  })
  # Include failed workers in the call table even when they have no reply.
  w <- x$workers
  if (is.data.frame(w)) {
    for (i in seq_len(nrow(w))) {
      resp <- if ("response" %in% names(w)) w$response[[i]] else NULL
      rr <- tryCatch({
        if (inherits(resp, "llmr_response")) {
          LLMR::llm_response_record(resp)
        } else if (!"response" %in% names(w) &&
                   "success" %in% names(w) &&
                   any(c("response_text", "sent_tokens", "rec_tokens", "total_tokens", "finish_reason") %in% names(w))) {
          cols <- intersect(c("response_text", "provider", "model", "model_version",
            "finish_reason", "sent_tokens", "rec_tokens", "total_tokens", "success",
            "error_message", "duration_s", "response_id", "reasoning_tokens",
            "cached_tokens", "rowpack_row"), names(w))
          row <- w[i, cols, drop = FALSE]
          if (!"finish_reason" %in% names(row)) row$finish_reason <- NA_character_
          row
        } else if (isTRUE(w$success[i])) {
          stop("The worker has no stored response or usable diagnostic columns.")
        } else {
          msg <- if ("error_message" %in% names(w) && !is.na(w$error_message[i]))
            w$error_message[i] else "the worker call failed"
          cfg <- if ("config" %in% names(w)) w$config[[i]] else NULL
          LLMR::llm_response_record(simpleError(msg), config = cfg)
        }
      }, error = identity)
      record_error <- NULL
      if (!.usable_record(rr)) {
        record_error <- if (inherits(rr, "error")) conditionMessage(rr) else
          "The response record is not a usable call row."
        rr <- NULL
        warning("The worker call record could not be constructed. ", record_error, call. = FALSE)
      }
      spans[[length(spans) + 1L]] <- list(
        span_id = .llmragent_id("span"), parent_id = NA_character_,
        run_id = prov$run_id, agent_id = "worker",
        event_type = "call", status = if (isTRUE(w$success[i])) {
          if (is.null(record_error)) "ok" else "unrecorded"
        } else "error",
        started_at = as.POSIXct(NA), ended_at = as.POSIXct(NA),
        duration_s = if ("duration" %in% names(w)) w$duration[i] else resp$duration_s %||% NA_real_,
        tokens_sent = if ("sent_tokens" %in% names(w)) w$sent_tokens[i] else .usage_count(resp$usage$sent),
        tokens_received = if ("rec_tokens" %in% names(w)) w$rec_tokens[i] else .usage_count(resp$usage$rec),
        tool = NA_character_,
        response_id = if (!is.null(rr)) rr[["response_id"]][[1]] %||% NA_character_ else NA_character_,
        note = record_error %||% paste0("worker:", w$approach[i]),
        meta = list(record = rr, record_error = record_error,
                    text = if (inherits(resp, "llmr_response")) resp$text else
                      if ("response_text" %in% names(w)) w$response_text[i] else NULL,
                    usage = if (inherits(resp, "llmr_response")) resp$usage else NULL))
    }
  }
  prov$spans <- spans
  prov$participants <- tibble::tibble(
    agent_id = c("strong", "worker"),
    name = c(prov$design$strong_model %||% "strong", prov$design$cheap_model %||% "worker"),
    provider = NA_character_, model = c(prov$design$strong_model, prov$design$cheap_model))
  prov$agents <- list()
  .run_from_provenance(prov, artifacts = list(plan = x$plan, workers = x$workers))
}

#' @export
print.agent_fanout_result <- function(x, ...) {
  cat(sprintf("<agent_fanout_result | %d approaches | %d/%d workers ok | revised: %s>\n\n",
              nrow(x$plan), sum(x$workers$success %in% TRUE), nrow(x$workers),
              x$revised))
  if (identical(x$verification$status, "unparsed")) cat("Verification: unparsed\n")
  cat(x$answer, "\n")
  invisible(x)
}
