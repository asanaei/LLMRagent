test_config <- function(...) LLMR::llm_config("groq", "offline", ...)

test_agent <- function(name = "Ada", ...) {
  agent(name, test_config(), quiet = TRUE, ...)
}

model_reply <- function(text, sent = 10L, finish = "stop") {
  structure(list(
    text = text, provider = "groq", model = "offline", model_version = "offline",
    finish_reason = finish, duration_s = 0.01, raw = list(),
    usage = list(sent = sent, rec = 5L, total = sent + 5L,
                 reasoning = NA_integer_, cached = NA_integer_)
  ), class = "llmr_response")
}

# A chat response can ask for a tool instead of returning text.
tool_request <- function(name, arguments = "{}", finish = "tool") {
  call <- list(id = "call-1", type = "function",
               "function" = list(name = name, arguments = arguments))
  reply <- model_reply("", finish = finish)
  message <- list(role = "assistant", content = "", tool_calls = list(call))
  reply$raw <- list(choices = list(list(message = message)))
  reply
}

# Record what reaches LLMR and consume one scripted reply per request.
local_replies <- function(...) {
  replies <- list(...)
  sent <- new.env(parent = emptyenv())
  send <- function(config, messages, ...) {
    i <- length(sent$messages) + 1L
    sent$configs[[i]] <- config
    sent$messages[[i]] <- messages
    if (i > length(replies)) stop("Unexpected model call")
    reply <- replies[[i]]
    if (inherits(reply, "condition")) stop(reply)
    if (is.character(reply)) reply <- model_reply(reply)
    reply$response_id <- paste0("reply-", i)
    reply
  }
  local_mocked_bindings(call_llm_robust = send, .package = "LLMR",
                        .env = parent.frame())
  invisible(sent)
}

approaches <- '{"approaches":[
  {"title":"Time","instructions":"Estimate travel time"},
  {"title":"Cost","instructions":"Compare fares"}
]}'

# A worker can return text that the study must discard because the call failed.
worker_results <- function(experiments, ...) {
  experiments$success <- c(FALSE, TRUE)
  experiments$response_text <- c("Discarded draft", "Useful draft")
  experiments$response <- list(NULL, model_reply("Useful draft"))
  experiments
}
