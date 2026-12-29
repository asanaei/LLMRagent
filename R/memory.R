# Pluggable agent memory. Three implementations share one contract:
#   $add(role, content)         append a message
#   $get(query = NULL)          messages to place in the next context window
#   $needs_compaction()         should compact() run before the next call?
#   $compact(config)            shrink memory using a model (no-op by default);
#                               returns the llmr_response when a model call was
#                               made, so the agent can account for the spend
#   $state() / restore via memory_restore()   lossless persistence
#   $clear()
# Unlike a fixed message list, memory is consulted on every call, so what an
# agent "remembers" is an explicit, swappable policy.

MemoryBase <- R6::R6Class(
  "MemoryBase",
  public = list(
    # @description Append one message.
    # @param role "user", "assistant", or "system".
    # @param content Character scalar.
    add = function(role, content) {
      msg <- list(role = as.character(role)[1], content = as.character(content)[1])
      private$msgs[[length(private$msgs) + 1L]] <- msg
      invisible(self)
    },
    # @description Messages to include in the next context window.
    # @param query Optional current user text (used by retrieval memory).
    get = function(query = NULL) private$msgs,
    # @description Does memory want compacting before the next call?
    needs_compaction = function() FALSE,
    # @description Compact memory with a model; no-op in the base class.
    # @param config An LLMR config used for summarization.
    compact = function(config) invisible(self),
    # @description Remove all messages.
    clear = function() {
      private$msgs <- list()
      invisible(self)
    },
    # @description Number of stored messages.
    size = function() length(private$msgs),
    # @description Serializable state (for save_agent()).
    state = function() {
      list(class = class(self)[1], msgs = private$msgs, params = private$params())
    }
  ),
  private = list(
    msgs = list(),
    params = function() list()
  )
)

MemoryBuffer <- R6::R6Class(
  "MemoryBuffer", inherit = MemoryBase,
  public = list(
    # @param keep Number of most recent messages retained.
    initialize = function(keep = 40L) {
      private$keep <- max(2L, as.integer(keep))
    },
    get = function(query = NULL) {
      n <- length(private$msgs)
      if (n <= private$keep) return(private$msgs)
      private$msgs[(n - private$keep + 1L):n]
    }
  ),
  private = list(
    keep = 40L,
    params = function() list(keep = private$keep)
  )
)

MemorySummary <- R6::R6Class(
  "MemorySummary", inherit = MemoryBase,
  public = list(
    # @param threshold_chars Compact when stored text exceeds this many characters.
    # @param keep_last How many recent messages survive compaction verbatim.
    # @param config Optional dedicated summarizer config; NULL uses the
    #   agent's own model.
    initialize = function(threshold_chars = 12000L, keep_last = 10L,
                          config = NULL) {
      private$threshold <- as.integer(threshold_chars)
      private$keep_last <- max(2L, as.integer(keep_last))
      if (!is.null(config)) .check_config(config)
      private$cfg <- config
    },
    needs_compaction = function() {
      sum(nchar(vapply(private$msgs, `[[`, "", "content"))) > private$threshold
    },
    # @description Summarize everything but the most recent messages into one
    #   system note. Called automatically by the agent before a request when
    #   needs_compaction() is TRUE.
    compact = function(config) {
      n <- length(private$msgs)
      if (n <= private$keep_last) return(invisible(self))
      old  <- private$msgs[seq_len(n - private$keep_last)]
      tail <- private$msgs[(n - private$keep_last + 1L):n]
      dialogue <- paste(
        vapply(old, function(m) paste0(m$role, ": ", m$content), character(1)),
        collapse = "\n")
      cfg <- private$cfg %||% config
      attr(cfg, "before_send") <- attr(config, "before_send")
      resp <- LLMR::call_llm_robust(
        cfg,
        c(system = paste(
            "Summarize the following conversation faithfully and compactly.",
            "Keep named entities, decisions, numbers, and open questions.",
            "Write at most 200 words."),
          user = dialogue),
        tries = 3, wait_seconds = 2)
      note <- list(role = "system",
                   content = paste0("Summary of the earlier conversation: ",
                                    as.character(resp)))
      private$msgs <- c(list(note), tail)
      invisible(resp)
    }
  ),
  private = list(
    threshold = 12000L,
    keep_last = 10L,
    cfg = NULL,
    params = function() list(threshold_chars = private$threshold,
                             keep_last = private$keep_last,
                             config = private$cfg)
  )
)

MemoryRecall <- R6::R6Class(
  "MemoryRecall", inherit = MemoryBase,
  public = list(
    # @param embed_config An LLMR embedding config.
    # @param keep_recent Most recent messages always included.
    # @param k How many older messages to retrieve by similarity.
    initialize = function(embed_config, keep_recent = 6L, k = 4L) {
      .check_embed_config(embed_config, "embed_config")
      private$embed_config <- embed_config
      private$keep_recent <- max(0L, as.integer(keep_recent))
      private$k <- max(0L, as.integer(k))
    },
    # The embedding config is needed for inspection but stays out of saved state.
    .embed_config = function() private$embed_config,
    # An owning agent installs its accounted embedding path here so retrieval
    # embedding operations pass its budget and land in its trace; standalone
    # memory objects embed directly.
    bind_embedder = function(fn) {
      stopifnot(is.function(fn))
      private$embed_fn <- fn
      invisible(self)
    },
    get = function(query = NULL) {
      n <- length(private$msgs)
      if (n <= private$keep_recent || is.null(query) || private$k == 0L) {
        return(self$.recent())
      }
      older_idx <- seq_len(n - private$keep_recent)
      private$ensure_embeddings()
      qv <- private$do_embed(as.character(query)[1])
      if (is.null(qv) || is.null(private$emb)) return(self$.recent())
      qv <- as.numeric(qv[1, ])
      sims <- vapply(older_idx, function(i) {
        if (i > length(private$emb)) return(-Inf)
        v <- private$emb[[i]]
        if (is.null(v)) return(-Inf)
        sum(v * qv) / (sqrt(sum(v^2)) * sqrt(sum(qv^2)))
      }, numeric(1))
      top <- older_idx[order(sims, decreasing = TRUE)][seq_len(min(private$k, length(older_idx)))]
      top <- sort(top)
      c(lapply(private$msgs[top], function(m) {
          list(role = "system",
               content = paste0("Recalled earlier exchange (", m$role, "): ", m$content))
        }),
        self$.recent())
    },
    .recent = function() {
      n <- length(private$msgs)
      if (!n || private$keep_recent <= 0L) return(list())
      private$msgs[max(1L, n - private$keep_recent + 1L):n]
    },
    # The embedding cache uses message positions. Clear it when clearing messages.
    clear = function() {
      private$emb <- NULL
      super$clear()
    }
  ),
  private = list(
    embed_config = NULL,
    keep_recent = 6L,
    k = 4L,
    emb = NULL,
    embed_fn = NULL,
    do_embed = function(texts) {
      if (is.null(private$embed_fn)) {
        LLMR::get_batched_embeddings(texts, private$embed_config)
      } else {
        private$embed_fn(texts, private$embed_config)
      }
    },
    ensure_embeddings = function() {
      n <- length(private$msgs)
      if (is.null(private$emb)) private$emb <- vector("list", 0L)
      done <- length(private$emb)
      if (done >= n) return(invisible(NULL))
      new_idx <- (done + 1L):n
      texts <- vapply(private$msgs[new_idx], `[[`, "", "content")
      mat <- private$do_embed(texts)
      for (j in seq_along(new_idx)) {
        # single-bracket list assignment: storing NULL must keep a placeholder
        # at that index, not delete it and shift everything after it
        private$emb[new_idx[j]] <- list(
          if (!is.null(mat)) as.numeric(mat[j, ]) else NULL)
      }
      invisible(NULL)
    },
    params = function() list(keep_recent = private$keep_recent, k = private$k)
  )
)

#' Agent memory policies
#'
#' An agent uses its memory to choose messages for the next `$chat()` call.
#' `$reply()` and `$ask_structured()` skip memory.
#'
#' `memory_buffer()` supplies the most recent messages. `memory_summary()`
#' asks a model to summarize older messages before the next chat when
#' all stored text together exceeds `threshold_chars`.
#' The summary replaces the older messages and can omit details.
#'
#' `memory_recall()` adds up to `k` older messages to the recent ones.
#' An embedding model turns text into numeric vectors called embeddings.
#' The agent ranks older messages by how closely their vectors match the
#' question's vector. Each call to [LLMR::get_batched_embeddings()] counts
#' toward the agent's [budget()] and appears as an `embed` event.
#' A local embedding model keeps that calculation on your computer.
#' The chat model still receives the selected messages.
#'
#' @param keep Number of recent messages to supply. The minimum is two and
#'   the default is 40.
#' @param threshold_chars Summarize when stored text exceeds this many characters.
#' @param keep_last Number of recent messages to leave out of the summary.
#'   The minimum is two. The agent skips summarizing when no older messages remain.
#' @param config Optional [LLMR::llm_config()] for the summary. By default
#'   the agent uses its own model.
#' @param embed_config An embedding configuration from [LLMR::llm_config()].
#'   Set `embedding = TRUE` if the model name lacks the word "embedding".
#'   LLMR asks before downloading a local model at an interactive console.
#'   For scripts, install the model first with [LLMR::llm_local_install()].
#' @param keep_recent Number of recent messages to include in every chat.
#' @param k Maximum number of older messages to retrieve.
#' @return A memory object to pass as `agent(memory = ...)`.
#' @examples
#' m <- memory_buffer(keep = 10)
#' m$add("user", "hello")$add("assistant", "hi")
#' length(m$get())
#'
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' scribe <- agent("Scribe", cfg, memory = memory_summary(threshold_chars = 8000))
#'
#' emb <- LLMR::llm_config("llamacpp", "bge-m3", embedding = TRUE)
#' sage <- agent("Sage", cfg, memory = memory_recall(emb, k = 4))
#' @name memory
NULL

#' @rdname memory
#' @export
memory_buffer <- function(keep = 40L) MemoryBuffer$new(keep = keep)

#' @rdname memory
#' @export
memory_summary <- function(threshold_chars = 12000L, keep_last = 10L,
                           config = NULL) {
  MemorySummary$new(threshold_chars = threshold_chars, keep_last = keep_last,
                    config = config)
}

#' @rdname memory
#' @export
memory_recall <- function(embed_config, keep_recent = 6L, k = 4L) {
  MemoryRecall$new(embed_config = embed_config, keep_recent = keep_recent, k = k)
}

# Internal: rebuild a memory object from $state() (persistence). Retrieval
# memory cannot be restored without its embedding config, so it degrades to a
# buffer with a warning.
memory_restore <- function(state, embed_config = NULL) {
  out <- switch(state$class,
    MemoryBuffer  = do.call(memory_buffer, state$params),
    MemorySummary = do.call(memory_summary, state$params),
    MemoryRecall  = {
      if (is.null(embed_config)) {
        warning("Retrieval memory restored as a plain buffer (no embed_config supplied).",
                call. = FALSE)
        memory_buffer(keep = 1000L)
      } else {
        do.call(memory_recall, c(list(embed_config = embed_config), state$params))
      }
    },
    memory_buffer(keep = 1000L)
  )
  for (m in state$msgs) out$add(m$role, m$content)
  out
}
