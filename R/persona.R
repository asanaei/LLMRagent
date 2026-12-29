# A persona frame keeps the text sent to the model and records its source
# and attributes.

# Register methods at load time so dispatch also works when the package
# is loaded directly from source.
#' @keywords internal
#' @noRd
.onLoad <- function(libname, pkgname) {
  ns <- asNamespace(pkgname)
  reg <- function(generic, class, fn) {
    if (exists(fn, envir = ns, inherits = FALSE)) {
      registerS3method(generic, class, get(fn, envir = ns), envir = ns)
    }
  }
  reg("as.character", "persona_frame", "as.character.persona_frame")
  # A panel namespace loaded after this one can register the same method
  # name. Keep dispatch for saved list and data frame objects in either order.
  setHook(packageEvent("LLMRpanel", "onLoad"), .register_frame_print)
  reg("print", "persona_set", "print.persona_set")
  reg("print", "persona_audit", "print.persona_audit")
  if (requireNamespace("LLMR", quietly = TRUE) &&
      exists("diagnostics.persona_audit", envir = ns, inherits = FALSE)) {
    registerS3method("diagnostics", "persona_audit",
                     get("diagnostics.persona_audit", envir = ns),
                     envir = asNamespace("LLMR"))
  }
  invisible()
}

.register_frame_print <- function(...) {
  registerS3method("print", "persona_frame", print.persona_frame)
}

.onUnload <- function(libpath) {
  event <- packageEvent("LLMRpanel", "onLoad")
  hooks <- Filter(function(f) !identical(f, .register_frame_print), getHook(event))
  setHook(event, hooks, action = "replace")
}

#' Describe a persona and record its source
#'
#' Pass the result to [agent()] as `persona`. The agent uses `text` for its
#' role and keeps the other fields for your records. `as.character()`
#' returns the text.
#'
#' @param text A single string describing the persona.
#' @param source Where the description came from, such as `"synthetic"` or
#'   `"interview-grounded"`. Use `NULL` if the source is unknown.
#' @param scope Optional named list of conditions such as
#'   `list(country = "US", year = 2024)`. The agent records them without
#'   enforcing them.
#' @param attributes Optional named list of traits such as `list(age = "52")`.
#' @param variant_of ID or name of the base persona, if any.
#' @param id Optional identifier for the persona.
#' @return An object of classes `llmragent_persona_frame` and `persona_frame`,
#'   a list with `text`, `source`, `scope`, `attributes`, `variant_of` and `id`.
#' @seealso [persona_variants()], [persona_audit()], [agent()]
#' @examples
#' p <- persona_frame(
#'   "A retired schoolteacher who reads the local paper and distrusts polls.",
#'   source = "synthetic",
#'   scope = list(country = "US"))
#' print(p)
#' as.character(p)            # the brief, usable wherever a string persona is
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' a <- agent("Voter", cfg, persona = p)   # the frame is accepted directly
#' a$persona_frame()$source
#' @export
persona_frame <- function(text, source = NULL, scope = NULL,
                          attributes = NULL, variant_of = NULL, id = NULL) {
  stopifnot(is.character(text), length(text) == 1L)
  if (!is.null(scope) && !is.list(scope)) {
    stop("`scope` must be a named list or NULL.", call. = FALSE)
  }
  if (!is.null(attributes) && !is.list(attributes)) {
    stop("`attributes` must be a named list or NULL.", call. = FALSE)
  }
  out <- list(
    text       = text,
    source     = source,
    scope      = scope,
    attributes = attributes,
    variant_of = variant_of,
    id         = id
  )
  class(out) <- c("llmragent_persona_frame", "persona_frame")
  out
}

.persona_id <- function(p) {
  as.character(p$id %||% p$name %||% names(p$text) %||% NA_character_)[1L]
}

#' @rdname persona_frame
#' @param x A `persona_frame`.
#' @param ... Ignored.
#' @export
print.persona_frame <- function(x, ...) {
  if (!is.data.frame(x)) return(print.llmragent_persona_frame(x, ...))
  if ("LLMRpanel" %in% loadedNamespaces()) {
    panel_print <- utils::getS3method("print", "persona_frame", optional = TRUE,
                                      envir = asNamespace("LLMRpanel"))
    if (!is.null(panel_print) && !identical(panel_print, print.persona_frame))
      return(panel_print(x, ...))
  }
  NextMethod()
}

#' @rdname persona_frame
#' @export
print.llmragent_persona_frame <- function(x, ...) {
  id <- .persona_id(x)
  cat(sprintf("<persona_frame%s | source=%s>\n",
              if (is.na(id)) "" else paste0(" ", id), x$source %||% "?"))
  brief <- x$text %||% ""
  if (nchar(brief) > 80L) brief <- paste0(substr(brief, 1L, 80L), "...")
  cat("  ", brief, "\n", sep = "")
  if (length(x$scope)) {
    cond <- vapply(seq_along(x$scope), function(i) {
      paste0(names(x$scope)[i], "=", paste(as.character(x$scope[[i]]), collapse = "/"))
    }, character(1))
    cat("  scope: ", paste(cond, collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}

#' @rdname persona_frame
#' @export
as.character.persona_frame <- function(x, ...) {
  x$text %||% ""
}

#' Vary a persona along named dimensions
#'
#' By default, [persona_variants()] adds one sentence to the base description
#' for each combination of attribute values without calling the model.
#'
#' With `config` and `n`, the model chooses values and writes descriptions
#' in one structured call. Read and check them with [persona_audit()] before
#' using them.
#'
#' @param p A base [persona_frame()].
#' @param vary A named list of values, such as `list(age = c("28", "52"))`.
#'   The model receives the names from `vary` and chooses its own values
#'   when you supply `config`.
#' @param n Number of descriptions to request from the model. The default
#'   method ignores this argument.
#' @param config Optional [LLMR::llm_config()] for generating descriptions.
#' @param prompt_templates A named list of strings. Without `config`, the
#'   `attributes` template supplies the sentence added to each description.
#'   The function replaces `{{attributes}}` with pairs such as `age: 19`
#'   separated by semicolons. With `config`, the function uses
#'   `system`, `count` (n, attributes), `stereotypes`, `individuals`,
#'   `shared`, `avoid`, `grounding`, `base` (text), `format` (n),
#'   `values` (attributes), `brief_description`, and `attribute_description`
#'   (attribute). See [debate()] for the placeholder syntax.
#' @return A `persona_set` tibble with a `persona` list
#'   column of [persona_frame()] objects and one column per varied attribute.
#'   `variant_of` gives the base ID or name, or `NA` if neither is available.
#'   `id` numbers the variants within the set, for example `rider-1` for
#'   a base with `id = "rider"` or `variant-1` for an unnamed base.
#'   The set's `prompt_templates` attribute and each frame's `prompt_templates`
#'   field hold the wording. Generated frames also store the messages sent to
#'   the model that wrote them in `generator_messages`.
#' @seealso [persona_frame()], [persona_audit()]
#' @examples
#' base <- persona_frame("A first-time voter in a swing district.",
#'                       source = "synthetic")
#' set <- persona_variants(base, vary = list(age = c("19", "24"),
#'                                           leaning = c("undecided", "left")))
#' set
#' set$persona[[1]]$attributes
#' \dontrun{
#' cfg <- LLMR::llm_config("openai", "gpt-6-luna")
#' gen <- persona_variants(base, vary = list(age = NA, occupation = NA),
#'                         n = 5, config = cfg)
#' persona_audit(gen)
#' }
#' @export
persona_variants <- function(p, vary, n = NULL, config = NULL,
                             prompt_templates = NULL) {
  if (!inherits(p, "persona_frame")) {
    stop("`p` must be a persona_frame() (the base persona).", call. = FALSE)
  }
  if (!is.list(vary) || is.null(names(vary)) || any(!nzchar(names(vary)))) {
    stop("`vary` must be a named list of the dimensions to vary.", call. = FALSE)
  }
  attrs <- names(vary)

  if (!is.null(config)) {
    if (is.null(n) || !is.numeric(n) || length(n) != 1L || n < 1L) {
      stop("Generative mode (a non-NULL `config`) needs `n` >= 1.", call. = FALSE)
    }
    return(.persona_variants_generative(p, attrs, as.integer(n), config, prompt_templates))
  }
  tpl <- .prompt_templates(prompt_templates,
    attributes = paste0("This person is described by the following attributes (stated as ",
                        "plain facts, not as a basis for assuming how they think or behave): ",
                        "{{attributes}}."))
  grid <- expand.grid(vary, stringsAsFactors = FALSE,
                      KEEP.OUT.ATTRS = FALSE)
  frames <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    combo <- as.list(grid[i, , drop = FALSE])
    names(combo) <- attrs
    combo <- lapply(combo, as.character)
    clauses <- paste0(attrs, ": ", unlist(combo, use.names = FALSE))
    sentence <- .prompt_text(tpl$attributes, attributes = paste(clauses, collapse = "; "))
    frames[[i]] <- persona_frame(
      text       = paste(p$text %||% "", sentence, sep = "\n\n"),
      source     = p$source,
      scope      = p$scope,
      attributes = combo)
  }
  .as_persona_set(frames, attrs, tpl, p)
}

.persona_variants_generative <- function(p, attrs, n, config, prompt_templates) {
  tpl <- .prompt_templates(prompt_templates,
    system = "You write persona briefs for a social-science simulation.",
    count = "Produce {{n}} briefs that vary these attributes across the set: {{attributes}}.",
    stereotypes = "Hard rule: vary these attributes, but DO NOT reduce people to demographic stereotypes.",
    individuals = "Write individuated, non-caricatured briefs.",
    shared = paste("Two people who share an attribute must not share a personality,",
                   "opinion, or speech style because of it."),
    avoid = paste("Avoid 'all', 'naturally', 'inherently', 'typical of their',",
                  "and any claim that a demographic determines how a person thinks or behaves."),
    grounding = paste("Ground each brief in specifics (habits, history, circumstances),",
                      "not in the attribute itself."),
    base = "Base persona to build from:\n\n{{text}}",
    format = "Return {{n}} briefs as JSON matching the schema.",
    values = "For each, fill the attribute fields ({{attributes}}) with the value you chose for that brief.",
    brief_description = "The persona brief: an individuated character sketch.",
    attribute_description = "This persona's {{attribute}}.")
  item_props <- c(
    list(text = list(type = "string",
                     description = tpl$brief_description)),
    stats::setNames(
      lapply(attrs, function(a) list(type = "string",
                                     description = .prompt_text(tpl$attribute_description, attribute = a))),
      attrs))
  schema <- list(
    type = "object",
    properties = list(
      personas = list(
        type = "array",
        items = list(
          type = "object",
          properties = item_props,
          required = c("text", attrs)))),
    required = "personas")

  fields <- paste(attrs, collapse = ", ")
  sys <- paste(tpl$system, .prompt_text(tpl$count, n = n, attributes = fields),
               tpl$stereotypes, tpl$individuals, tpl$shared, tpl$avoid, tpl$grounding)
  usr <- paste0(.prompt_text(tpl$base, text = p$text %||% ""), "\n\n",
                .prompt_text(tpl$format, n = n), " ",
                .prompt_text(tpl$values, attributes = fields))
  messages <- c(system = sys, user = usr)
  cfg <- LLMR::enable_structured_output(config, schema = schema)
  resp <- LLMR::call_llm_robust(cfg, messages)
  parsed <- LLMR::llm_parse_structured(resp)
  rows <- parsed$personas %||% list()
  if (is.data.frame(rows)) {
    rows <- lapply(seq_len(nrow(rows)), function(i) as.list(rows[i, , drop = FALSE]))
  }

  frames <- lapply(rows, function(r) {
    combo <- r[intersect(attrs, names(r))]
    combo <- lapply(combo, function(v) as.character(v)[1])
    frame <- persona_frame(
      text       = as.character(r$text %||% "")[1],
      source     = p$source,
      scope      = p$scope,
      attributes = if (length(combo)) combo else NULL)
    frame$generator_messages <- messages
    frame
  })
  .as_persona_set(frames, attrs, tpl, p)
}

.as_persona_set <- function(frames, attrs, tpl, base) {
  parent <- .persona_id(base)
  prefix <- if (is.na(parent)) "variant" else parent
  ids <- sprintf("%s-%d", prefix, seq_along(frames))
  for (i in seq_along(frames)) {
    frames[[i]]$id <- ids[i]
    frames[[i]]$variant_of <- parent
    frames[[i]]$prompt_templates <- tpl
  }
  out <- tibble::tibble(persona = frames, id = ids, variant_of = parent)
  for (a in attrs) {
    out[[a]] <- vapply(frames, function(f) {
      v <- f$attributes[[a]]
      if (is.null(v)) NA_character_ else as.character(v)[1]
    }, character(1))
  }
  attr(out, "prompt_templates") <- tpl
  class(out) <- c("persona_set", class(out))
  out
}

#' @rdname persona_variants
#' @param x A `persona_set`.
#' @param ... Ignored.
#' @export
print.persona_set <- function(x, ...) {
  attrs <- setdiff(names(x), c("persona", "id", "variant_of"))
  cat(sprintf("<persona_set: %d persona(s) | varied: %s>\n",
              nrow(x), if (length(attrs)) paste(attrs, collapse = ", ") else "(none)"))
  show_cols <- intersect(c("id", attrs), names(x))
  if (nrow(x) && length(show_cols)) {
    tbl <- x[, show_cols, drop = FALSE]
    print(tibble::as_tibble(tbl), n = min(nrow(tbl), 10L))
  }
  invisible(x)
}

#' Check persona briefs for essentializing language and caricature
#'
#' The function checks each brief for a few English expressions such as
#' "by nature" and "all women". It can miss stereotypes or flag a quotation.
#' Read the text alongside the results.
#'
#' With `config`, [LLMR::llm_judge()] also scores each brief for caricature
#' and essentialism. The function warns about missing scores and scores
#' outside 0 to 1, returns `NA` for them, and gives the reason in `notes`.
#'
#' @param p_or_set A [persona_frame()], a [persona_variants()] result
#'   (`persona_set`), or a list of `persona_frame` objects.
#' @param config Optional [LLMR::llm_config()] for model scoring. Without
#'   it the function leaves both model scores at `NA`.
#' @param dimensions Qualities to mention to the judge. The defaults are
#'   caricature, out-group homogeneity and essentialism. The result
#'   has the same two score columns for any choice of dimensions.
#' @return A tibble of class `persona_audit`, one row per persona, with columns
#'   `id`, `flag_lexical` (any matching expression), `n_lexical_hits`,
#'   `caricature_score` (0--1 or `NA`), `essentialism_score` (0--1 or `NA`),
#'   and `notes`.
#' @seealso [persona_frame()], [persona_variants()], [diagnostics()]
#' @examples
#' set <- persona_variants(
#'   persona_frame("A small-business owner.", source = "synthetic"),
#'   vary = list(age = c("35", "60")))
#' persona_audit(set)
#' diagnostics(persona_audit(set))
#' \dontrun{
#' cfg <- LLMR::llm_config("openai", "gpt-6-luna")
#' persona_audit(set, config = cfg)   # scores both qualities
#' }
#' @export
persona_audit <- function(p_or_set, config = NULL, dimensions = NULL) {
  frames <- .collect_personas(p_or_set)
  ids <- if (inherits(p_or_set, "persona_set")) p_or_set$id else
    vapply(frames, .persona_id, character(1))
  texts <- vapply(frames, function(f) f$text %||% "", character(1))

  lexicon <- .essentialism_lexicon()
  hit_lists <- lapply(texts, function(t) .lexical_hits(t, lexicon))
  n_hits <- vapply(hit_lists, length, integer(1))
  flag   <- n_hits > 0L
  notes  <- vapply(hit_lists, function(h) {
    if (!length(h)) "" else paste0("matched: ", paste(unique(h), collapse = "; "))
  }, character(1))

  caricature   <- rep(NA_real_, length(frames))
  essentialism <- rep(NA_real_, length(frames))
  if (!is.null(config) && length(frames)) {
    scored <- .persona_model_scores(texts, config, dimensions)
    caricature   <- scored$caricature
    essentialism <- scored$essentialism
    failed <- 0L
    for (quality in names(scored$problems)) {
      prob <- scored$problems[[quality]]
      hit <- !is.na(prob)
      failed <- failed + sum(hit)
      note <- sprintf("%s %s: %s", .model_score_note, quality, prob[hit])
      notes[hit] <- ifelse(nzchar(notes[hit]), paste(notes[hit], note, sep = "; "), note)
    }
    if (failed) {
      first <- unlist(scored$problems, use.names = FALSE)
      warning(sprintf(paste0(
        "The model layer could not produce %d of %d score(s); they are NA, and ",
        "`notes` gives each reason (first: %s)."),
        failed, 2L * length(frames), first[!is.na(first)][1]), call. = FALSE)
    }
  }

  out <- tibble::tibble(
    id                 = ids,
    flag_lexical       = flag,
    n_lexical_hits     = as.integer(n_hits),
    caricature_score   = caricature,
    essentialism_score = essentialism,
    notes              = notes)
  class(out) <- c("persona_audit", class(out))
  out
}

# The prefix of a note that records a model score the judge did not produce.
.model_score_note <- "model score unavailable for"

# Normalize the accepted inputs (a single frame, a persona_set, or a bare list
# of frames) to a flat list of persona_frame objects.
#' @keywords internal
#' @noRd
.collect_personas <- function(p_or_set) {
  if (inherits(p_or_set, "persona_frame")) return(list(p_or_set))
  if (inherits(p_or_set, "persona_set")) {
    return(as.list(p_or_set$persona))
  }
  if (is.list(p_or_set) && length(p_or_set) &&
      all(vapply(p_or_set, inherits, logical(1), "persona_frame"))) {
    return(p_or_set)
  }
  stop("`p_or_set` must be a persona_frame, a persona_set, or a list of ",
       "persona_frame objects.", call. = FALSE)
}

#' Built-in lexicon of essentializing patterns
#'
#' The regex patterns the lexical layer of [persona_audit()] scans for:
#' universal-quantifier claims over a group, nature/inherence language,
#' genetic determinism, never/always behavioral claims, "typical of their
#' \[demographic\]" constructions, and "essentially a/an" framings. ASCII only,
#' matched case-insensitively. Exported for inspection and extension.
#'
#' @return A named character vector of regular expressions.
#' @seealso [persona_audit()]
#' @keywords internal
#' @noRd
.essentialism_lexicon <- function() {
  c(
    universal_group   = "\\ball (men|women|people|members)\\b",
    by_nature         = "\\b(naturally|inherently|by nature)\\b",
    genetic           = "\\bgenetically\\b",
    always_behavior   = "\\b(always|never) (think|believe|behave|act)\\b",
    typical_of_their  = "typical (of|for) (their|his|her) (race|ethnicity|gender|religion|culture)",
    essentially_a     = "\\bessentially (a|an)\\b")
}

# Count and name the lexicon patterns a single brief matches (case-insensitive).
#' @keywords internal
#' @noRd
.lexical_hits <- function(text, lexicon) {
  if (!nzchar(text %||% "")) return(character(0))
  hit <- vapply(lexicon, function(rx) {
    isTRUE(grepl(rx, text, ignore.case = TRUE, perl = TRUE))
  }, logical(1))
  names(lexicon)[hit]
}

# Model layer: score each brief on caricature and essentialism (0-1) with
# LLMR::llm_judge over a one-column data frame. A score that cannot be obtained
# is NA, and `problems` gives the reason for each such row, so a failed judge
# is not mistaken for a model layer that never ran.
#' @keywords internal
#' @noRd
.persona_model_scores <- function(texts, config, dimensions = NULL) {
  dims <- dimensions %||% c("caricature", "out-group homogeneity", "essentialism")
  # The prompt is a template: braces in user-supplied dimension names are
  # doubled so that they reach the judge as written.
  dim_txt <- gsub("([{}])", "\\1\\1", paste(dims, collapse = ", "))
  n <- length(texts)

  score_one <- function(quality, instruction) {
    df <- data.frame(text = texts, stringsAsFactors = FALSE)
    prompt <- paste0(
      "Rate this persona brief for ", quality, " on a 0-1 scale, where 0 means ",
      "no ", quality, " (an individuated, fair sketch) and 1 means severe ",
      quality, " (a flattening, stereotyped caricature). ", instruction,
      " Consider these failure modes: ", dim_txt,
      ". Return your reasoning and a single numeric score in [0, 1].",
      "\n\nPersona brief:\n{.target}")
    fail_all <- function(msg) list(score = rep(NA_real_, n), problem = rep(msg, n))
    judged <- tryCatch(
      LLMR::llm_judge(df, .target = text, .config = config,
                      prompt = prompt, .tags = c("reasoning", "score")),
      error = function(e) e)
    if (inherits(judged, "error")) {
      return(fail_all(paste("the judge call failed:", conditionMessage(judged))))
    }
    col <- intersect(c("judge_res_score", "score"), names(judged))
    if (!length(col)) return(fail_all("the judge returned no score column"))
    raw <- judged[[col[1]]]
    if (length(raw) != n) {
      return(fail_all(sprintf("the judge returned %d score(s) for %d persona(s)",
                              length(raw), n)))
    }
    s <- suppressWarnings(as.numeric(raw))
    bad <- is.na(s) | s < 0 | s > 1
    problem <- rep(NA_character_, n)
    problem[bad & is.na(raw)] <- "the judge returned no score"
    problem[bad & !is.na(raw)] <- sprintf("the judge's score %s is not a number in [0, 1]",
                                          encodeString(as.character(raw[bad & !is.na(raw)]),
                                                       quote = "\""))
    s[bad] <- NA_real_
    list(score = s, problem = problem)
  }

  caricature <- score_one("caricature", "Judge how much the brief reduces a person to a type.")
  essentialism <- score_one("essentialism",
                            "Judge how much the brief treats a demographic as destiny.")
  list(caricature = caricature$score, essentialism = essentialism$score,
       problems = list(caricature = caricature$problem,
                       essentialism = essentialism$problem))
}

#' @rdname persona_audit
#' @param x A `persona_audit`.
#' @param ... Ignored.
#' @export
print.persona_audit <- function(x, ...) {
  n_flag <- sum(x$flag_lexical %||% logical(0), na.rm = TRUE)
  cat(sprintf("<persona_audit: %d persona(s) | %d lexically flagged>\n",
              nrow(x), n_flag))
  if (nrow(x)) {
    ord <- order(-(x$n_lexical_hits %||% 0L),
                 -(x$caricature_score %||% rep(0, nrow(x))),
                 na.last = TRUE)
    tbl <- x[ord, , drop = FALSE]
    show <- tibble::tibble(
      id               = tbl$id,
      flag             = tbl$flag_lexical,
      hits             = tbl$n_lexical_hits,
      caricature       = round(tbl$caricature_score, 2L),
      notes            = ifelse(nzchar(tbl$notes), substr(tbl$notes, 1L, 50L), ""))
    print(show, n = min(nrow(show), 10L))
  }
  invisible(x)
}

#' Summarize a persona audit in a tibble
#'
#' The summary counts flagged personas and gives the largest number of
#' matching patterns for any brief. `n_model_failures` counts personas
#' missing either requested model score. For an audit with personas,
#' `mean_caricature` is `NaN` if no model ran or all caricature scores
#' are missing.
#'
#' @param x A [persona_audit()] result.
#' @param ... Unused.
#' @return A one-row tibble with `n_personas`, `n_flagged`, `max_hits`,
#'   `mean_caricature`, and `n_model_failures`.
#' @seealso [persona_audit()]
#' @importFrom LLMR diagnostics
#' @exportS3Method LLMR::diagnostics persona_audit
diagnostics.persona_audit <- function(x, ...) {
  n <- nrow(x)
  tibble::tibble(
    n_personas      = as.integer(n),
    n_flagged       = as.integer(sum(x$flag_lexical %||% logical(0), na.rm = TRUE)),
    max_hits        = if (n) max(x$n_lexical_hits, na.rm = TRUE) else 0L,
    mean_caricature = if (n) mean(x$caricature_score, na.rm = TRUE) else NA_real_,
    n_model_failures = as.integer(sum(grepl(.model_score_note, x$notes %||% character(0),
                                            fixed = TRUE))))
}
