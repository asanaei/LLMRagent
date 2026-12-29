# Each combination of axis levels is an experiment condition. The
# procedure receives those levels through its `perturb` argument.

# ---- axis constructors ------------------------------------------------------

#' Choose settings for a sensitivity check
#'
#' These helpers describe what to vary in [agent_robustness()]. Each cell
#' represents one replication of one design row at one combination of
#' settings. Pass the settings in a named list, for example
#' `vary = list(temperature = vary_temperature(0.2, 0.9))`.
#' You can also use `vary = list(temperature = c(0.2, 0.9))`.
#'
#' @param ... Model names for `vary_models` or temperatures for
#'   `vary_temperature`. For `vary_prompt`, either named template strings or
#'   `prompt` with `paraphrase = n` and `config` to request `n` paraphrases. For
#'   `vary_persona`, persona variants (strings or a `persona_set`). For
#'   `vary_option_order`, the orders (`"as_is"`, `"reverse"`, `"random"`).
#' @param paraphrase Number of paraphrases to request.
#' @param config A model configuration for generating paraphrases.
#'   [agent_robustness()] requests them once before running the cells.
#' @param seed Optional seed for `"random"` option order. A supplied
#'   seed gives each cell the same permutation for the same options
#'   and leaves R's random stream unchanged. With `NULL`, each call
#'   draws a permutation from the current stream.
#' @return An `agent_axis` object.
#' @name robustness-axes
#' @seealso [agent_robustness()]
NULL

#' @rdname robustness-axes
#' @export
vary_models <- function(...) .axis("model", c(...))

#' @rdname robustness-axes
#' @export
vary_temperature <- function(...) .axis("temperature", c(...))

#' @rdname robustness-axes
#' @param prompt Text to paraphrase. The original wording is the first
#'   level. Use `perturb$prompt(x)` in `run_fn` to select the wording.
#' @export
vary_prompt <- function(..., prompt = NULL, paraphrase = NULL, config = NULL) {
  if (!is.null(paraphrase)) {
    if (is.null(prompt) || !nzchar(prompt)) {
      stop("vary_prompt(paraphrase=) needs `prompt =` (the actual prompt text ",
           "to paraphrase) and `config =` (a generative llm_config).",
           call. = FALSE)
    }
    return(structure(list(axis = "prompt", mode = "paraphrase",
                          n = as.integer(paraphrase), prompt = prompt,
                          config = config),
                     class = "agent_axis"))
  }
  templates <- c(...)
  structure(list(axis = "prompt", mode = "templates", levels = templates),
            class = "agent_axis")
}

#' @rdname robustness-axes
#' @export
vary_persona <- function(...) {
  v <- list(...)
  if (length(v) == 1L && inherits(v[[1]], "persona_set")) {
    return(structure(list(axis = "persona", mode = "set", set = v[[1]]),
                     class = "agent_axis"))
  }
  structure(list(axis = "persona", mode = "levels", levels = unlist(v)),
            class = "agent_axis")
}

#' @rdname robustness-axes
#' @export
vary_option_order <- function(..., seed = NULL) {
  orders <- c(...)
  if (!length(orders)) orders <- c("as_is", "reverse")
  structure(list(axis = "option_order", levels = orders, seed = seed),
            class = "agent_axis")
}

#' @keywords internal
#' @noRd
.axis <- function(name, levels) {
  structure(list(axis = name, mode = "levels", levels = levels),
            class = "agent_axis")
}

# Normalize a vary= list entry (a bare vector or an agent_axis) to an axis spec.
#' @keywords internal
#' @noRd
.as_axis <- function(name, value) {
  if (inherits(value, "agent_axis")) return(value)
  .axis(name, value)
}

# The levels of an axis as a simple labeled vector (for the design grid).
#' @keywords internal
#' @noRd
.axis_levels <- function(ax) {
  switch(ax$mode %||% "levels",
    levels    = ax$levels,
    templates = if (!is.null(names(ax$levels))) names(ax$levels) else ax$levels,
    set       = ax$set$id,
    paraphrase = paste0("paraphrase_", seq_len(ax$n)),
    ax$levels)
}

# ---- the battery ------------------------------------------------------------

#' Check how much a result changes across settings
#'
#' [agent_robustness()] runs every combination of the values in `vary`
#' for each row of `design`. Each replication makes one cell in the
#' results. The function compares outcomes across levels of each setting.
#'
#' A two-argument `run_fn(cond, rep)` must apply the values in `cond`
#' itself. If you supply a base configuration, `perturb$config` gives the cell's
#' model and temperature. The third argument, `perturb`, also supplies
#' functions to change the text and option order. Call `perturb$persona(x)`
#' for the persona, `perturb$prompt(x)` for the question or
#' `perturb$reorder(options)` for the choices.
#'
#' @param run_fn A function `function(cond, rep[, perturb])` that returns a
#'   result to assess with `measure`.
#' @param design A data frame of baseline conditions. The default uses
#'   one empty condition.
#' @param reps Number of replications for each design row and combination
#'   of settings.
#' @param vary A named list of vectors or settings from [vary_models()]
#'   and related helpers. Use the names `model`, `temperature`, `prompt`,
#'   `persona` or `option_order` for the corresponding changes.
#' @param measure A function `result -> scalar` that produces the quantity
#'   to assess, or a field name. If `NULL`, the result is used when it is
#'   already scalar.
#' @param baseline The default `"first"` uses the first level of each
#'   setting. Any other value serves as the reference for every setting.
#' @param config The base model configuration for `perturb$config`.
#' @param parallel Passed to [agent_experiment()].
#' @param quiet Passed to [agent_experiment()].
#' @param ... Reserved. Leave empty.
#' @return An `agent_robustness` list with `cells` (the full design with
#'   changes, `measure_value` and `measure_error`), `by_axis` (one row per
#'   level of each setting with `instability`, `dispersion`, `agreement_alpha`,
#'   `failure_rate`, `flips_vs_baseline`, `delta_mean`), and `overall` (a
#'   `fragile` flag). A cell fails if its run or `measure` raises an error, or
#'   if `measure` returns anything other than one non-`NA` value. Failed cells
#'   count toward `failure_rate`. Only measured cells enter the comparisons.
#'   Agreement pairs replicate r at one level with replicate r at another
#'   within the same condition. When no cell can be measured, `dispersion`,
#'   `max_instability`, and `fragile` are `NA`.
#'   The function uses numeric summaries only when every measured value
#'   converts to a number. Otherwise it treats the values as categories.
#'   The function checks whether LLMR recorded a dropped setting in calls
#'   made with `perturb$config`. Without a base configuration, it checks
#'   an `llmr_response` returned by `run_fn`. A recorded omission of a
#'   varied value sets `axis_status` to `"not applied"` for that setting.
#'   The function warns and leaves its comparisons missing. A missing
#'   status means it found no recorded omission. The `axes` list gives
#'   the levels.
#'   Instability is the share of measured values that differ from the most
#'   common value at the baseline. The result is `fragile` when the largest
#'   share exceeds 0.1.
#' @seealso [agent_experiment()], [LLMR::llm_replicate()],
#'   [LLMR::llm_agreement()]
#' @examples
#' \dontrun{
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
#' batt <- agent_robustness(
#'   run_fn = function(cond, rep, perturb) {
#'     a <- agent("Voter", perturb$config, persona = "A regular bus rider.")
#'     a$reply("Should the city lower bus fares? Answer yes or no.")
#'   },
#'   vary = list(temperature = c(0.2, 0.9)),
#'   config = cfg,
#'   reps = 3,
#'   measure = function(r) tolower(trimws(r))
#' )
#'
#' batt$by_axis
#' }
#' @export
agent_robustness <- function(run_fn, design = NULL, reps = 1L, vary = list(),
                             measure = NULL, baseline = "first",
                             config = NULL, parallel = FALSE, quiet = TRUE, ...) {
  stopifnot(is.function(run_fn))
  if (!length(vary)) stop("Provide at least one axis in `vary`.", call. = FALSE)

  axes <- stats::setNames(
    lapply(names(vary), function(nm) .as_axis(nm, vary[[nm]])), names(vary))

  # Generate each paraphrase set once so cells on that axis share the same wording.
  axes <- lapply(axes, function(ax) {
    if (identical(ax$axis, "prompt") && identical(ax$mode, "paraphrase")) {
      paras <- .generate_paraphrases(ax$prompt, ax$n, ax$config)
      if (!length(paras)) {
        stop("Paraphrase generation returned no usable paraphrases, so the ",
             "prompt axis has nothing to compare.", call. = FALSE)
      }
      if (length(paras) < ax$n) {
        warning(sprintf(paste0(
          "Asked for %d paraphrases and received %d; the prompt axis compares the ",
          "original with %d paraphrase(s)."), ax$n, length(paras), length(paras)),
          call. = FALSE)
      }
      lv <- c(original = ax$prompt,
              stats::setNames(paras, paste0("paraphrase_", seq_along(paras))))
      ax$mode <- "templates"
      ax$levels <- lv
    }
    ax
  })

  grid <- expand.grid(lapply(axes, .axis_levels), stringsAsFactors = FALSE,
                      KEEP.OUT.ATTRS = FALSE)
  names(grid) <- names(axes)

  base_design <- if (is.null(design)) data.frame(.unit = 1L) else design
  full <- merge(base_design, grid, by = character(0))  # cross join

  wrapped <- function(cond, rep) {
    pert <- .build_perturb(cond, axes, config)
    omitted <- character()
    check <- function(changes) {
      if (!NROW(changes)) return()
      last <- !duplicated(changes$param, fromLast = TRUE)
      dropped <- changes$param[last & changes$action == "dropped" &
                               is.na(changes[["sent"]] %||% NA_character_)]
      for (key in intersect(names(axes), dropped)) {
        value <- changes[["declared"]][last & changes$param == key]
        setting <- pert$config$model_params[[key]] %||% cond[[key]]
        if (identical(as.character(setting), value))
          omitted <<- union(omitted, key)
      }
    }
    # Track this cell even when the procedure returns only the reply text.
    if (!is.null(pert$config)) attr(pert$config, "on_adjustments") <- check
    value <- if (length(formals(run_fn)) >= 3L) run_fn(cond, rep, pert) else run_fn(cond, rep)
    if (is.null(pert$config) && inherits(value, "llmr_response")) {
      check(value$adjustments)
      for (round in value$tool_loop$records) check(round$adjustments)
    }
    list(value = value, omitted = omitted)
  }

  exp <- agent_experiment(full, wrapped, reps = reps, parallel = parallel,
                          quiet = quiet, ...)
  omitted <- unique(unlist(lapply(exp$result, `[[`, "omitted"), use.names = FALSE))
  exp$result <- lapply(exp$result, `[[`, "value")
  status <- stats::setNames(rep(NA_character_, length(axes)), names(axes))
  if (length(omitted)) {
    status[omitted] <- "not applied"
    warning("A request omitted a varied setting. Axes not applied: ",
            paste(omitted, collapse = ", "), ".", call. = FALSE)
  }

  # Reduce each cell's result to a scalar measure. A cell whose run succeeded
  # but whose measure failed, or gave something other than one value, is a
  # failed measurement: it is recorded in `measure_error` and counted as a
  # failure, not dropped.
  measured <- lapply(seq_len(nrow(exp)), function(i) {
    if (!is.na(exp$error[i])) return(list(value = NA_character_, error = NA_character_))
    res <- exp$result[[i]]
    if (is.null(res)) return(list(value = NA_character_, error = "the run returned NULL"))
    val <- tryCatch(
      if (is.function(measure)) measure(res)
      else if (is.character(measure)) res[[measure]]
      else res,
      error = function(e) e)
    if (inherits(val, "error")) {
      return(list(value = NA_character_, error = conditionMessage(val)))
    }
    if (is.null(val) || length(val) != 1L) {
      return(list(value = NA_character_,
                  error = sprintf("the measure returned %d values, not one",
                                  length(val))))
    }
    if (is.na(val)) return(list(value = NA_character_, error = "the measure returned NA"))
    list(value = as.character(val), error = NA_character_)
  })
  exp$measure_value <- vapply(measured, `[[`, character(1), "value")
  exp$measure_error <- vapply(measured, `[[`, character(1), "error")
  n_measure_failed <- sum(!is.na(exp$measure_error))
  if (n_measure_failed) {
    cli::cli_warn(c(
      sprintf("The measure failed in %d of %d cell(s); they count as failures.",
              n_measure_failed, nrow(exp)),
      i = sprintf("First reason: %s", gsub("}", "}}", gsub("{", "{{",
        exp$measure_error[!is.na(exp$measure_error)][1], fixed = TRUE), fixed = TRUE))))
  }

  axis_names <- names(axes)
  by_axis <- .robustness_by_axis(exp, axis_names, baseline, omitted)
  overall <- .robustness_overall(exp, by_axis)

  structure(list(cells = tibble::as_tibble(exp), by_axis = by_axis,
                 overall = overall, axes = lapply(axes, .axis_levels), axis_status = status),
            class = "agent_robustness")
}

# Build the per-cell `perturb` helper bundle from the cell's axis levels.
#' @keywords internal
#' @noRd
.build_perturb <- function(cond, axes, base_config) {
  cfg <- base_config
  # model / temperature overrides
  if ("model" %in% names(cond) && !is.null(cfg)) cfg$model <- as.character(cond$model)
  if ("temperature" %in% names(cond) && !is.null(cfg)) {
    cfg$model_params <- cfg$model_params %||% list()
    cfg$model_params$temperature <- as.numeric(cond$temperature)
  }
  prompt_fn <- function(x) {
    ax <- axes$prompt
    if (is.null(ax)) return(x)
    lvl <- as.character(cond$prompt)
    tmpl <- if (!is.null(names(ax$levels))) ax$levels[[lvl]] else lvl
    if (is.null(tmpl) || is.na(tmpl)) x else tmpl
  }
  persona_fn <- function(x) {
    ax <- axes$persona
    if (is.null(ax)) return(x)
    lvl <- as.character(cond$persona)
    if (identical(ax$mode, "set")) {
      i <- match(lvl, ax$set$id)
      if (!is.na(i)) return(ax$set$persona[[i]])
      return(x)
    }
    if (nzchar(lvl)) paste0(x, "\n\n", lvl) else x
  }
  reorder_fn <- function(options) {
    ax <- axes$option_order
    if (is.null(ax)) return(options)
    lvl <- as.character(cond$option_order)
    switch(lvl,
      reverse = rev(options),
      # A supplied seed gives each cell the same permutation without
      # advancing the session's random stream.
      random  = if (is.null(ax$seed)) sample(options)
                else .with_local_seed(ax$seed, function() sample(options)),
      options)
  }
  list(config = cfg, prompt = prompt_fn, persona = persona_fn, reorder = reorder_fn)
}

# One row per (axis, level): instability and dispersion of the measure.
#' @keywords internal
#' @noRd
.robustness_by_axis <- function(exp, axis_names, baseline, omitted = character()) {
  rows <- list()
  # A cell counts as measured only when its run and its measure both succeeded.
  ok <- is.na(exp$error) & is.na(exp$measure_error %||% rep(NA_character_, nrow(exp)))
  mv <- exp$measure_value
  is_num <- any(ok) && !anyNA(suppressWarnings(as.numeric(mv[ok])))
  for (ax in axis_names) {
    levs <- unique(exp[[ax]])
    base_lev <- if (identical(baseline, "first")) levs[1] else baseline
    base_vals <- mv[exp[[ax]] == base_lev & ok]
    base_mode <- .mode_value(base_vals)
    for (lv in levs) {
      sel <- exp[[ax]] == lv
      vals <- if (ax %in% omitted) character() else mv[sel & ok]
      n <- sum(sel)
      n_fail <- sum(sel & !ok)
      disp <- if (is_num) stats::sd(as.numeric(vals))
              else .norm_entropy(vals)
      comparable <- length(vals) > 0L && !is.na(base_mode)
      flips <- if (comparable) sum(vals != base_mode) else NA_integer_
      instab <- if (comparable) flips / length(vals) else NA_real_
      delta <- if (is_num && length(vals) && length(base_vals))
        mean(as.numeric(vals)) - mean(as.numeric(base_vals)) else NA_real_
      rows[[length(rows) + 1L]] <- tibble::tibble(
        axis = ax, level = as.character(lv), n = n, n_failed = n_fail,
        failure_rate = if (n) n_fail / n else NA_real_,
        instability = instab, dispersion = disp,
        agreement_alpha = NA_real_,  # filled below across the axis
        flips_vs_baseline = flips, delta_mean = delta)
    }
    # axis-level agreement across its levels: lay each level's per-unit measure
    # into a column and compute Krippendorff's alpha across columns (interval
    # for a numeric measure, nominal otherwise).
    if (!ax %in% omitted)
      rows <- .fill_axis_alpha(rows, exp, ax, ok, mv, is_num = is_num)
  }
  do.call(rbind, rows)
}

# Compute one Krippendorff alpha for an axis (agreement of the measure across
# that axis's levels, paired by the other design columns) and write it into the
# axis's rows.
#' @keywords internal
#' @noRd
.fill_axis_alpha <- function(rows, exp, ax, ok, mv, is_num = FALSE) {
  alpha <- tryCatch({
    other <- setdiff(names(exp), c(ax, "result", "error", "duration", "rep",
                                   "measure_value", "measure_error", ".unit"))
    df <- exp[ok, , drop = FALSE]
    # Keep numeric values as numbers so interval alpha uses their distances.
    df$.m <- if (is_num) as.numeric(mv[ok]) else mv[ok]
    if (!length(other)) {
      # A missing replicate must not shift the pairs that follow it.
      df$.unit_key <- as.character(df$rep)
    } else {
      # The unit is the combination of the other design columns and the
      # replication, so replicate r at one level pairs with replicate r at
      # another and every replicate enters the agreement.
      df$.unit_key <- paste(apply(df[, other, drop = FALSE], 1L, paste, collapse = "|"),
                            df$rep, sep = "#rep")
    }
    # Use one column per level because stats::reshape can collapse numeric
    # level labels. Repeated design rows use the first measure per unit and level.
    df <- df[!duplicated(df[, c(".unit_key", ax)]), c(".unit_key", ax, ".m"), drop = FALSE]
    levs <- unique(as.character(df[[ax]]))
    units <- unique(df$.unit_key)
    # Alpha needs units observed at more than one level.
    if (length(levs) < 2L || !length(units)) {
      NA_real_
    } else {
      wide <- as.data.frame(lapply(levs, function(lv) {
        sub <- df[as.character(df[[ax]]) == lv, , drop = FALSE]
        sub$.m[match(units, sub$.unit_key)]
      }), stringsAsFactors = FALSE)
      names(wide) <- paste0("lvl_", seq_along(levs))
      ag <- LLMR::llm_agreement(wide, cols = names(wide),
                                metric = if (isTRUE(is_num)) "interval" else "nominal")
      ag$summary$krippendorff_alpha
    }
  }, error = function(e) {
    warning(sprintf("Agreement across the levels of axis '%s' could not be computed: %s",
                    ax, conditionMessage(e)), call. = FALSE)
    NA_real_
  })
  for (i in seq_along(rows)) if (identical(rows[[i]]$axis, ax)) rows[[i]]$agreement_alpha <- alpha
  rows
}

#' @keywords internal
#' @noRd
.robustness_overall <- function(exp, by_axis) {
  failed <- !is.na(exp$error) | !is.na(exp$measure_error %||% rep(NA_character_, nrow(exp)))
  inst <- by_axis$instability
  alph <- by_axis$agreement_alpha
  # With no measured cell there is no instability to report: one row of NAs
  # (fragile = NA), never a zero-row table or a -Inf/Inf summary.
  measured <- any(!is.na(inst))
  tibble::tibble(
    n_cells = nrow(exp),
    failure_rate = mean(failed),
    worst_axis = if (measured) by_axis$axis[which.max(inst)] else NA_character_,
    max_instability = if (measured) max(inst, na.rm = TRUE) else NA_real_,
    min_alpha = if (any(!is.na(alph))) min(alph, na.rm = TRUE) else NA_real_,
    n_axes = length(unique(by_axis$axis)),
    fragile = if (measured) max(inst, na.rm = TRUE) > 0.1 else NA
  )
}

# ---- small helpers ----------------------------------------------------------

# Run `f()` under a local seed, restoring the global RNG state afterward, so a
# reproducible permutation does not clobber the caller's random stream.
#' @keywords internal
#' @noRd
.with_local_seed <- function(seed, f) {
  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (has_seed) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  if (!is.null(seed)) set.seed(seed)
  f()
}

#' @keywords internal
#' @noRd
.mode_value <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  t <- sort(table(x), decreasing = TRUE)
  names(t)[1]
}

#' @keywords internal
#' @noRd
.norm_entropy <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_real_)   # nothing measured: dispersion is unknown
  if (length(x) < 2L) return(0)
  p <- prop.table(table(x))
  h <- -sum(p * log(p))
  hmax <- log(length(p))
  if (hmax == 0) 0 else as.numeric(h / hmax)
}

# Generate prompt paraphrases via one structured strong-model call. Returns the
# paraphrase strings; falls back to the empty set on failure.
#' @keywords internal
#' @noRd
.generate_paraphrases <- function(prompt, n, config) {
  if (is.null(config)) {
    stop("vary_prompt(paraphrase=) needs config (a generative llm_config).",
         call. = FALSE)
  }
  schema <- list(type = "object", properties = list(
    paraphrases = list(type = "array", items = list(type = "string"))),
    required = list("paraphrases"))
  resp <- LLMR::call_llm_robust(
    LLMR::enable_structured_output(config, schema = schema),
    c(system = paste("Produce exactly", n, "faithful paraphrases of the prompt",
                     "the user gives. Preserve its meaning and any answer format",
                     "exactly; vary only the wording. Return JSON",
                     '{"paraphrases":[...]}.'),
      user = paste0("PROMPT TO PARAPHRASE:\n", prompt)))
  pp <- tryCatch(LLMR::llm_parse_structured(resp)$paraphrases, error = function(e) NULL)
  if (is.null(pp) || !length(pp)) character(0) else
    vapply(pp, as.character, character(1))[seq_len(min(n, length(pp)))]
}

#' @export
print.agent_robustness <- function(x, ...) {
  o <- x$overall
  cat(sprintf("<agent_robustness | %d cell(s) | %d axes | fragile: %s>\n",
              o$n_cells, o$n_axes, o$fragile))
  cat(sprintf("  worst axis: %s | max instability: %.3f | failure rate: %.1f%%\n",
              o$worst_axis %||% "-", o$max_instability %||% NA_real_,
              100 * (o$failure_rate %||% NA_real_)))
  cat("  per-axis detail in $by_axis\n")
  omitted <- names(x$axis_status)[x$axis_status %in% "not applied"]
  if (length(omitted)) cat("  not applied: ", paste(omitted, collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' @exportS3Method LLMR::diagnostics agent_robustness
diagnostics.agent_robustness <- function(x, ...) x$overall

#' @export
as.data.frame.agent_robustness <- function(x, ...) as.data.frame(x$by_axis, ...)
