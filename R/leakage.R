#' Detect shared state across experiment cells
#'
#' The function compares agent IDs and message text across cells.
#' Build agents inside `run_fn` when cells should be independent.
#'
#' `shared_agent_instance` means the same agent ID appears in two cells.
#' `memory_bleed` means the cells also share message content for that
#' ID. The comparison alone cannot tell when the message entered memory.
#'
#' The function skips cells with a `NULL` result or a result it cannot
#' convert with [as_agent_run()]. A run with no agent IDs still counts
#' as examined. The function warns and returns `NA` for `clean` if it
#' skips any cells and finds no shared ID.
#'
#' @param x An [agent_experiment()] result with a `result` list column, or
#'   a plain list of [Agent]s or `agent_run` objects. Each list element
#'   counts as one cell.
#' @return An `agent_leakage_report` list. `leaks` is a tibble with columns
#'   `cell_i`, `cell_j`, `agent_id`, `kind` and `evidence`. `clean` is `TRUE`
#'   if every cell was examined and no leak was found, `FALSE` if a leak was
#'   found, and `NA` if no leak was found but some cells could not be examined.
#'   `unexamined` is a tibble with columns `cell` and `reason`. The list also
#'   contains `n_cells` and `n_examined`.
#' @examples
#' \dontrun{
#' design <- data.frame(framing = c("gains", "losses"))
#'
#' # Both cells use the same agent.
#' shared <- agent("S", LLMR::llm_config("groq", "openai/gpt-oss-20b"))
#' bad <- agent_experiment(design, reps = 1, run_fn = function(cond, rep) {
#'   shared$chat(cond$framing)
#'   shared
#' })
#' check_state_leakage(bad)          # clean = FALSE
#'
#' # Each cell gets its own agent.
#' good <- agent_experiment(design, reps = 1, run_fn = function(cond, rep) {
#'   a <- agent("S", LLMR::llm_config("groq", "openai/gpt-oss-20b"))
#'   a$chat(cond$framing)
#'   a
#' })
#' check_state_leakage(good)         # clean = TRUE
#' }
#' @seealso [agent_experiment()], [as_agent_run()]
#' @export
check_state_leakage <- function(x) {
  cells <- .leakage_cells(x)
  n_cells <- cells$n
  results <- cells$results

  ids <- vector("list", n_cells)
  messages <- vector("list", n_cells)
  reason <- rep(NA_character_, n_cells)
  for (i in seq_len(n_cells)) {
    res <- results[[i]]
    info <- NULL
    if (is.null(res)) {
      reason[i] <- "the cell has no result (it failed or returned NULL)"
    } else if (!.has_run_method(res)) {
      reason[i] <- sprintf("the cell returned a <%s>, which carries no agents", class(res)[1])
    } else {
      info <- tryCatch(.leakage_cell_info(res), error = function(e) e)
      if (inherits(info, "error")) {
        reason[i] <- paste("conversion failed:", conditionMessage(info))
        info <- NULL
      }
    }
    ids[[i]] <- if (is.null(info)) character(0) else info$ids
    messages[[i]] <- if (is.null(info)) list() else info$messages
  }
  unexamined <- tibble::tibble(cell = which(!is.na(reason)),
                               reason = reason[!is.na(reason)])

  leaks <- list()
  for (i in seq_len(n_cells)) {
    ids_i <- ids[[i]]
    if (!length(ids_i)) next
    j_seq <- seq_len(n_cells)
    for (j in j_seq[j_seq > i]) {
      shared_ids <- intersect(ids_i, ids[[j]])
      for (aid in shared_ids) {
        leaks[[length(leaks) + 1L]] <- list(
          cell_i = i, cell_j = j, agent_id = aid,
          kind = "shared_agent_instance",
          evidence = sprintf("agent_id %s participates in cells %d and %d",
                             aid, i, j))
        carried <- intersect(messages[[i]][[aid]], messages[[j]][[aid]])
        if (length(carried)) {
          leaks[[length(leaks) + 1L]] <- list(
            cell_i = i, cell_j = j, agent_id = aid,
            kind = "memory_bleed",
            evidence = sprintf(
              "agent_id %s in cell %d remembers %d message(s) from cell %d",
              aid, j, length(carried), i))
        }
      }
    }
  }

  leaks_tbl <- if (length(leaks)) {
    tibble::tibble(
      cell_i   = vapply(leaks, function(l) as.integer(l$cell_i), integer(1)),
      cell_j   = vapply(leaks, function(l) as.integer(l$cell_j), integer(1)),
      agent_id = vapply(leaks, function(l) as.character(l$agent_id), character(1)),
      kind     = vapply(leaks, function(l) as.character(l$kind), character(1)),
      evidence = vapply(leaks, function(l) as.character(l$evidence), character(1)))
  } else {
    tibble::tibble(
      cell_i = integer(0), cell_j = integer(0), agent_id = character(0),
      kind = character(0), evidence = character(0))
  }

  clean <- if (nrow(leaks_tbl)) FALSE else if (nrow(unexamined)) NA else TRUE
  if (is.na(clean)) {
    cli::cli_warn(c(
      sprintf("The leakage check is inconclusive: %d of %d cell(s) could not be examined.",
              nrow(unexamined), n_cells),
      i = sprintf("First reason (cell %d): %s", unexamined$cell[1],
                  gsub("}", "}}", gsub("{", "{{", unexamined$reason[1], fixed = TRUE), fixed = TRUE)),
      i = "Return the agents or the run from `run_fn` so each cell can be inspected."))
  }
  structure(
    list(leaks = leaks_tbl, clean = clean, n_cells = n_cells,
         n_examined = n_cells - nrow(unexamined), unexamined = unexamined),
    class = "agent_leakage_report")
}

# Resolve the input into a list of per-cell results plus a cell count. An
# agent_experiment (or any data frame carrying a `result` list-column) exposes
# its cells through that column; a plain list treats each element as a cell.
#' @keywords internal
#' @noRd
.leakage_cells <- function(x) {
  if (inherits(x, "agent_experiment") || (is.data.frame(x) && "result" %in% names(x))) {
    res <- x$result
    if (!is.list(res)) res <- as.list(res)
    return(list(results = res, n = length(res)))
  }
  if (is.list(x)) {
    return(list(results = x, n = length(x)))
  }
  stop("check_state_leakage() expects an agent_experiment result (a tibble ",
       "with a `result` list-column) or a list of Agent / agent_run objects.",
       call. = FALSE)
}

.leakage_cell_info <- function(res) {
  run <- as_agent_run(res)
  ids <- unique(as.character(run$participants$agent_id))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  state <- as_tibble(run, "state")
  if (!all(c("agent_id", "content") %in% names(state)))
    stop("The memory table lacks agent IDs or message text.", call. = FALSE)
  keep <- !is.na(state$content)
  list(ids = ids, messages = split(state$content[keep], state$agent_id[keep]))
}

#' @export
print.agent_leakage_report <- function(x, ...) {
  cat(sprintf("<agent_leakage_report | %d cell(s) | clean: %s>\n",
              x$n_cells, if (is.na(x$clean)) "NA" else if (isTRUE(x$clean)) "TRUE" else "FALSE"))
  n_unexamined <- if (is.data.frame(x$unexamined)) nrow(x$unexamined) else 0L
  if (isTRUE(x$clean)) {
    cat("  No shared agents, memory, or state detected across cells.\n")
  } else if (is.na(x$clean)) {
    cat(sprintf("  Inconclusive: no leak found, but %d of %d cell(s) could not be examined.\n",
                n_unexamined, x$n_cells))
    print(x$unexamined)
  } else {
    if (n_unexamined) {
      cat(sprintf("  %d cell(s) could not be examined; see `unexamined`.\n", n_unexamined))
    }
    # Summarize the leak kinds in plain text so their full names are always
    # shown; the tibble below abbreviates columns to the console width, which
    # can truncate a kind like "shared_agent_instance" on a narrow terminal.
    counts <- table(x$leaks$kind)
    for (k in names(counts)) cat(sprintf("  %s: %d\n", k, counts[[k]]))
    print(x$leaks)
  }
  invisible(x)
}
