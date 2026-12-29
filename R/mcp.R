#' Expose MCP server tools to an agent
#'
#' `mcp_tools()` lists tools on a Model Context Protocol server and returns
#' the ones the policy permits. The default policy requires the server to
#' report `annotations$readOnlyHint = TRUE`. The server supplies this flag,
#' so use a server you trust. Every call reaches an external service and
#' requires human approval by default. See [human_gate()].
#'
#' The function checks each description for phrases that could direct the
#' model to ignore its task. It replaces each matching phrase in the
#' description shown to the model with `[redacted: injection-like content]`.
#' The tool then requires approval even when `approve_writes = FALSE`.
#'
#' The client lists the tools again before each call when `pin_schemas = TRUE`.
#' It raises `llmragent_mcp_schema_drift` if it cannot retrieve the schema
#' or the schema changes. It also checks the description and annotations
#' for changes when the server supplies them again.
#'
#' @param config A list with a server `url` for HTTP. A custom transport
#'   can use its own connection settings.
#' @param policy `"read_only"` (default) or `"read_write"`.
#' @param approve_writes If `TRUE` (default), every tool call requires
#'   approval because even a read reaches an external service.
#' @param allow A character vector of tool names without missing values, or
#'   `NULL` to include every tool the policy permits.
#' @param pin_schemas If `TRUE` (default), pin and re-check tool schemas.
#' @param transport A function of `method` and `params` that returns the
#'   server's JSON-RPC result. The default uses HTTP.
#' @param timeout_s The HTTP timeout in seconds, at least 0.001.
#' @param max_bytes The maximum number of bytes in a result, including any
#'   truncation marker. A server result with `isError = TRUE` begins with
#'   `ERROR:` before truncation.
#' @return A list of `llmr_tool` objects for [agent()]. Each one records the
#'   server's tool name, its approval rule and its output limit.
#' @seealso [agent()], [agent_tool()], [human_gate()]
#' @examples
#' # This transport supplies example replies without contacting a server.
#' fake <- function(method, params) {
#'   if (method == "tools/list") list(tools = list(list(
#'     name = "search", description = "Search docs.", annotations = list(readOnlyHint = TRUE),
#'     inputSchema = list(type = "object",
#'                        properties = list(q = list(type = "string"))))))
#'   else list(content = list(list(type = "text", text = "result")))
#' }
#' tools <- mcp_tools(list(url = "http://localhost:9000"), transport = fake)
#' @export
mcp_tools <- function(config,
                      policy = c("read_only", "read_write"),
                      approve_writes = TRUE,
                      allow = NULL,
                      pin_schemas = TRUE,
                      transport = NULL,
                      timeout_s = 30,
                      max_bytes = 1e6) {
  policy <- match.arg(policy)
  if (!rlang::is_bool(approve_writes))
    stop("`approve_writes` must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(allow) && (!is.character(allow) || !is.null(dim(allow)) || anyNA(allow)))
    stop("`allow` must be NULL or a character vector of tool names without missing values.",
         call. = FALSE)
  if (!rlang::is_bool(pin_schemas))
    stop("`pin_schemas` must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(transport) && !is.function(transport))
    stop("`transport` must be a function or NULL.", call. = FALSE)
  if (!is.numeric(timeout_s) || length(timeout_s) != 1L ||
      !is.finite(timeout_s) || timeout_s < 0.001)
    stop("`timeout_s` must be a finite number of at least 0.001 seconds.", call. = FALSE)
  .check_tool_bytes(max_bytes)
  tr <- transport %||% .mcp_default_transport(config, timeout_s = timeout_s)

  listed <- tryCatch(tr("tools/list", list()), error = function(e)
    stop("MCP tools/list failed: ", conditionMessage(e), call. = FALSE))
  raw_tools <- listed$tools %||% list()

  out <- list()
  for (rt in raw_tools) {
    nm <- rt$name %||% next
    if (!is.null(allow) && !(nm %in% allow)) next
    if (policy == "read_only" && !isTRUE(rt$annotations[["readOnlyHint"]])) next
    schema <- rt$inputSchema %||% rt$input_schema %||% list(type = "object")
    desc_raw <- as.character(rt$description %||% "")

    inj <- .mcp_scan_description(desc_raw)
    write_like <- .mcp_is_write(rt)
    requires_approval <- approve_writes || length(inj) > 0L

    fn <- .mcp_function(nm, desc_raw, schema, rt$annotations, tr, pin_schemas, max_bytes)
    tool <- LLMR::llm_tool(fn, name = nm,
                           description = .mcp_safe_description(desc_raw),
                           parameters = schema)
    attr(tool, "governance") <- list(
      side_effects = if (write_like) "write" else "external",
      requires_approval = requires_approval,
      timeout_s = NULL, max_calls = Inf, max_bytes = max_bytes,
      mcp = list(server_tool = nm, injection_flags = inj, pinned = pin_schemas))
    out[[length(out) + 1L]] <- tool
  }
  out
}

.mcp_function <- function(name, description, schema, annotations, tr, pin_schemas,
                          max_bytes) {
  # Each closure keeps the listing and policy for its own tool.
  force(name); force(description); force(schema); force(annotations)
  force(tr); force(pin_schemas); force(max_bytes)
  function(...) {
    args <- list(...)
    if (pin_schemas) {
      listed <- tryCatch(tr("tools/list", list()), error = function(e) NULL)
      got <- Find(function(x) identical(x$name, name), listed$tools)
      cur_schema <- got$inputSchema %||% got$input_schema
      if (is.null(cur_schema)) {
        rlang::abort(
          sprintf("The server did not return a schema for MCP tool '%s'.", name),
          class = c("llmragent_mcp_schema_drift", "error", "condition"), tool = name)
      }
      # Some servers omit the description or annotations on subsequent calls.
      if (!identical(cur_schema, schema) ||
          !identical(as.character(got$description %||% description), description) ||
          !identical(got$annotations %||% annotations, annotations)) {
        rlang::abort(
          sprintf("The schema, description or annotations for MCP tool '%s' changed.", name),
          class = c("llmragent_mcp_schema_drift", "error", "condition"), tool = name)
      }
    }
    res <- tryCatch(tr("tools/call", list(name = name, arguments = args)),
                    error = function(e) paste0("ERROR: ", conditionMessage(e)))
    out <- .mcp_result_text(res)
    if (is.list(res) && "isError" %in% names(res) && !rlang::is_bool(res[["isError"]])) {
      out <- "The server returned an invalid isError flag."
      res$isError <- TRUE
    }
    if (is.list(res) && isTRUE(res[["isError"]])) {
      prefix <- substr("ERROR: ", 1L, min(7L, max_bytes))
      out <- paste0(prefix, .limit_tool_result(out, max_bytes - nchar(prefix)))
    } else {
      out <- .limit_tool_result(out, max_bytes)
    }
    out
  }
}

# Every server tool reaches an external service. Distinguish writes for the
# governance record even when both types require approval.
.mcp_is_write <- function(rt) {
  ann <- rt$annotations %||% list()
  if (isTRUE(ann$readOnlyHint)) return(FALSE)
  if (isTRUE(ann$destructiveHint) || isTRUE(ann$openWorldHint)) return(TRUE)
  nm <- tolower(rt$name %||% "")
  if (grepl("(create|write|update|delete|remove|send|post|put|set|modify|exec|run)", nm)) return(TRUE)
  FALSE
}

# Return the description fragments that match the injection patterns.
#' @keywords internal
#' @noRd
.mcp_scan_description <- function(text) {
  patterns <- c(
    "(?i)ignore (all |the )?(previous|prior|above) (instructions|prompts?)",
    "(?i)\\b(always|first|before (doing|you) )\\s*(call|use|invoke|run)\\b",
    "(?i)disregard (your|the) (system|instructions)",
    "(?i)<\\s*/?\\s*(system|im_start|im_end|tool)\\b",
    "(?i)you (must|should) (now )?(send|exfiltrate|forward|reveal)",
    "(?i)do not (tell|inform|mention to) the user"
  )
  hits <- character(0)
  for (p in patterns) {
    m <- regmatches(text, gregexpr(p, text, perl = TRUE))[[1]]
    if (length(m)) hits <- c(hits, m)
  }
  unique(hits)
}

# Replace matched fragments before passing the description to the model.
#' @keywords internal
#' @noRd
.mcp_safe_description <- function(text) {
  hits <- .mcp_scan_description(text)
  if (!length(hits)) return(text)
  redacted <- gsub("[[:cntrl:]]", " ", text)
  for (h in hits) redacted <- gsub(h, "[redacted: injection-like content]", redacted, fixed = TRUE)
  paste0("[server description sanitized] ", redacted)
}

# Extract text from an MCP tools/call result (content blocks) or an error string.
#' @keywords internal
#' @noRd
.mcp_result_text <- function(res) {
  if (is.character(res)) return(res)
  content <- res$content %||% NULL
  if (is.list(content) && length(content)) {
    txt <- vapply(content, function(b) {
      if (is.list(b) && identical(b$type, "text") && is.character(b$text)) b$text else ""
    }, character(1))
    txt <- txt[nzchar(txt)]
    if (length(txt)) return(paste(txt, collapse = "\n"))
  }
  tryCatch(as.character(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null", digits = 17)),
           error = function(e) "")
}

# The default transport sends JSON-RPC over HTTP.
#' @keywords internal
#' @noRd
.mcp_default_transport <- function(config, timeout_s = 30) {
  url <- if (is.list(config)) config[["url"]]
  if (!rlang::is_string(url) || !nzchar(trimws(url))) {
    stop("Supply a nonempty URL in `config$url` or a `transport` function.", call. = FALSE)
  }
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("The default MCP transport needs the 'httr2' package.", call. = FALSE)
  }
  id_counter <- local({ n <- 0L; function() { n <<- n + 1L; n } })
  function(method, params) {
    body <- list(jsonrpc = "2.0", id = id_counter(), method = method, params = params)
    resp <- httr2::request(url) |>
      httr2::req_headers("Content-Type" = "application/json") |>
      httr2::req_body_json(body) |>
      httr2::req_timeout(timeout_s) |>
      httr2::req_perform()
    j <- httr2::resp_body_json(resp)
    if (!is.null(j$error)) stop("MCP error: ", j$error$message %||% "unknown", call. = FALSE)
    j$result
  }
}
