---
name: llmragent
description: Run studies with language model agents in R. Set budgets, approve tool calls and keep a record of each study.
---

# LLMRagent

LLMRagent requires LLMR 0.10.0 or later. Install it with
`install.packages("LLMRagent")`. For the Groq examples, set `GROQ_API_KEY`
outside the script. Constructing an agent needs no key.

## Pilot a question

```r
library(LLMRagent)
cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
pilot <- agent(
  "Pilot", cfg,
  persona = "You design surveys. Explain wording problems in plain language.",
  budget = budget(max_calls = 3)
)
LLMR::llm_log_enable("pilot.jsonl")
pilot$chat("Is this item clear? 'Is bus service cheap and reliable?'")
pilot$chat("Split that item into two questions.")
pilot$transcript()
pilot$usage()
run <- as_agent_run(pilot)
LLMR::llm_log_disable()
```

`$chat()` returns text invisibly and adds a completed exchange to memory.
`$reply()` returns text without using memory. `$ask_structured(text, schema)`
skips memory and agent tools. It returns a list or `NULL` if parsing fails.
`reset(pilot)` clears memory and keeps the trace and budget counters.

`memory_buffer()` supplies the last 40 messages by default.
`memory_summary()` condenses older exchanges. `memory_recall()` selects
older messages by similarity. To compute embeddings locally, use
`memory_recall(LLMR::llm_config("llamacpp", "bge-m3", embedding = TRUE))`.

`max_calls` counts model rounds, including failures, plus summary and
embedding operations. The agent checks `max_tokens` against reported totals
before the next round. Check `n_unknown_usage` for missing counts.
`max_seconds` includes approval pauses. An exhausted budget raises
`llmragent_budget_error`.

## Approve a tool call

```r
reminder <- human_gate(agent_tool(
  function(day) paste("Simulated reminder for", day),
  name = "send_reminder",
  description = "Simulate a survey reminder for a weekday.",
  parameters = list(day = list(type = "string")),
  required = "day",
  side_effects = "external"
))
coordinator <- agent("Coordinator", cfg, tools = list(reminder))
pending <- tryCatch(
  coordinator$chat("Call send_reminder once for Tuesday."),
  llmragent_pending_approval = function(e) e$checkpoint
)
pending
```

The model can answer without a tool. If `pending` is a checkpoint, inspect
the name and arguments before deciding. `"reject"` sends a denial and counts
toward `max_tool_calls`. `"edit"` takes a complete replacement list in `edit`.

```r
if (inherits(pending, "llmragent_checkpoint")) {
  decided <- approve_tool_call(pending, "approve")
  result <- tryCatch(
    resume_run(decided),
    llmragent_pending_approval = function(e) e$checkpoint
  )
  print(result)
  if (inherits(result, "agent_resume_result")) coordinator <- result$agent
}
```

Continue with the rebuilt agent after a completed turn. A further tool
request can pause again. The agent refuses invalid tool arguments and calls
from a truncated reply before seeking approval. Those refusals do not count
toward the tool budget.

`guardrail()` checks input, output or tool use. An input block stops a
request before sending. A tool check can block execution in the `"pre"`
phase. By default `mcp_tools()` exposes only server tools marked read-only
and requires approval even for reads.

## Compare conditions

Build an agent inside `run_fn` for each replication. Return the agent or a
study result if you want to examine the calls with `as_agent_run()`.

```r
design <- data.frame(topic = c("bus fares", "bus reliability"))
study <- agent_experiment(design, reps = 2, run_fn = function(cond, rep) {
  a <- agent("Writer", cfg, quiet = TRUE)
  a$chat(paste("Draft one survey item about", cond$topic))
  a
})
diagnostics(study)
check_state_leakage(study)
```

Parallel experiments write to the active LLMR log.
For a resumable experiment, call `LLMR::llm_log_enable("study.jsonl", reuse = TRUE)`
before the first run. With reuse enabled, parallel cells run in one process.
Use `reuse = "only"` for a rerun that sends no model requests. Tool functions
can run again. Protect the log because it includes raw replies by default.

Use `interview()` for one respondent or `deliberate()` for a panel vote.
The interview table is in `$qa`. A deliberation returns `$transcript`
and `$votes`. A tie or no valid vote gives `$decision = NA`. The presets
accept `prompt_templates` for changes to their wording.

Use `agent_robustness()` to vary settings. Supply a base `config` and
use `perturb$config` in `function(cond, rep, perturb)`. `$axis_status` marks
an axis `"not applied"` when the call record shows that LLMR dropped its setting.

Use `agent_as_tool()` when a model decides whom to consult.
`agent_pipeline()` passes each reply to the next agent in a fixed order.
`agent_fanout_synthesis()` combines separate drafts. Check
`$workers$response_text` for drafts and `$verification$sound` for the
verdict. An unreadable verdict gives `NA` and a warning.

## Inspect and save a run

```r
saveRDS(run, "pilot.rds")
saved <- readRDS("pilot.rds")
tibble::as_tibble(saved, level = "call")
diagnostics(saved)
report(saved, limits_note = "The pilot checks item wording.")
calls <- LLMR::llm_log_read("pilot.jsonl")
calls$response_text
calls$record[[1]]$request
```

The other table levels are `"utterance"`, `"event"`, `"tool"` and `"state"`.
The tool table gives arguments and results as text. Use `view_run(saved)`
to inspect the tables in a browser. The report omits the closing note
by default. Keep the log and saved run private.

Use `save_agent()` to keep an agent for later chats. It refuses literal
keys in agent and memory configurations. Reattach tools with `load_agent()`.
For a workflow, use `resume_workflow()` on a paused or failed run.
Use `fork_workflow()` to try a different analysis from a saved step.

See `vignette("getting-started", package = "LLMRagent")` and the
[function reference](https://asanaei.github.io/LLMRagent/reference/).
