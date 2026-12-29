# LLMRagent <img src="man/figures/logo.png" align="right" width="120" alt="LLMRagent logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/asanaei/LLMRagent/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/asanaei/LLMRagent/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Website](https://img.shields.io/badge/docs-pkgdown-blue.svg)](https://asanaei.github.io/LLMRagent/)
<!-- badges: end -->

LLMRagent lets you run a study with language models in R. Give each agent a
role, set a budget and keep a record of the exchange. You can use agents to
pilot interview questions or compare how groups discuss a proposal.

## Install

```r
install.packages("LLMRagent")
```

LLMRagent requires [LLMR](https://asanaei.github.io/LLMR/) 0.10.0 or later.
For this example, follow [Set up a model](https://asanaei.github.io/LLMR/articles/setup.html)
to set `GROQ_API_KEY`.

## Pilot a survey question

The two questions below share one conversation. The second asks the agent
to fix the problem it found in the first.

```r
library(LLMRagent)

cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
pilot <- agent(
  "Pilot", cfg,
  persona = "You design surveys. Explain wording problems in plain language.",
  budget = budget(max_calls = 2)
)

LLMR::llm_log_enable("pilot.jsonl")
pilot$chat("What is hard to answer about 'Is the bus service cheap and reliable?'")
pilot$chat("Split that item into two questions with the same response scale.")
pilot$transcript()
saveRDS(as_agent_run(pilot), "pilot.rds")
LLMR::llm_log_disable()
```

`$transcript()` returns a table with one row per message. To check how many
tokens the model used, call `pilot$usage()`.

The log includes messages and raw replies by default. Keep both files
private. [Keep a record of an agent study](https://asanaei.github.io/LLMRagent/articles/study-records.html)
shows how to read the log and inspect the saved run.

[Getting started](https://asanaei.github.io/LLMRagent/articles/getting-started.html)
covers memory and budgets. The [function reference](https://asanaei.github.io/LLMRagent/reference/)
lists the study designs and ways to inspect a run.
