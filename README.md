# Reading the Journal: LLM and Dictionary Sentiment Across Stock Market Regimes

**Full presentation slides:** [thesis_presentation.pdf](thesis_presentation.pdf)

Full R pipeline behind my MSc Finance thesis (Tilburg University, Data Science Applications track, August 2026), supervised by Prof. Lieven Baele.

**The question.** Do large language models capture the sentiment of financial news across market cycle regimes better than the standard finance dictionary, and does model size or prompt design drive any improvement?

**The design.** 11,817 Wall Street Journal articles (January 2016 to February 2024) are scored by seven sentiment measures: the Loughran-McDonald (LM) tone measure and six LLM configurations (Qwen3-32B and Qwen3-235B, each under three prompts). Daily average sentiment is then regressed on the market regime of the day, using the six regimes of Baele and Bekaert (2025): up, risk-on, and correction inside the bull phase, and down, crash, and recovery inside the bear phase. Two phases, six environments. The better measure is the one whose variation the regimes explain more of (R²) and whose coefficients separate the regimes more clearly.

## Main findings

| Finding | Evidence |
|---|---|
| LLMs separate regimes the dictionary does not | Bear-phase R² of 0.110 for the best LLM configuration against 0.016 for LM Tone, about 6.7 times as much. In the bull phase the joint F-test gives F = 1.85 (p = 0.157) for LM Tone and p < 0.001 for all six LLM configurations |
| Prompt design matters more than model size | The first-principles prompt (V3) has the highest bull-phase R² at both model sizes and in both specifications. The 235B model beats the 32B model only under V3, by 0.0012 |
| Crash pessimism outlasts the crash | Recovery sentiment is never above the normal bear-phase level. For two 235B configurations it is significantly below it (two-sided p = 0.031 and 0.044) |
| Coverage is negative on average in every regime | True for all seven measures. Risk-on, the strongest return regime (+1.57% per day), is statistically indistinguishable from the calm up regime in the main specification |

## What's in here

| File | What it is |
|---|---|
| `thesis_pipeline.R` | The full pipeline in one script. Runs top to bottom in nine stages |
| `prompts_extended.R` | Fuller versions of the three prompts, kept for reference. Not used for any thesis result and not part of the pipeline |
| `README.md` | This file |

The pipeline is written in short commented blocks under stage and section banners that name the thesis section they support.

| Stage | Thesis section | What it does |
|---|---|---|
| 1 Build the corpus | 4.1, 5.1 | Cleans the Factiva extract, applies the relevance filter and length gate, joins regimes, builds the same-day / next-day pool |
| 2 LM tone | 5.2.1 | Computes Loughran-McDonald tone for every article |
| 3 Prompts | 5.2.2 | The three prompt architectures: Expert (P1), Debate (P2), First-Principles V3 (P3) |
| 4 LLM scoring | 4.3, 5.2.2 | Scores every article on AWS Bedrock under all six configurations, retries failures, joins everything into the master file |
| 5 Descriptives | 4.2, 5.2.4 | Regime distribution, returns per regime, descriptive statistics table |
| 6 Regressions | 3, 6.1.1, App. A | The 42 regime regressions (7 measures x 3 samples x 2 specifications) |
| 7 Hypothesis tests | 6.1.2 to 6.1.5, App. A | Tests of H1 to H5, including the re-baselined difference tests |
| 8 Case studies | 6.2 | Regime-shaded sentiment figures for COVID-19, the reopening rally and the 2022 rate-hike cycle |
| 9 Appendix | App. B, App. C | NS code census and the article-level COVID-19 surprise-sentiment tables |

Data flow:

```
Factiva extract + regime file
        | Stage 1
   wsj_pool.csv                (11,817 articles, 23,580 pooled rows)
        | Stage 2  adds lm_tone
        | Stage 4  adds six LLM scores (Stage 3 supplies the prompts)
   wsj_master.csv
        | Stage 5 descriptives | 6 regressions | 7 tests | 8 figures | 9 appendix
```

## How the code supports each part of the thesis

### Stage 1: Corpus construction (Sections 4.1 and 5.1)

The funnel runs 25,406 raw articles → 20,559 after cleaning → 16,342 after the relevance filter → 13,281 after the length gate → 11,817 after the regime-day join and exact deduplication.

- **Relevance is decided by Factiva NS subject codes, not keywords.** Keyword matching fails on substring collisions ("war" sits inside "warranty" and "software") and misses market stories with non-financial vocabulary. NS codes are assigned by Dow Jones editors, so the filter selects on subject, never on sentiment.
- **The filter runs once, upstream, for every measure.** The dictionary scores anything containing dictionary words, while an LLM could quietly treat an article as irrelevant. Fixing the sample before scoring keeps all seven measures on identical input.
- **The length gate only selects articles. No text is truncated.** A 250-word floor drops stubs and a 99th-percentile ceiling drops long-form features. The scored text is always headline + subheadline + lead paragraph, whatever the body length.
- **Pooling and the lag.** Event day *t* collects articles printed on day *t* and on the next trading day, because next-day articles mostly report day-*t* events. A next-day article is dropped when the two days sit in different phases, which affects 10 of the 2,080 days.

### Stage 2: Dictionary benchmark (Section 5.2.1)

LM tone is net tone over matched sentiment words: (positive − negative) / (positive + negative), using the 2025 Loughran-McDonald Master Dictionary. Each article is scored once and the score is joined back to every pooled row. The script also prints the dictionary's composition, which is about 87% negative. That matters for reading the results: the word list was built from SEC 10-K filings, and it has far less vocabulary for good news than for bad.

### Stages 3 and 4: LLM sentiment (Section 5.2.2)

- **Three prompts, one measurement task.** All three share the scoring context, the relevance rule and the [−1, 1] scale. They differ in reasoning procedure. P1 assigns one expert persona. P2 has a sell-side analyst and a macro-quant strategist exchange one round of rebuttal. Both personas are written inside a single model call, which makes P2 a compressed, budget-feasible adaptation of multi-agent debate. P3 (V3) drops the persona, reasons from equity valuation, forbids a score of exactly 0.0, and records a separate "surprise" score for information the market had not already anticipated.
- **Scored prompts and extended prompts.** Stage 3 of the pipeline holds the exact text sent to the models, and every result in the thesis comes from it. `prompts_extended.R` holds fuller versions with more complete channel definitions, output notes and a longer V3 mandate. I added that detail for my own research, but it did not make it into the thesis data because all 11,817 articles had already been scored. The core rules are the same in both: every article is scored as relevant, V3 may never output 0.0, and the surprise layer is recorded separately.
- **The models score blind.** No prompt contains a date, a return or a regime label. The regime is only attached afterwards, in the regressions.
- **Built to survive 70,000 calls.** Temperature is 0 and replies are forced to JSON. Every scored article is appended to disk immediately, so an interrupted run resumes where it stopped. A malformed reply becomes an NA row instead of an error, and NA rows are retried at the end.
- **The API key is not in this repository.** Enter your own Bedrock key where Stage 4 says `ENTER_YOUR_OWN_API_KEY`.

### Stage 5: Descriptive statistics (Sections 4.2 and 5.2.4)

Counts are taken on event days, so pooling cannot inflate them: up 1,249 days (60%), correction 290, down 205, risk-on 157, recovery 93, crash 86. The 2022 rate-hike cycle supplies 47 of the 86 crash days and 65 of the 93 recovery days. The descriptive table reports P10 and P90 instead of min and max because every measure touches the scale bounds.

### Stage 6: Regressions (Sections 3 and 6.1.1, Appendix A)

Daily sentiment is regressed on regime dummies in three samples: pooled (baseline up), bull (baseline up) and bear (baseline down). The intercept is the baseline regime's mean sentiment and each coefficient is a deviation from it.

- **HC3 robust standard errors throughout.** The regimes differ strongly in volatility, so constant error variance across regime dummies is not a safe assumption.
- **Two specifications.** The main one averages same-day and next-day articles per event day. The robustness one uses same-day articles only (Appendix A). Every table is written twice, and files ending in `_same` are the appendix versions.

### Stage 7: Hypothesis tests (Sections 6.1.2 to 6.1.5)

| Hypothesis | Sample | Test | Result |
|---|---|---|---|
| H1a: crash below down | Bear | One-sided HC3 t-test | Supported for all seven measures |
| H1b: recovery above down | Bear | One-sided HC3 t-test | Not supported for any measure |
| H2a: bull sub-regimes jointly differ from up | Bull | HC3 joint F-test | LM Tone fails to reject (p = 0.157). All LLMs reject (p < 0.001) |
| H2b: crash deviation exceeds risk-on deviation | Pooled | Re-baselined HC3 t-test | Supported. LM Tone p = 0.044, LLM t-statistics from −7.64 to −10.27 |
| H3a: LM Tone flat on risk-on | Pooled | Two-sided HC3 t-test | Supported (p = 0.485) |
| H3b: LLMs positive on risk-on | Pooled | Two-sided HC3 t-test | Not supported. No LLM configuration shows a positive, significant risk-on coefficient |
| H4: larger model explains more | Bull | R² comparison | Not supported under Expert and Debate. Marginal under V3 |
| H5: V3 > Debate > Expert | Bull | R² comparison | V3 highest in every comparison. Debate and Expert not stably ordered |

- **Re-baselined difference tests.** Three results need two regime coefficients compared with each other instead of with the baseline: crash vs recovery, risk-on vs correction, crash vs risk-on. The regression is re-estimated with one of the two regimes as the omitted baseline, so the coefficient on the other regime is the difference itself, and its HC3 t-test is the test.
- **One-sided where the framework predicts a direction, two-sided where it predicts a null.**
- **R² comparison for H4 and H5.** Each LLM configuration produces its own dependent variable. Likelihood-based model comparison tests need a shared dependent variable, so they do not apply. The R² gaps are read as descriptive evidence.

Output file names `table_62`, `table_63` and `table_64` hold the difference tests reported in Sections 6.1.2, 6.1.3 and 6.1.4.

### Stage 8: Case studies (Section 6.2)

Each figure plots a centered rolling mean of daily 235B V3 sentiment over a background shaded by the modal regime of the day, with opacity scaled by that regime's smoothed probability. The script also splits every regime spell into its first day and later days. In 2022, crash spells open at −0.270 and deepen to −0.319 on later days, while recovery spells show no first-day improvement (−0.257 against −0.256). Tone builds as a spell persists.

### Stage 9: Appendix (Appendices B and C)

Appendix B counts the primary qualifying NS code of each retained article (55 codes across six classes). Appendix C lists the 75 articles within three days of the six regime switches of February and March 2020 and compares primary with surprise sentiment. The mean gap stays within 0.03 at every transition, so the tone on switch days reflects new information.

## Results at a glance

Bull-phase R² by configuration (main specification, the basis for H4 and H5):

| | Expert (P1) | Debate (P2) | V3 (P3) |
|---|---|---|---|
| Qwen3-32B | 0.0267 | 0.0282 | 0.0320 |
| Qwen3-235B | 0.0230 | 0.0179 | 0.0332 |
| LM Tone | 0.0022 | | |

Crash coefficient relative to the down baseline (bear sample, main specification):

| Measure | Crash coefficient | One-sided p | R² |
|---|---|---|---|
| LM Tone | −0.0684 | 0.0053 | 0.0164 |
| 32B V3 | −0.0432 | < 0.0001 | 0.0962 |
| 235B V3 | −0.1133 | < 0.0001 | 0.1103 |

## Methods and packages

- Data handling: `dplyr`, `tidyr`, `stringr`, `readr`, `readxl`, `lubridate`, `arrow`
- Dictionary scoring: `tidytext`
- LLM scoring: `httr2`, `jsonlite` against the AWS Bedrock chat completions endpoint (Qwen3-32B, Qwen3-235B)
- Estimation and inference: `stats::lm`, `sandwich` (HC3), `lmtest`, `car::linearHypothesis`
- Tables and figures: `modelsummary`, `ggplot2`, `zoo`

## Data availability

No data is included.

- **WSJ articles** come from Factiva and are licensed by Dow Jones. They cannot be redistributed.
- **Regime classifications** come from the Baele and Bekaert (2025) *Stock Market Cycles* working paper.
- **The LM dictionary** is available from the Loughran-McDonald Master Dictionary page at the University of Notre Dame.

With access to those three inputs, the scripts rebuild the tables and figures reported in the thesis. The LLM scores themselves require re-running the Bedrock calls in Stage 4.

## Running it

1. Place the three input files in the working directory set by `setwd()` near the top of `thesis_pipeline.R`.
2. In Stage 4, enter your own AWS Bedrock API key. A first full run makes about 70,900 API calls. Scoring is checkpointed, so an interrupted run resumes where it stopped.
3. Run the script top to bottom.

To rebuild the tables and figures from scores that already exist, set `RUN_LLM_SCORING <- FALSE` in Stage 4. The script then skips the API calls and reuses the six `bedrock_*.csv` files in the working directory.

## Notes

The working files behind the thesis were consolidated into one pipeline script and reformatted for readability. Estimation logic is unchanged: Stage 2 and Stages 5 to 9 were re-run on the final thesis dataset and reproduce the reported figures.

AI tools assisted with programming, debugging and code cleanup, as disclosed in the technology statement of the thesis. The research design, the choice of methods and the interpretation of results are my own.
