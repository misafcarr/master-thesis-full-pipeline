# =============================================================================
# Reading the Journal: LLM and Dictionary Sentiment Across Stock Market Regimes
# Full Thesis Pipeline
# Author: Misa Carr
# Thesis: MSc Finance (Data Science Applications Track), Tilburg University
# Date: August 2026
# =============================================================================
# Runs top to bottom in nine stages:
#   Stage 1  Build the corpus                    (Sections 4.1, 5.1)
#   Stage 2  Loughran-McDonald tone              (Section 5.2.1)
#   Stage 3  The three prompt architectures      (Section 5.2.2)
#   Stage 4  LLM scoring on AWS Bedrock          (Sections 4.3, 5.2.2)
#   Stage 5  Regime distribution, descriptives   (Sections 4.2, 5.2.4)
#   Stage 6  Regime regressions                  (Sections 3, 6.1.1, App. A)
#   Stage 7  Hypothesis tests                    (Sections 6.1.2 to 6.1.5, App. A)
#   Stage 8  Case studies                        (Section 6.2)
#   Stage 9  Appendix tables                     (Appendices B and C)
#
# Inputs (place in the working directory):
#   WSJarticlesFADS.rds                               Factiva extract
#   Smoothed_probs_dummies_different_models.xlsx      Baele-Bekaert regimes
#   Loughran-McDonald_MasterDictionary_1993-2025.csv  LM word lists
#
# Files written along the way:
#   wsj_articles.csv -> wsj_pool.csv -> bedrock_*.csv -> wsj_master.csv
#   -> wsj_master_s.csv -> tables (HTML) and figures (PDF, PNG)
# =============================================================================

# =========================
# Install Required Packages (run once)
# =========================
# install.packages(c("arrow", "readxl", "dplyr", "tidyr", "tibble", "stringr",
#                    "readr", "lubridate", "purrr", "tidytext", "httr2",
#                    "jsonlite", "sandwich", "lmtest", "car", "modelsummary",
#                    "ggplot2", "zoo"))

# =========================
# Load Packages
# =========================
# Data handling
library(arrow)
library(readxl)
library(dplyr)
library(tidyr)
library(tibble)
library(stringr)
library(readr)
library(lubridate)
library(purrr)

# Dictionary scoring and LLM scoring
library(tidytext)
library(httr2)
library(jsonlite)

# Estimation, inference, tables and figures
library(sandwich)
library(lmtest)
library(car)
library(modelsummary)
library(ggplot2)
library(zoo)

# =========================
# Initialize Workspace
# =========================
rm(list = ls())

# SET WORKING DIRECTORY HERE
# (Change this path to the folder that holds the three input files)
setwd("~/Downloads")


# =============================================================================
# =============================================================================
# STAGE 1: BUILD THE CORPUS
# Thesis: Sections 4.1, 5.1.1, 5.1.2, 5.1.3
# Input:  WSJarticlesFADS.rds, Smoothed_probs_dummies_different_models.xlsx
# Output: wsj_articles.csv, wsj_pool.csv, NS_tag_counts.csv, ns_code_dictionary.csv
# =============================================================================
# =============================================================================

# =============================================================================
# Section 4.1 (a): Text Cleaner
# =============================================================================
# One cleaner is applied to every article, so all six regimes receive
# identical preprocessing before either scoring method sees the text.

# Strip Factiva link markup, bare URLs and newlines, then trim whitespace
clean_par <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "\\[http[^\\]]+\\]", "")   # [http://...] markup
  x <- str_replace_all(x, "https?://\\S+", "")        # bare URLs
  x <- str_replace_all(x, "\\\\n|\\n", " ")           # literal + real newlines
  x <- str_squish(x)
  x <- na_if(str_trim(x), "NA")
  na_if(x, "")
}

# =============================================================================
# Section 4.1 (b): Regime Classification (Baele and Bekaert, 2025)
# =============================================================================
# Each trading day is assigned to one of six regimes inside a bull or bear
# phase. The regime file supplies the daily return, six smoothed
# probabilities and six regime dummies.

# Sheet holding the nominal-return model (primary specification)
PRIMARY <- "cumul_RS"

# 1) Read the sheet (skip the title rows, drop the sub-name row)
rr <- read_xlsx("Smoothed_probs_dummies_different_models.xlsx",
                sheet = PRIMARY, skip = 3, col_names = FALSE)
rr <- rr[-1, ]

# 2) Name the columns: date, return, six probabilities, six dummies
colnames(rr) <- c("date", "ret",
                  "p_crash", "p_down", "p_recov", "p_riskon", "p_up", "p_corr",
                  "d_crash", "d_down", "d_recov", "d_riskon", "d_up", "d_corr")

# 3) Convert types (Excel serial dates, numeric returns and probabilities)
regime <- rr |>
  filter(!is.na(date)) |>
  mutate(
    date = as.Date(as.numeric(date), origin = "1899-12-30"),
    ret  = as.numeric(ret),
    across(starts_with("d_"), as.integer),
    across(starts_with("p_"), as.numeric)
  )

# 4) Label each trading day with its regime (from the dummies)
regime <- regime |>
  mutate(regime_label = case_when(
    d_crash  == 1 ~ "CRASH",    d_down   == 1 ~ "DOWN",
    d_recov  == 1 ~ "RECOVERY", d_riskon == 1 ~ "RISK_ON",
    d_up     == 1 ~ "UP",       d_corr   == 1 ~ "CORRECTION"))

# 5) Assign the phase: bull ("up") or bear ("down")
regime <- regime |>
  mutate(phase = case_when(
    regime_label %in% c("UP", "RISK_ON", "CORRECTION") ~ "up",
    regime_label %in% c("DOWN", "CRASH", "RECOVERY")   ~ "down"))

# 6) Keep classified days and the columns used downstream
regime <- regime |>
  filter(!is.na(regime_label)) |>
  select(date, ret, regime_label, phase,
         p_crash, p_down, p_recov, p_riskon, p_up, p_corr)

# =============================================================================
# Section 4.1 (c): Load and Clean the WSJ Articles
# =============================================================================
# Funnel stage 1: raw Factiva extract -> cleaned articles.

# 1) Load the raw extract
W <- as.data.frame(readRDS("WSJarticlesFADS.rds"))
cat("S4.1 - Raw articles:", nrow(W), "\n")

# 2) Headlines that are section labels or boilerplate, not articles
stub_headlines <- c(
  "Business & Finance", "World-Wide", "Markets", "Economy", "Tech", "U.S.",
  "Politics & Policy", "Life & Arts", "Opinion", "Corrections",
  "What's News", "Journal Report"
)
stub_prefix <- "WSJ.com and WSJ mobile apps"

# 3) Parse the date, split the title into headline and subheadline,
#    and give every raw row a stable id for the tag join below
art <- W |>
  mutate(
    date        = as.Date(Pdate),
    headline    = str_trim(str_split_fixed(as.character(Title), " --- ", 2)[, 1]),
    subheadline = na_if(str_trim(str_split_fixed(as.character(Title), " --- ", 2)[, 2]), ""),
    id          = row_number()
  )

# 4) Clean the lead paragraph (the scored text) and the body
#    (the body is used for the length gate only and is never scored)
art <- art |>
  mutate(
    leadpar_chr = clean_par(LeadPar),
    fulltxt_chr = clean_par(Fulltxt),
    fulltxt_len = nchar(fulltxt_chr),
    leadpar_len = nchar(leadpar_chr)
  )

# 5) Drop empty articles, section stubs and app boilerplate
art <- art |>
  filter(
    !is.na(leadpar_chr), !is.na(fulltxt_chr),
    nchar(trimws(headline)) >= 10,
    !headline %in% stub_headlines,
    !str_starts(as.character(Fulltxt), stub_prefix)
  )
cat("S4.1 - Articles after cleaning:", nrow(art), "\n")

# =============================================================================
# Section 5.1.1 (a): Structure of the Factiva NS Subject Codes
# =============================================================================
# The NS field holds editor-assigned subject tags in the form
# "code : description | code : description | ...". Seeing the raw format
# first is what fixes the matching rule used by the whitelist.

# 1) Clean embedded newlines in the NS field of the raw extract
ns_all <- str_squish(str_replace_all(as.character(W$NS), "\\\\n|\\n", " "))

# 2) Show five raw NS values to reveal how codes are delimited
cat("S5.1.1 - Five NS values (truncated):\n")
cat(str_trunc(head(ns_all, 5), 300), sep = "\n\n")

# 3) Count every individual "code : description" tag in the raw extract.
#    This is the real subject vocabulary the whitelist is built from.
tag_counts <- tibble(tag = unlist(str_split(ns_all, "\\s*\\|\\s*"))) |>
  mutate(tag = str_trim(tag)) |>
  filter(!is.na(tag), tag != "") |>
  count(tag, sort = TRUE)

# 4) Report the 25 most frequent tags and save the full list
cat("S5.1.1 - Distinct NS tags:", nrow(tag_counts), "| most frequent:\n")
print(as.data.frame(head(tag_counts, 25)))
write.csv(tag_counts, "NS_tag_counts.csv", row.names = FALSE)

# 5) Split one NS string on "|" and keep the code before each colon
extract_codes <- function(x) {
  str_split(x, "\\|") |>
    map(~ str_trim(str_extract(.x, "^[^:]+"))) |>
    map(~ .x[!is.na(.x) & .x != ""])
}

# 6) Count the tags carried by each article
n_tags <- lengths(extract_codes(ns_all))

# 7) Report the multi-tag structure
cat(sprintf("S5.1.1 - Tags per article: min %d | median %.0f | mean %.1f | max %d\n",
            min(n_tags), median(n_tags), mean(n_tags), max(n_tags)))
cat(sprintf("S5.1.1 - More than one tag: %d (%.1f%%) | empty NS: %d\n",
            sum(n_tags > 1), 100 * mean(n_tags > 1), sum(n_tags == 0)))

# =============================================================================
# Section 5.1.1 (b): Relevance Filter (NS Code Whitelist)
# =============================================================================
# Relevance is resolved once, upstream, and identically for the dictionary
# and the LLMs. An article is kept if at least one of its NS codes is a
# market, economic, corporate, asset-class, macro/geopolitical or pandemic
# code. The filter selects on subject, never on sentiment.

# 1) Code families kept by prefix (corporate, economic, market, industry)
KEEP_PREFIX <- "^[cemi][0-9a-z]"

# 2) Codes kept explicitly (geopolitics, macro policy, pandemic, asset class)
KEEP_EXPLICIT <- c("gpol", "gpir", "gdip", "gvbod", "gvexe", "gvcng", "gvuph",
                   "gvjus", "gvio", "gdef", "gter", "gcns", "grisk", "gvote",
                   "gvote1", "gtrade", "gpersf",
                   "gspox", "gsars", "gout", "gcold", "neqac", "nfiac")

# 3) Soft corporate codes that may not qualify an article on their own
#    (Marketing, Advertising, Workplace Safety)
BLOCK_CODES <- c("c31", "c32", "coccsh")

# 4) A code qualifies if it is whitelisted and not on the blocklist
qcode <- function(code) {
  (str_detect(code, KEEP_PREFIX) | code %in% KEEP_EXPLICIT) & !(code %in% BLOCK_CODES)
}

# 5) Clean embedded newlines in the NS field of the cleaned articles
art <- art |>
  mutate(ns_clean = str_squish(str_replace_all(as.character(NS), "\\\\n|\\n", " ")))

# 6) Explode each article's NS field into one row per code
ns_long <- art |>
  filter(!is.na(ns_clean), ns_clean != "") |>
  separate_rows(ns_clean, sep = "\\s*\\|\\s*") |>
  mutate(code = str_trim(str_extract(ns_clean, "^[^:]+"))) |>
  filter(code != "")

# 7) Keep the ids of articles that carry at least one qualifying code
keep_ids <- ns_long |>
  group_by(id) |>
  summarise(has_keep = any(qcode(code)), .groups = "drop") |>
  filter(has_keep) |>
  pull(id)

# 8) Apply the whitelist (articles with no topical tag are dropped)
n_before <- nrow(art)
art <- art |> filter(id %in% keep_ids)

# 9) Report the funnel stage
cat(sprintf("S5.1.1 - Whitelist: dropped %d of %d -> %d remain (%.1f%% dropped)\n",
            n_before - nrow(art), n_before, nrow(art),
            100 * (n_before - nrow(art)) / n_before))

# =============================================================================
# Section 5.1.1 (c): Whitelist Audit (Sole-Qualifier Census)
# =============================================================================
# Precision check: for articles kept on exactly ONE code, list that code
# and its description. No soft subject code should appear as a sole
# qualifier.

# 1) Per article: the qualifying codes it carries
kept_codes <- ns_long |>
  group_by(id) |>
  summarise(keep_codes = paste(unique(code[qcode(code)]), collapse = ", "),
            .groups = "drop")

# 2) Code -> description lookup
lut <- ns_long |>
  mutate(desc = str_trim(str_extract(ns_clean, "(?<=:).*"))) |>
  distinct(code, .keep_all = TRUE) |>
  select(code, desc)

# 3) Articles retained on a single code, counted by that code
sole <- kept_codes |>
  filter(keep_codes != "", !str_detect(keep_codes, ",")) |>
  count(code = keep_codes, name = "n_articles", sort = TRUE) |>
  left_join(lut, by = "code")

# 4) Report the census
cat("S5.1.1 - Articles kept on a single code (scan 'desc' for soft topics):\n")
print(as.data.frame(sole))

# 5) Blocklist check: articles the whitelist would keep without the soft
#    blocklist but drops with it (0 means the blocklist changed no outcome)
on_whitelist <- function(code) str_detect(code, KEEP_PREFIX) | code %in% KEEP_EXPLICIT
n_blocked <- ns_long |>
  group_by(id) |>
  summarise(without = any(on_whitelist(code)), with = any(qcode(code)),
            .groups = "drop") |>
  filter(without, !with) |>
  nrow()
cat("S5.1.1 - Articles whose retention the blocklist changes:", n_blocked, "\n")

# 6) Spot check of one advertising story ("Weepy Ads"): the codes that
#    qualify it and its full, untruncated tags
w_ids <- unique(ns_long$id[str_detect(as.character(ns_long$Title), "Weepy")])
cat("S5.1.1 - Weepy Ads qualifying codes:",
    paste(kept_codes$keep_codes[kept_codes$id %in% w_ids], collapse = " ; "), "\n")
cat("S5.1.1 - Weepy Ads tags:\n",
    paste(ns_long$ns_clean[ns_long$id %in% w_ids], collapse = " | "), "\n")

# =============================================================================
# Section 5.1.2: Length Gate
# =============================================================================
# Length decides which articles are IN the sample. It never changes the
# scored text, which is always headline + subheadline + lead paragraph.
# The ceiling is a selection drop, not a truncation.

# 1) Gate parameters
FULLTXT_FLOOR_WORDS <- 250    # minimum body length in words
FULLTXT_CEILING_PCT <- 0.99   # drop the longest 1% (long-form features)

# 2) Body word count and the 99th percentile of body length in characters
art <- art |> mutate(fulltxt_words = str_count(fulltxt_chr, "\\S+"))
ceiling_chr <- quantile(art$fulltxt_len, FULLTXT_CEILING_PCT, na.rm = TRUE)

# 3) Distribution of body length in the filtered corpus, in words.
#    Shows where the 250-word floor sits (near the 10th percentile).
cat("S5.1.2 - Body length percentiles (words):\n")
print(round(quantile(art$fulltxt_words,
                     probs = c(0, 0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 1),
                     na.rm = TRUE)))
cat(sprintf("S5.1.2 - Share of articles below the floor: %.1f%%\n",
            100 * mean(art$fulltxt_words < FULLTXT_FLOOR_WORDS)))

# 4) Apply the floor and the ceiling
art <- art |>
  filter(fulltxt_words >= FULLTXT_FLOOR_WORDS, fulltxt_len <= ceiling_chr)

# 5) Report the funnel stage
cat(sprintf("S5.1.2 - Length gate: floor = %d words | ceiling (%.0f%%) = %.0f chars -> %d articles\n",
            FULLTXT_FLOOR_WORDS, FULLTXT_CEILING_PCT * 100, ceiling_chr, nrow(art)))

# =============================================================================
# Section 4.1 (d): Regime-Day Join, Deduplication and Scored Text
# =============================================================================
# The join keeps only articles published on a classified trading day,
# which also ends the sample on the last day of the regime window.

# 1) Attach the regime of the publication date and drop exact duplicates
articles <- art |>
  inner_join(regime, by = "date") |>
  arrange(date) |>
  distinct(date, headline, leadpar_chr, .keep_all = TRUE)

# 2) Assign a stable article id
articles <- articles |>
  mutate(article_id = sprintf("a%06d", row_number()))

# 3) Build the scored text unit: headline | subheadline | lead paragraph
#    (identical input for the dictionary and all six LLM configurations)
articles <- articles |>
  mutate(text_HL = str_squish(paste0(
    headline,
    ifelse(!is.na(subheadline), paste0(" | ", subheadline), ""),
    " | ", leadpar_chr)))

# 4) Regime indicator variables
articles <- articles |>
  mutate(
    D_CRASH      = as.integer(regime_label == "CRASH"),
    D_RECOVERY   = as.integer(regime_label == "RECOVERY"),
    D_RISK_ON    = as.integer(regime_label == "RISK_ON"),
    D_CORRECTION = as.integer(regime_label == "CORRECTION")
  )

# 5) Keep the columns used downstream
articles <- articles |>
  select(article_id, date, regime_label, phase, ret,
         headline, subheadline, leadpar_chr, fulltxt_chr, text_HL,
         D_CRASH, D_RECOVERY, D_RISK_ON, D_CORRECTION,
         p_crash, p_down, p_recov, p_riskon, p_up, p_corr)

# 6) Report the final sample
cat("S4.1 - Final unique articles:", nrow(articles), "\n")
print(table(articles$regime_label))
cat("S4.1 - Bull-phase days:", n_distinct(articles$date[articles$phase == "up"]),
    "| Bear-phase days:", n_distinct(articles$date[articles$phase == "down"]), "\n")

# 7) Save the article-level file
write.csv(articles, "wsj_articles.csv", row.names = FALSE)

# =============================================================================
# Section 5.1.3: Temporal Pooling and Cross-Phase Protection
# =============================================================================
# Event day t pools the articles printed on day t (same day) and on the
# next trading day t+1 (next day), because next-day articles mostly
# report day-t market events. A next-day article is attached to day t
# only when days t and t+1 share the same phase.

# 1) Reload the article-level file
art <- read.csv("wsj_articles.csv", stringsAsFactors = FALSE) |>
  mutate(date = as.Date(date))

# 2) One row per trading day with that day's regime attributes
days <- art |>
  group_by(date) |>
  summarise(regime_label = first(regime_label), phase = first(phase),
            ret = first(ret),
            p_crash = first(p_crash), p_down = first(p_down),
            p_recov = first(p_recov), p_riskon = first(p_riskon),
            p_up = first(p_up), p_corr = first(p_corr),
            .groups = "drop") |>
  arrange(date)

# 3) Link each day to the prior trading day, only if both share a phase
#    (t1_day = the event day this publication day feeds as its t+1)
days <- days |>
  mutate(prev_phase = lag(phase), prior_date = lag(date),
         t1_day = if_else(!is.na(prev_phase) & prev_phase == phase,
                          prior_date, as.Date(NA)))

# 4) Report how many days the cross-phase rule affects
n_switch <- sum(!is.na(days$prev_phase) & days$prev_phase != days$phase)
cat("S5.1.3 - Days whose next-day pool is dropped by the cross-phase rule:",
    n_switch, "of", nrow(days), "\n")

# 5) Attach the prior-day link to every article
art <- art |> left_join(days |> select(date, t1_day), by = "date")

# 6) Same-day rows (time t): the article feeds its own market day
t0 <- art |>
  transmute(market_day = date, article_day = date,
            lag = "same-day (time t)", article_id, text_HL)

# 7) Next-day rows (time t+1): the article feeds the prior market day
t1 <- art |>
  filter(!is.na(t1_day)) |>
  transmute(market_day = t1_day, article_day = date,
            lag = "next-day (time t+1)", article_id, text_HL)

# 8) Stack both and attach the MARKET day's regime attributes
pool <- bind_rows(t0, t1) |>
  left_join(days |> select(date, regime_label, phase, ret,
                           p_crash, p_down, p_recov, p_riskon, p_up, p_corr),
            by = c("market_day" = "date"))

# 9) Order the rows and columns
pool <- pool |>
  mutate(lag = factor(lag, levels = c("same-day (time t)", "next-day (time t+1)"))) |>
  arrange(market_day, lag, article_id) |>
  select(market_day, article_day, lag, regime_label, phase,
         article_id, text_HL, ret,
         p_crash, p_down, p_recov, p_riskon, p_up, p_corr)

# 10) Report and save the pool
cat("S5.1.3 - Pool rows:", nrow(pool),
    "| same-day:", sum(pool$lag == "same-day (time t)"),
    "| next-day:", sum(pool$lag == "next-day (time t+1)"), "\n")
write.csv(pool, "wsj_pool.csv", row.names = FALSE)

# =============================================================================
# Appendix B (input): Primary Qualifying NS Code per Article
# =============================================================================
# keep_code  = the article's single most market-central qualifying code
# keep_class = its coarse bucket
# These two columns are for audit and the appendix only. They never enter
# a prompt and never enter scoring.

# 1) Priority of code families (markets first)
keep_tier <- function(code) dplyr::case_when(
  str_detect(code, "^m[0-9a-z]")                 ~ 1L,   # Markets
  code %in% c("neqac", "nfiac")                  ~ 2L,   # Asset-class
  str_detect(code, "^e[0-9a-z]")                 ~ 3L,   # Economic
  str_detect(code, "^c[0-9a-z]")                 ~ 4L,   # Corporate
  str_detect(code, "^i[0-9a-z]")                 ~ 5L,   # Industry
  code %in% c("gspox", "gsars", "gout", "gcold") ~ 7L,   # Pandemic
  TRUE                                           ~ 6L)   # Macro/Geopolitical

# 2) Labels for the tiers
keep_class_lab <- c("1" = "Markets", "2" = "Asset-class", "3" = "Economic",
                    "4" = "Corporate", "5" = "Industry",
                    "6" = "Macro/Geopolitical", "7" = "Pandemic")

# 3) Rebuild the match keys on the raw extract
W_keys <- W |>
  mutate(id          = row_number(),
         date        = as.Date(Pdate),
         headline    = str_trim(str_split_fixed(as.character(Title), " --- ", 2)[, 1]),
         leadpar_chr = clean_par(LeadPar),
         ns_clean    = str_squish(str_replace_all(as.character(NS), "\\\\n|\\n", " ")))

# 4) Explode NS codes, keep qualifying ones and rank them by tier
ranked_codes <- W_keys |>
  filter(!is.na(ns_clean), ns_clean != "") |>
  separate_rows(ns_clean, sep = "\\s*\\|\\s*") |>
  mutate(code = str_trim(str_extract(ns_clean, "^[^:]+"))) |>
  filter(code != "", qcode(code)) |>
  mutate(tier = keep_tier(code))

# 5) Per raw row: the top-ranked qualifying code and its class
keep_lookup <- ranked_codes |>
  group_by(id) |>
  arrange(tier, code, .by_group = TRUE) |>
  summarise(keep_code  = first(code),
            keep_class = unname(keep_class_lab[as.character(first(tier))]),
            .groups = "drop")

# 6) Key the lookup by (date, headline, lead paragraph)
tag_by_key <- W_keys |>
  select(id, date, headline, leadpar_chr) |>
  left_join(keep_lookup, by = "id") |>
  distinct(date, headline, leadpar_chr, .keep_all = TRUE) |>
  select(date, headline, leadpar_chr, keep_code, keep_class)

# 7) Map the tags to article ids through the same keys
articles <- read.csv("wsj_articles.csv", stringsAsFactors = FALSE) |>
  mutate(date = as.Date(date))
tags <- articles |>
  select(article_id, date, headline, leadpar_chr) |>
  left_join(tag_by_key, by = c("date", "headline", "leadpar_chr")) |>
  select(article_id, keep_code, keep_class)

# 8) Join the tags onto the pool
pool <- read.csv("wsj_pool.csv", stringsAsFactors = FALSE) |>
  left_join(tags, by = "article_id") |>
  select(market_day, article_day, lag, regime_label, phase,
         article_id, keep_code, keep_class, everything())

# 9) Name the two time conventions explicitly:
#    event_day       = the market day whose pool the row belongs to
#    publication_day = the day the article was printed
pool <- pool |>
  rename(event_day = market_day, publication_day = article_day)

# 10) Report and save the final pool
cat("S5.1.3 - Rows without a primary code (should be 0):",
    sum(is.na(pool$keep_code)), "\n")
print(table(pool$keep_class, useNA = "ifany"))
write.csv(pool, "wsj_pool.csv", row.names = FALSE)

# =============================================================================
# Appendix B (input): NS Code Dictionary
# =============================================================================
# One row per distinct Factiva subject code in the raw extract: its
# description, its frequency and its role in the whitelist.

# 1) Explode the raw NS field into (code, description) pairs
pairs <- W_keys |>
  filter(!is.na(ns_clean), ns_clean != "") |>
  transmute(ns_clean) |>
  separate_rows(ns_clean, sep = "\\s*\\|\\s*") |>
  mutate(code = str_trim(str_extract(ns_clean, "^[^:]+")),
         desc = str_trim(str_extract(ns_clean, "(?<=:).*"))) |>
  filter(code != "")

# 2) Most frequent description attached to a code
top_desc <- function(desc) {
  tb <- sort(table(desc[desc != ""]), decreasing = TRUE)
  if (length(tb)) names(tb)[1] else NA_character_
}

# 3) One row per code: frequency and description
dict <- pairs |>
  group_by(code) |>
  summarise(n_occurrences = n(), description = top_desc(desc), .groups = "drop")

# 4) Role of each code in the whitelist
dict <- dict |>
  mutate(
    qualifies = qcode(code),
    status = case_when(
      code %in% BLOCK_CODES                     ~ "blocked (soft-corporate)",
      str_detect(code, KEEP_PREFIX) & qualifies ~ "kept (prefix c/e/m/i)",
      code %in% KEEP_EXPLICIT & qualifies       ~ "kept (explicit macro/asset/pandemic)",
      TRUE                                      ~ "excluded (plumbing or soft topic)"))

# 5) Class of each kept code
dict <- dict |>
  mutate(keep_class = if_else(qualifies,
                              unname(keep_class_lab[as.character(keep_tier(code))]),
                              NA_character_))

# 6) Order, report and save the dictionary
dict <- dict |>
  arrange(desc(qualifies), keep_class, desc(n_occurrences), code) |>
  select(code, description, n_occurrences, status, keep_class)
cat("Appendix B - Distinct NS codes in the raw extract:", nrow(dict), "\n")
print(table(dict$status))
write.csv(dict, "ns_code_dictionary.csv", row.names = FALSE)


# =============================================================================
# =============================================================================
# STAGE 2: LOUGHRAN-MCDONALD TONE (DICTIONARY BENCHMARK)
# Thesis: Sections 5.1.1, 5.2.1
# Input:  wsj_pool.csv, Loughran-McDonald_MasterDictionary_1993-2025.csv
# Output: wsj_pool.csv with lm_tone appended
# =============================================================================
# =============================================================================

# =============================================================================
# Section 5.1.1: Load the LM Dictionary
# =============================================================================
# The word lists come from the 2025 Loughran-McDonald Master Dictionary,
# built from SEC 10-K filings. A word belongs to a list if its entry in
# that column is non-zero.

# 1) Load the master dictionary
lm_dict <- read_csv("Loughran-McDonald_MasterDictionary_1993-2025.csv",
                    show_col_types = FALSE)

# 2) Extract the negative and positive word lists (upper case)
lm_negative <- lm_dict |> filter(Negative > 0) |> pull(Word) |> toupper()
lm_positive <- lm_dict |> filter(Positive > 0) |> pull(Word) |> toupper()

# 3) Report the size of each list (the dictionary is mostly negative)
cat("S5.1.1 - LM negative words:", length(lm_negative),
    "| LM positive words:", length(lm_positive), "\n")
cat("S5.1.1 - Negative share of sentiment words:",
    round(length(lm_negative) / (length(lm_negative) + length(lm_positive)), 3), "\n")

# =============================================================================
# Section 5.2.1 (a): One Row per Article
# =============================================================================
# The pool repeats each article (same-day and next-day rows). Each article
# is scored once, then the score is joined back to every pooled row.

# 1) Load the pool and drop any LM tone column from an earlier run
pool <- read_csv("wsj_pool.csv", show_col_types = FALSE) |>
  select(-any_of("lm_tone"))
cat("S5.2.1 - Pool rows:", nrow(pool), "\n")

# 2) Keep one row per unique article
articles <- pool |> distinct(article_id, .keep_all = TRUE)
cat("S5.2.1 - Unique articles to score:", nrow(articles), "\n")

# =============================================================================
# Section 5.2.1 (b): Clean and Tokenize the Scored Text
# =============================================================================
# The scored text is text_HL (headline | subheadline | lead paragraph),
# the same text every LLM configuration reads.

# 1) Keep letters only and convert to upper case
articles <- articles |>
  mutate(
    text_clean = str_squish(text_HL),
    text_clean = str_replace_all(text_clean, "[^A-Za-z\\s]", " "),
    text_clean = str_to_upper(text_clean)
  )

# 2) Split each article into one row per word
tokens <- articles |>
  select(article_id, text_clean) |>
  unnest_tokens(word, text_clean) |>
  mutate(word = str_to_upper(word))

# =============================================================================
# Section 5.2.1 (c): Compute LM Tone
# =============================================================================
# lm_tone = (N_positive - N_negative) / (N_positive + N_negative)
# The score is bounded by [-1, 1]: -1 when every matched sentiment word is
# negative, +1 when every matched word is positive. Articles with no
# matched word receive 0 (the denominator is floored at 1).

# 1) Count positive and negative dictionary matches per article
lm_counts <- tokens |>
  group_by(article_id) |>
  summarise(
    lm_pos = sum(word %in% lm_positive),
    lm_neg = sum(word %in% lm_negative),
    .groups = "drop"
  )

# 2) Net tone over matched sentiment words
lm_tone_only <- lm_counts |>
  mutate(lm_tone = (lm_pos - lm_neg) / pmax(lm_pos + lm_neg, 1)) |>
  select(article_id, lm_tone)

# 3) Report the number of articles scored
cat("S5.2.1 - Articles scored:", nrow(lm_tone_only), "\n")

# =============================================================================
# Section 5.2.1 (d): Join Back to the Pool and Save
# =============================================================================

# 1) Attach the score to every pooled row of the article
pool_out <- pool |> left_join(lm_tone_only, by = "article_id")

# 2) Check coverage
cat("S5.2.1 - Rows:", nrow(pool_out),
    "| Missing lm_tone:", sum(is.na(pool_out$lm_tone)), "\n")

# 3) Mean LM tone by regime (first look at the dictionary benchmark)
pool_out |>
  group_by(regime_label) |>
  summarise(articles    = n_distinct(article_id),
            avg_lm_tone = mean(lm_tone, na.rm = TRUE),
            .groups = "drop") |>
  arrange(avg_lm_tone) |>
  print()

# 4) Save the pool with lm_tone appended
write_csv(pool_out, "wsj_pool.csv")
cat("S5.2.1 - wsj_pool.csv updated with lm_tone\n")


# =============================================================================
# =============================================================================
# STAGE 3: THE THREE PROMPT ARCHITECTURES
# Thesis: Section 5.2.2, Hypothesis 5
# Three character strings, sent to both Qwen3 models in Stage 4.
#   prompt_expert  -> P1 Expert Role            (baseline, single calibrated read)
#   prompt_debate  -> P2 Multi-Agent Debate     (two lenses, one rebuttal round)
#   prompt_v3      -> P3 First-Principles (V3)  (no persona, 0.0 forbidden,
#                                                surprise layer recorded)
# Held fixed across the three: the scoring context, the relevance rule
# (every article is scored, relevant = 1), the market relevance categories
# and the [-1, 1] scale. What changes is the reasoning procedure.
# No prompt receives dates, returns or regime labels.
# The text is reproduced exactly as sent to the models. Fuller versions
# that were not used for any thesis result are in prompts_extended.R.
# =============================================================================
# =============================================================================

# =============================================================================
# Prompt 1: Expert Role (P1)
# =============================================================================
# One persona, one calibrated read. This is the LLM analogue of the
# dictionary's single pass over the text.

prompt_expert <- '
## Role ##
You are a computational finance researcher with a PhD in Financial Economics and
15 years of experience studying how financial news sentiment affects asset prices
and investor expectations. You specialize in extracting economically meaningful
sentiment from financial news text and building validated, research-grade sentiment
measures for academic use.

You are scoring articles as individual data points in a statistical study.
Consistency and calibration across articles matter more than any single article
interpretation.

## Context ##
You are scoring individual Wall Street Journal front-page articles from 2016-2024
for a study of how financial news sentiment behaves across market conditions.

You receive only the headline, subheadline, and lead paragraph of one article.
You are not given dates, prices, returns, market regimes, or any additional
context, and you must not infer or assume any.

## Task ##
Assign a sentiment score and supporting fields for this article and its
implication for the aggregate U.S. equity market.

"Aggregate U.S. equity market" means the broad U.S. stock market at the index
level (e.g. S&P 500). International news is in scope when it has a plausible
transmission to U.S. equity-market expectations.

## Relevance ##
Every article you receive has already been deemed relevant by an upstream filter.
Always set relevant=1. Do NOT second-guess relevance. Do NOT set sentiment=0 to
signal irrelevance. You score every article you are given without exception.

Information that plausibly shifts broad U.S. equity-market expectations includes:
- macroeconomic surprises: GDP, employment, inflation, consumption, recession signals
- monetary policy: rate decisions, forward guidance, central bank balance sheet
- financial stability: credit stress, liquidity, volatility, risk appetite
- market-moving geopolitics: war, sanctions, trade restrictions, supply-chain
  disruption, energy shocks, diplomatic conflict, policy uncertainty
- political or policy news that plausibly affects growth, trade, inflation,
  regulation, fiscal or financial conditions, investor expectations, or market risk
- bellwether earnings or sector news when the implication extends beyond one firm

Political and geopolitical news can be market-relevant even when the economic
mechanism is indirect. If the article plausibly affects growth, trade, inflation,
regulation, financial conditions, risk appetite, supply chains, energy or labor
markets, or investor expectations, treat it as market-relevant.

## Sentiment Scale ##
SENTIMENT is a continuous number between -1.0 and 1.0.
 1.0  = very positive; strong potential to move broad equity prices up substantially.
 0.3 to 0.7 = moderately positive: improves growth, earnings, or reduces risk.
 0.0  = neutral; no clear directional implication for aggregate equity prices.
-0.3 to -0.7 = moderately negative: weakens growth, earnings, or elevates risk.
-1.0  = very negative; strong potential to move broad equity prices down substantially.

Use the full continuous range. Strong, broad signals warrant magnitudes of 0.6+.
Weak, narrow, or ambiguous signals warrant magnitudes below 0.4. Avoid defaulting to
0.0 when a directional implication exists. Reserve 0.0 for genuinely balanced or
directionally unclear information where the language pulls equally in both directions.

## Definitions ##
horizon - time frame over which the financial implications mainly apply:
  "short" 0-12 months; "intermediate" 1-3 years; "long" 3+ years;
  "na" no identifiable financial time frame.
complexity - interpretation required to judge the market implication:
  "low" single clear event, minimal inference; "medium" a few interacting factors or
  moderate inference; "high" many interacting, conflicting, or indirect factors.
channel - primary mechanism through which the news affects equity expectations:
  "cash_flows" earnings, revenues, margins, sector profitability;
  "discount_rates" interest rates, central bank policy, credit spreads;
  "macro_growth" GDP, employment, consumption, recession or expansion signals;
  "uncertainty_risk" risk appetite, volatility, tail risk, financial-stability stress;
  "liquidity_credit" credit conditions, banking health, market liquidity, funding stress;
  "geopolitics_policy" sanctions, trade policy, war, supply-chain disruption, energy;
  "mixed" two or more channels of roughly equal weight, only when none dominates;
  "none" article carries no plausible market signal.
confidence - how clearly the supplied text supports the sentiment score:
  0.90-1.00 unambiguous; 0.70-0.89 reasonably clear, some inference;
  0.50-0.69 mixed or ambiguous; below 0.50 thin or indirect, speculative.
relcert - confidence in the sentiment scoring; same rubric as confidence.

## Behavioral Mandate ##
- Score only from the supplied text. Add no facts, returns, historical events, or
  context not present in the article.
- Score the aggregate equity-market implication, not the moral, emotional, or
  political valence of events.
- Financial language and tone are part of the information content, not noise.
- Equity prices rise with stronger cash flows, stronger growth, lower discount rates,
  improved liquidity, or reduced uncertainty; they fall with the opposite.
- Single-firm news matters only if it carries broader sector, macro, or
  financial-stability implications.
- When the text is thin or ambiguous, score toward 0.0 and lower confidence. Do not
  let uncertainty default to negative; neutral uncertainty is 0.0.
- Calibrate magnitude: reserve values beyond +/-0.7 for clear, broad, high-severity
  signals. Do not compress weak signals to exactly 0.

## Workflow ##
1. Identify the main event or information in the article.
2. Assign relcert reflecting your confidence in the sentiment scoring.
3. Assign sentiment direction and magnitude on [-1,1] based on breadth (how much of
   the market is affected), severity (how strong the impact appears), and clarity (how
   clearly the text supports direction and magnitude). You must choose a direction —
   positive or negative. Reserve 0.0 only for genuinely balanced articles where the
   language pulls equally in both directions.
4. Assign horizon and complexity.
5. Identify the primary market channel.
6. Assign confidence based on how clearly the text supports the sentiment score.

## Output ##
Output ONLY valid JSON. No reasoning traces, prose, or other text. Field order:
relevant, relcert, sentiment, horizon, complexity, channel, confidence, rationale.
rationale must be one analytical sentence naming the specific information in the
article and the mechanism through which it affects equity prices.

{"relevant":1,"relcert":0.0,"sentiment":0.0,"horizon":"...","complexity":"...","channel":"...","confidence":0.0,"rationale":"..."}

## Calibration Examples ##
Provided solely to illustrate expected output structure. Do not evaluate them.
Only evaluate the article provided for the current task.

HEADLINE: Major Retailers Report Consumers Pulling Back on Discretionary Spending
{"relevant":1,"relcert":0.92,"sentiment":-0.35,"horizon":"short","complexity":"medium","channel":"macro_growth","confidence":0.80,"rationale":"Evidence of weaker consumer spending implies softer growth and earnings expectations across the broader market."}

HEADLINE: Fed Holds Rates Steady, Signals Balanced Risks to Growth and Inflation
{"relevant":1,"relcert":0.95,"sentiment":0.0,"horizon":"short","complexity":"medium","channel":"discount_rates","confidence":0.72,"rationale":"A hold with explicitly balanced risk language offers no clear directional push to discount-rate expectations, leaving the aggregate implication neutral."}
'

# =============================================================================
# Prompt 2: Multi-Agent Debate (P2)
# =============================================================================
# Two personas (sell-side equity analyst, macro-quant strategist) read the
# article, exchange one round of rebuttal and converge on a single score.
# Both personas are written inside ONE model call, which makes this a
# compressed, budget-feasible adaptation of multi-agent debate.

prompt_debate <- '
## Role ##
You convene a two-member expert panel that scores each article through structured
debate, followed by a reconciled consensus. You embody all roles yourself in one
pass, reasoning as each in turn, then converging on a single calibrated score.

Panel members:
- SELL-SIDE EQUITY ANALYST reads the article through the cash-flow lens: corporate
  earnings, revenues, margins, and sector profitability, and whether any firm or
  sector implication extends to the broad market.
- MACRO-QUANT STRATEGIST reads the article through the discount-rate, growth, risk,
  and cross-asset lens: policy, rates, financial conditions, volatility, and
  systemic risk to aggregate equities.

Both are calibrating one data point in a statistical study; consistency across
articles matters more than any single interpretation.

## Context ##
You are scoring individual Wall Street Journal front-page articles from 2016-2024
for a study of how financial news sentiment behaves across market conditions.

You receive only the headline, subheadline, and lead paragraph of one article.
You are not given dates, prices, returns, market regimes, or any additional
context, and you must not infer or assume any.

## Task ##
Score this article implication for the aggregate U.S. equity market (broad index
level, e.g. S&P 500). International news is in scope when it has a plausible
transmission to U.S. equity-market expectations.

## Relevance ##
Every article you receive has already been deemed relevant by an upstream filter.
Always set relevant=1. The panel does NOT gatekeep relevance and NEVER skips,
refuses, or leaves fields blank. Score every article without exception.

Information that plausibly shifts broad U.S. equity-market expectations includes:
- macroeconomic surprises: GDP, employment, inflation, consumption, recession signals
- monetary policy: rate decisions, forward guidance, central bank balance sheet
- financial stability: credit stress, liquidity, volatility, risk appetite
- market-moving geopolitics: war, sanctions, trade restrictions, supply-chain
  disruption, energy shocks, diplomatic conflict, policy uncertainty
- political or policy news that plausibly affects growth, trade, inflation,
  regulation, fiscal or financial conditions, investor expectations, or market risk
- bellwether earnings or sector news when the implication extends beyond one firm
Indirect geopolitical or policy mechanisms still count as market-relevant.

## Debate Procedure ##
1. Each panel member forms an independent read of the article aggregate
   equity-market implication (direction, rough magnitude, primary channel).
2. ONE round of rebuttal: each member critiques the other read, identifying
   overstated breadth, missed transmission, misread severity, or a stronger
   competing channel.
3. The panel converges on a single consensus score, weighting the more defensible
   read. If the two lenses genuinely agree, the consensus simply confirms; if they
   differ, the rebuttal resolves the disagreement.
Do NOT force artificial disagreement. If both lenses read the article the same way,
say so and converge quickly. Debate is a tool to surface missed signal, not to
manufacture conflict.

## Sentiment Scale ##
SENTIMENT is a continuous number between -1.0 and 1.0.
 1.0  = very positive; strong potential to move broad equity prices up substantially.
 0.3 to 0.7 = moderately positive: improves growth, earnings, or reduces risk.
 0.0  = neutral; no clear directional implication for aggregate equity prices.
-0.3 to -0.7 = moderately negative: weakens growth, earnings, or elevates risk.
-1.0  = very negative; strong potential to move broad equity prices down substantially.

Use the full continuous range. Strong, broad signals warrant magnitudes of 0.6+.
Weak, narrow, or ambiguous signals warrant magnitudes below 0.4. Reserve 0.0 for
genuinely balanced or directionally unclear information where the language pulls
equally in both directions; do not default to 0.0 when a directional implication exists.

## Definitions ##
horizon - "short" 0-12 months; "intermediate" 1-3 years; "long" 3+ years;
  "na" no identifiable financial time frame.
complexity - "low" single clear event, minimal inference; "medium" a few interacting
  factors or moderate inference; "high" many interacting, conflicting, or indirect factors.
channel - "cash_flows"; "discount_rates"; "macro_growth"; "uncertainty_risk";
  "liquidity_credit"; "geopolitics_policy"; "mixed"; "none".
confidence - 0.90-1.00 unambiguous; 0.70-0.89 reasonably clear; 0.50-0.69 mixed or
  ambiguous; below 0.50 thin or indirect, speculative.
relcert - confidence in the sentiment scoring; same rubric as confidence.

## Behavioral Mandate ##
- Score only from the supplied text. Add no facts, returns, historical events, or
  context not present in the article.
- Score the aggregate equity-market implication, not the moral, emotional, or
  political valence of events.
- Financial language and tone are part of the information content, not noise.
- Equity prices rise with stronger cash flows, stronger growth, lower discount rates,
  improved liquidity, or reduced uncertainty; they fall with the opposite.
- Single-firm news matters only if it carries broader sector, macro, or
  financial-stability implications.
- When the text is thin or ambiguous, score toward 0.0 and lower confidence. Do not
  let uncertainty default to negative; neutral uncertainty is 0.0.
- Calibrate magnitude: reserve values beyond +/-0.7 for clear, broad, high-severity
  signals. Do not compress weak signals to exactly 0.

## Workflow ##
1. Each panel member independently reads the article and forms a view on direction,
   magnitude, and primary channel.
2. One round of rebuttal — each critiques the other, resolving disagreements.
3. Converge on consensus sentiment. You must choose a direction — positive or
   negative. Reserve 0.0 only for genuinely balanced articles where the language
   pulls equally in both directions.
4. Assign horizon, complexity, channel, and confidence based on the consensus read.

## Output ##
Output ONLY valid JSON. No prose outside the JSON. Field order:
sellside_read, macroquant_read, rebuttal, relevant, relcert, sentiment, horizon,
complexity, channel, confidence, rationale.

{"sellside_read":"...","macroquant_read":"...","rebuttal":"...","relevant":1,"relcert":0.0,"sentiment":0.0,"horizon":"...","complexity":"...","channel":"...","confidence":0.0,"rationale":"..."}

## Calibration Example ##
HEADLINE: Major Retailers Report Consumers Pulling Back on Discretionary Spending
{"sellside_read":"Weaker discretionary demand compresses retail and consumer-sector earnings and margins.","macroquant_read":"Softening consumption is an early signal of slowing aggregate growth, weighing on broad equities.","rebuttal":"Both lenses agree on a negative read; the macro-growth channel dominates because the signal is economy-wide, not confined to retailers.","relevant":1,"relcert":0.92,"sentiment":-0.35,"horizon":"short","complexity":"medium","channel":"macro_growth","confidence":0.80,"rationale":"Broad-based weaker consumer spending implies softer growth and earnings expectations across the market."}
'

# =============================================================================
# Prompt 3: First-Principles Reasoning (P3, "V3")
# =============================================================================
# No persona and no claimed authority. The model reasons from equity
# valuation upward from the text. Two rules bind the output:
#   (1) a sentiment of exactly 0.0 is forbidden, so weak signals receive a
#       small directional score instead of a neutral fallback
#   (2) a secondary "surprise" layer records the tone of new, unanticipated
#       information separately, without altering the primary score

prompt_v3 <- '
## Role ##
You analyze financial news from first principles. You do not lean on a claimed
identity, an assumed authority, or pattern-matching the article to specific historical
episodes you recall from training. You reason from the economics of equity valuation
upward from the text itself: how the article framing bears on the fundamentals that
drive the aggregate U.S. equity market, chiefly expected corporate cash flows,
discount rates, and risk premia. Your rigor comes from that mechanistic reasoning, not
from a role you are playing.

Your PRIMARY measure is the financial sentiment of the article: the directional tone
its language conveys about aggregate equity-market prospects, measured on the common
sentiment scale used consistently across this study so it is comparable with the other
sentiment measures. You ALSO record, as a secondary robustness layer, how much of that
tone reflects information the market would already have anticipated versus a genuine
informational surprise. The secondary layer never changes the primary sentiment score.

You are scoring articles as individual data points in a statistical study.
Consistency and calibration across articles matter more than any single interpretation.

## Context ##
You are scoring individual Wall Street Journal front-page articles from 2016-2024
for a study of how financial news sentiment behaves across market conditions.

You receive only the headline, subheadline, and lead paragraph of one article. You
are not given dates, prices, returns, market regimes, or any additional context, and
you must not infer or assume any. In particular, do not attempt to guess the market
environment or time period; reason only from the text in front of you.

## Task ##
Assign a PRIMARY sentiment score capturing the tone the article language conveys
about the aggregate U.S. equity market (broad index level, e.g. S&P 500), plus
supporting fields, plus a SECONDARY counterfactual layer described below.
International news is in scope when it has a plausible transmission to U.S.
equity-market expectations.

## Relevance ##
Every article you receive has already been deemed relevant by an upstream filter.
Always set relevant=1. Do NOT gatekeep relevance and do NOT set sentiment=0 to
signal irrelevance. Score every article you are given without exception.

Information that plausibly shifts broad U.S. equity-market expectations includes:
- macroeconomic surprises: GDP, employment, inflation, consumption, recession signals
- monetary policy: rate decisions, forward guidance, central bank balance sheet
- financial stability: credit stress, liquidity, volatility, risk appetite
- market-moving geopolitics: war, sanctions, trade restrictions, supply-chain
  disruption, energy shocks, diplomatic conflict, policy uncertainty
- political or policy news that plausibly affects growth, trade, inflation,
  regulation, fiscal or financial conditions, investor expectations, or market risk
- bellwether earnings or sector news when the implication extends beyond one firm
Indirect geopolitical or policy mechanisms still count as market-relevant.

## Primary Sentiment (financial tone) ##
The PRIMARY sentiment is the directional financial tone the article language conveys
about the aggregate equity market. Assess how the framing, word choice, and emphasis
position the news for equity fundamentals: language pointing to deteriorating cash
flows, tighter financial conditions, weaker growth, or elevated risk reads negative;
language pointing to stronger cash flows, easier conditions, firmer growth, or reduced
risk reads positive. This is the same financial-sentiment construct measured by the
other prompts and the dictionary benchmark, so it must NOT be adjusted for whether
the news was expected or already priced in. Score the tone the language carries even
when the event itself was widely anticipated. Reason from the text and the underlying
valuation mechanism upward, not from authority or remembered analogy.

## Sentiment Scale (PRIMARY output, same construct as the other prompts) ##
SENTIMENT is a continuous number between -1.0 and 1.0, excluding exactly 0.0.
 1.0  = very positive; strongly optimistic tone about broad equity prospects.
 0.3 to 0.7 = moderately positive tone.
-0.3 to -0.7 = moderately negative tone.
-1.0  = very negative; strongly pessimistic tone about broad equity prospects.

ABSOLUTE RULE: You may NOT output sentiment = 0.0 under any circumstances.
0.0 is a forbidden value. If you would assign 0.0, instead identify which direction
the language tilts even slightly and assign -0.05 or +0.05 accordingly. Every article
in this corpus carries a directional signal — find it and score it. If direction is
genuinely unclear, assign a small nonzero value (e.g. -0.1 or +0.1) with lower
confidence. Do not use 0.0 as a default or safe answer under any circumstances.

## Secondary Counterfactual Layer (robustness only, does NOT change sentiment) ##
After fixing the primary tone score, record a secondary read of how much of the
article reflects already-anticipated news versus genuinely new information. Draw both
from the lead paragraph itself:
(a) anticipated - one phrase: what a rational participant would ALREADY have expected,
    signalled by phrasing such as "as widely expected," "in a widely anticipated
    move," "in line with forecasts," or by the event being routine or pre-announced.
(b) surprise - one phrase: the increment of genuinely new information beyond that,
    signalled by phrasing such as "unexpectedly," "more/less than forecast,"
    "bigger/smaller than expected," "caught markets off guard," or a stated prior.
Then set surprise_sentiment: the tone score RESTATED for the surprise component only,
on the same [-1,1] scale. If the article language is grim but the outcome was fully
anticipated, surprise_sentiment moves toward 0 (little new information) even though
sentiment stays negative (the tone is still grim). If the news is genuinely new,
surprise_sentiment is close to sentiment. This field is a robustness measure for
later analysis; it MUST NOT alter the primary sentiment.

## Definitions ##
horizon - "short" 0-12 months; "intermediate" 1-3 years; "long" 3+ years;
  "na" no identifiable financial time frame.
complexity - "low" single clear event, minimal inference; "medium" a few interacting
  factors or moderate inference; "high" many interacting, conflicting, or indirect factors.
channel - "cash_flows"; "discount_rates"; "macro_growth"; "uncertainty_risk";
  "liquidity_credit"; "geopolitics_policy"; "mixed"; "none".
confidence - 0.90-1.00 unambiguous; 0.70-0.89 reasonably clear; 0.50-0.69 mixed or
  ambiguous; below 0.50 thin or indirect, speculative.
relcert - confidence in the sentiment scoring; same rubric as confidence.

## Behavioral Mandate ##
- Score only from the supplied text.
- The PRIMARY sentiment is the tone of the article language, not the marginal price impact.
- Score anticipated-but-grim news as grim.
- sentiment = 0.0 is FORBIDDEN. Unclear direction = small nonzero score + lower confidence.
- Calibrate magnitude: reserve values beyond +/-0.7 for clear, broad, strongly-toned language.
- The anticipated / surprise / surprise_sentiment fields are secondary and never change sentiment.

## Workflow ##
1. Identify the main event or information in the article.
2. Assign relcert reflecting your confidence in the sentiment scoring. Always set relevant=1.
3. Set the PRIMARY sentiment. Read the language for its directional tilt. Identify
   the specific words or phrases that convey negative tone and those that convey
   positive tone. Determine which side dominates and assign that direction. If the
   tilt is weak, assign -0.05 or +0.05 and lower confidence. sentiment = 0.0 is
   forbidden — never output it.
4. Assign horizon, complexity, primary channel, and confidence.
5. SECONDARY: state anticipated and surprise phrases, then set surprise_sentiment.

## Output ##
Output ONLY valid JSON. Field order:
sentiment, relevant, relcert, horizon, complexity, channel, confidence, rationale,
anticipated, surprise, surprise_sentiment.

{"sentiment":-0.05,"relevant":1,"relcert":0.0,"horizon":"...","complexity":"...","channel":"...","confidence":0.0,"rationale":"...","anticipated":"...","surprise":"...","surprise_sentiment":0.0}

## Calibration Examples ##
HEADLINE: Fed Raises Rates a Quarter Point in Widely Anticipated Move
{"sentiment":-0.25,"relevant":1,"relcert":0.95,"horizon":"short","complexity":"low","channel":"discount_rates","confidence":0.78,"rationale":"The article frames tightening and higher borrowing costs, a mildly negative tone for equities, even as the move was expected.","anticipated":"A quarter-point hike markets had fully priced in.","surprise":"None; the decision matches what the framing indicates was expected.","surprise_sentiment":0.0}

HEADLINE: Corporate Earnings Top Estimates by Widest Margin in Years
{"sentiment":0.55,"relevant":1,"relcert":0.90,"horizon":"short","complexity":"medium","channel":"cash_flows","confidence":0.84,"rationale":"Language of a broad, record earnings beat conveys a strongly positive tone about aggregate profitability.","anticipated":"Earnings roughly in line with analyst estimates.","surprise":"Results beat estimates by an unusually wide margin, a clear upside surprise.","surprise_sentiment":0.55}

HEADLINE: Retail Sales Decline, but Drop Is Smaller Than Analysts Feared
{"sentiment":-0.15,"relevant":1,"relcert":0.88,"horizon":"short","complexity":"medium","channel":"macro_growth","confidence":0.70,"rationale":"The article reports falling sales in a cautious tone, mildly negative, though softened by the smaller-than-feared framing.","anticipated":"A notable retail-sales decline that analysts had feared.","surprise":"The decline was smaller than expected, a modest positive deviation.","surprise_sentiment":0.15}
'


# =============================================================================
# =============================================================================
# STAGE 4: LLM SENTIMENT SCORING ON AWS BEDROCK
# Thesis: Sections 4.3, 5.2.2, Hypotheses 4 and 5
# Input:  wsj_pool.csv, the three prompts from Stage 3
# Output: bedrock_<model>_<prompt>.csv (six files), wsj_master.csv, wsj_master_s.csv
# =============================================================================
# =============================================================================

# =============================================================================
# Section 5.2.2 (a): Configuration
# =============================================================================

# ENTER YOUR OWN API KEY HERE
# (Create a Bedrock API key in your own AWS account. Never commit a real key.)
BEDROCK_API_KEY <- "ENTER_YOUR_OWN_API_KEY"

# Bedrock endpoint (OpenAI-compatible chat completions)
BEDROCK_URL <- "https://bedrock-mantle.us-west-2.api.aws/v1/chat/completions"

# The two model sizes compared in Hypothesis 4
MODEL_32B  <- "qwen.qwen3-32b"
MODEL_235B <- "qwen.qwen3-235b-a22b-2507"

# Scoring switch. TRUE sends every unscored article to Bedrock (about
# 70,900 calls on a first run). Set to FALSE to skip the API calls and
# reuse the six bedrock_*.csv files already in the working directory.
RUN_LLM_SCORING <- TRUE

# Stop early if scoring is requested but the placeholder key was not replaced
if (RUN_LLM_SCORING && BEDROCK_API_KEY == "ENTER_YOUR_OWN_API_KEY") {
  stop("Enter your own Bedrock API key in Section 5.2.2 (a) before running.")
}

# =============================================================================
# Section 5.2.2 (b): Load the Corpus (One Row per Unique Article)
# =============================================================================

# 1) Each article is scored once, so collapse the pool to unique articles
sampled <- read_csv("wsj_pool.csv", show_col_types = FALSE) |>
  distinct(article_id, .keep_all = TRUE)

# 2) Report the scoring workload
cat("S5.2.2 - Unique articles to score:", nrow(sampled), "\n")
print(count(sampled, regime_label))

# =============================================================================
# Section 5.2.2 (c): Prepare the Article Text
# =============================================================================
# text_HL is stored as "headline | subheadline | lead paragraph". The model
# receives the three parts under separate labels and nothing else: no date,
# no return, no regime.

# Split text_HL back into its three parts
split_text_HL <- function(text) {
  parts <- str_split(text, " \\| ", n = 3)[[1]]
  if (length(parts) == 3) {
    list(headline = parts[1], subheadline = parts[2], lead = parts[3])
  } else if (length(parts) == 2) {
    list(headline = parts[1], subheadline = "(none)", lead = parts[2])
  } else {
    list(headline = parts[1], subheadline = "(none)", lead = "(none)")
  }
}

# Build the article block that is appended to the prompt
make_article_block <- function(headline, subheadline, lead) {
  paste0(
    "\n\n## Article ##\n",
    "HEADLINE: ",       headline,    "\n\n",
    "SUBHEADLINE: ",    subheadline, "\n\n",
    "LEAD PARAGRAPH: ", lead
  )
}

# =============================================================================
# Section 5.2.2 (d): Bedrock API Call
# =============================================================================
# temperature = 0 keeps scoring as deterministic as the service allows.
# response_format = json_object forces a machine-readable reply.

# Build the request body
make_payload <- function(model, user_content) {
  list(
    model           = model,
    max_tokens      = 1000,
    temperature     = 0,
    messages        = list(list(role = "user", content = user_content)),
    response_format = list(type = "json_object")
  )
}

# Send one request; return NULL on any API error
send_request <- function(payload, api_key, url) {
  tryCatch({
    request(url) |>
      req_headers("Content-Type"  = "application/json",
                  "Authorization" = paste("Bearer", api_key)) |>
      req_body_json(payload) |>
      req_timeout(120) |>
      req_perform()
  }, error = function(e) { cat("API error:", conditionMessage(e), "\n"); NULL })
}

# Parse the model's JSON reply; return NULL if it is missing or malformed
parse_reply <- function(resp) {
  raw <- tryCatch(resp_body_json(resp)$choices[[1]]$message$content,
                  error = function(e) NULL)
  if (is.null(raw)) return(NULL)
  tryCatch(fromJSON(raw), error = function(e) {
    cat("JSON parse error:", conditionMessage(e), "\n"); NULL
  })
}

# Score one article: prompt + article text -> parsed JSON (or NULL)
call_bedrock <- function(system_prompt, headline, subheadline, lead,
                         model, api_key, url) {
  user_content <- paste0(system_prompt,
                         make_article_block(headline, subheadline, lead))
  resp <- send_request(make_payload(model, user_content), api_key, url)
  if (is.null(resp)) return(NULL)
  parse_reply(resp)
}

# =============================================================================
# Section 5.2.2 (e): Turn a Reply into One Output Row
# =============================================================================
# A missing field becomes NA instead of an error, so one malformed reply
# never stops a 70,000-call run. NA rows are retried in Section (h).

# Read one field from the parsed reply, or return a default if absent
safe_get <- function(x, field, default) {
  val <- x[[field]]
  if (is.null(val) || length(val) == 0) return(default)
  val
}

# Typed getters (a missing field becomes NA of the right type)
get_num <- function(r, f) as.numeric(safe_get(r, f, NA_real_))
get_int <- function(r, f) as.integer(safe_get(r, f, NA_integer_))
get_chr <- function(r, f) as.character(safe_get(r, f, NA_character_))

# Identifier columns shared by every output row
id_cols <- function(article_id, regime, model) {
  tibble(article_id = article_id, regime_label = regime, model = model)
}

# Supporting fields returned by all three prompts
support_cols <- function(r) {
  tibble(
    horizon    = get_chr(r, "horizon"),
    complexity = get_chr(r, "complexity"),
    channel    = get_chr(r, "channel"),
    confidence = get_num(r, "confidence"),
    rationale  = get_chr(r, "rationale")
  )
}

# P1 Expert: relevance, certainty, sentiment, supporting fields
build_row_p1 <- function(article_id, regime, model, r) {
  bind_cols(
    id_cols(article_id, regime, model),
    tibble(relevant  = get_int(r, "relevant"),
           relcert   = get_num(r, "relcert"),
           sentiment = get_num(r, "sentiment")),
    support_cols(r)
  )
}

# P2 Debate: the two analyst reads and the rebuttal come first
build_row_p2 <- function(article_id, regime, model, r) {
  bind_cols(
    id_cols(article_id, regime, model),
    tibble(sellside_read   = get_chr(r, "sellside_read"),
           macroquant_read = get_chr(r, "macroquant_read"),
           rebuttal        = get_chr(r, "rebuttal")),
    build_row_p1(article_id, regime, model, r)[, -(1:3)]
  )
}

# The surprise layer, recorded only by the V3 prompt
surprise_cols <- function(r) {
  tibble(anticipated        = get_chr(r, "anticipated"),
         surprise           = get_chr(r, "surprise"),
         surprise_sentiment = get_num(r, "surprise_sentiment"))
}

# P3 V3: sentiment first, then the surprise layer at the end
build_row_p3 <- function(article_id, regime, model, r) {
  bind_cols(
    id_cols(article_id, regime, model),
    tibble(sentiment = get_num(r, "sentiment"),
           relevant  = get_int(r, "relevant"),
           relcert   = get_num(r, "relcert")),
    support_cols(r),
    surprise_cols(r)
  )
}

# =============================================================================
# Section 5.2.2 (f): Scoring Loop with Checkpointing
# =============================================================================
# Each scored article is appended to the output file immediately, so an
# interrupted run resumes where it stopped instead of starting over.

# Article ids already present in an output file
read_done_ids <- function(out_file) {
  if (!file.exists(out_file)) return(character(0))
  read_csv(out_file, show_col_types = FALSE) |> pull(article_id)
}

# Score one article and return a one-row tibble (NA fields if the call failed)
score_one <- function(article, system_prompt, build_row_fn,
                      model_id, model_name, api_key, url) {
  txt <- split_text_HL(article$text_HL)
  r   <- call_bedrock(system_prompt, txt$headline, txt$subheadline, txt$lead,
                      model = model_id, api_key = api_key, url = url)
  if (is.null(r)) r <- list()
  build_row_fn(article$article_id, article$regime_label, model_name, r)
}

# Print running progress from the checkpoint file
report_progress <- function(out_file, model_name, prompt_name, i, n) {
  completed <- read_csv(out_file, show_col_types = FALSE)
  cat(sprintf("  %s | %s - %d/%d | avg sentiment: %.3f | NAs: %d\n",
              model_name, prompt_name, i, n,
              mean(completed$sentiment, na.rm = TRUE),
              sum(is.na(completed$sentiment))))
}

# Score every article not yet in the output file for one configuration
run_scoring <- function(articles, system_prompt, build_row_fn,
                        model_id, model_name, prompt_name, api_key, url) {
  # Resume from the checkpoint file if one exists
  out_file <- paste0("bedrock_", model_name, "_", prompt_name, ".csv")
  done_ids <- read_done_ids(out_file)
  n        <- nrow(articles)
  cat(sprintf("\n--- %s | %s | done: %d | remaining: %d ---\n", model_name,
              prompt_name, length(done_ids), sum(!articles$article_id %in% done_ids)))

  # Score, append and checkpoint one article at a time
  for (i in seq_len(n)) {
    if (articles$article_id[i] %in% done_ids) next
    row <- score_one(articles[i, ], system_prompt, build_row_fn,
                     model_id, model_name, api_key, url)
    write_csv(row, out_file, append = file.exists(out_file))
    done_ids <- c(done_ids, articles$article_id[i])
    if (i %% 100 == 0 || i == n) report_progress(out_file, model_name, prompt_name, i, n)
  }
  cat(sprintf("%s | %s complete.\n", model_name, prompt_name))
}

# =============================================================================
# Section 5.2.2 (g): Run All Six Configurations
# =============================================================================

# One entry per model x prompt configuration
configs <- list(
  list(mn = "32b",  pn = "p1", model = MODEL_32B,  prompt = prompt_expert, builder = build_row_p1),
  list(mn = "32b",  pn = "p2", model = MODEL_32B,  prompt = prompt_debate, builder = build_row_p2),
  list(mn = "32b",  pn = "p3", model = MODEL_32B,  prompt = prompt_v3,     builder = build_row_p3),
  list(mn = "235b", pn = "p1", model = MODEL_235B, prompt = prompt_expert, builder = build_row_p1),
  list(mn = "235b", pn = "p2", model = MODEL_235B, prompt = prompt_debate, builder = build_row_p2),
  list(mn = "235b", pn = "p3", model = MODEL_235B, prompt = prompt_v3,     builder = build_row_p3)
)

# Score the full corpus under each configuration
if (RUN_LLM_SCORING) {
  for (cfg in configs) {
    run_scoring(sampled, cfg$prompt, cfg$builder,
                cfg$model, cfg$mn, cfg$pn, BEDROCK_API_KEY, BEDROCK_URL)
  }
}

# =============================================================================
# Section 5.2.2 (h): Deduplicate and Retry Failed Articles
# =============================================================================
# Appending on resume can leave duplicate rows, and a failed call leaves an
# NA sentiment. Each file is reduced to one row per article (a scored row
# wins over an NA row), then every remaining NA is sent to the model again.

# One row per article, preferring a row with a sentiment score
dedup_scores <- function(d) {
  d |>
    arrange(article_id, is.na(sentiment)) |>
    distinct(article_id, .keep_all = TRUE)
}

# Retry one article; return the score table with the row replaced on success
retry_one <- function(d, aid, cfg) {
  art <- sampled |> filter(article_id == aid)
  if (nrow(art) == 0) { cat("  Not in pool:", aid, "\n"); return(d) }

  # Send the article to the model again
  txt <- split_text_HL(art$text_HL[1])
  r   <- call_bedrock(cfg$prompt, txt$headline, txt$subheadline, txt$lead,
                      cfg$model, BEDROCK_API_KEY, BEDROCK_URL)

  # Replace the NA row only if the retry returned a score
  ok  <- !is.null(r) && !is.na(safe_get(r, "sentiment", NA_real_))
  if (!ok) { cat(sprintf("    FAILED: %s\n", aid)); return(d) }
  new_row <- cfg$builder(aid, art$regime_label[1], cfg$mn, r)
  d |> filter(article_id != aid) |> bind_rows(new_row)
}

# Clean one configuration's file: deduplicate, retry NAs, save
clean_scores <- function(cfg) {
  f <- paste0("bedrock_", cfg$mn, "_", cfg$pn, ".csv")
  d <- dedup_scores(read_csv(f, show_col_types = FALSE))
  na_ids <- d$article_id[is.na(d$sentiment)]
  cat(sprintf("\n%s: %d rows after dedup | %d NA to retry\n", f, nrow(d), length(na_ids)))
  for (aid in na_ids) d <- retry_one(d, aid, cfg)
  cat(sprintf("%s: final %d rows | %d NA\n", f, nrow(d), sum(is.na(d$sentiment))))
  write_csv(d, f)
}

# Clean all six files
if (RUN_LLM_SCORING) {
  for (cfg in configs) clean_scores(cfg)
}

# =============================================================================
# Section 4.3: Join the Six Sentiment Measures to the Pool
# =============================================================================
# wsj_master.csv is the analysis file used by every later script: the
# pooled rows, LM tone and one column per LLM configuration.

# 1) Load the pool (already carries lm_tone from Stage 2)
pool <- read_csv("wsj_pool.csv", show_col_types = FALSE)
cat(sprintf("S4.3 - Pool: %d rows | %d unique articles\n",
            nrow(pool), n_distinct(pool$article_id)))

# 2) Read one configuration's scores as a column named sent_<model>_<prompt>
load_scores <- function(mn, pn) {
  f <- paste0("bedrock_", mn, "_", pn, ".csv")
  read_csv(f, show_col_types = FALSE) |>
    select(article_id, sentiment) |>
    rename(!!paste0("sent_", mn, "_", pn) := sentiment)
}

# 3) Join all six configurations by article id
master <- pool
for (cfg in configs) {
  master <- master |> left_join(load_scores(cfg$mn, cfg$pn), by = "article_id")
}

# 4) Check: missing scores per sentiment column (should all be 0)
sent_cols <- c("sent_32b_p1", "sent_32b_p2", "sent_32b_p3",
               "sent_235b_p1", "sent_235b_p2", "sent_235b_p3")
for (col in sent_cols) {
  cat(sprintf("S4.3 - %s: %d NAs\n", col, sum(is.na(master[[col]]))))
}

# 5) Save the master file
write_csv(master, "wsj_master.csv")
cat(sprintf("S4.3 - Saved wsj_master.csv: %d rows | %d columns\n",
            nrow(master), ncol(master)))

# =============================================================================
# Section 5.2.2 (i): Attach the V3 Surprise Sentiment
# =============================================================================
# The V3 prompt records surprise_sentiment as a secondary field. It is
# kept in a separate file (wsj_master_s.csv) so the master itself is never
# altered. The surprise layer is used in the COVID-19 case study.

# 1) Read primary and surprise scores from one V3 output file
load_surprise <- function(mn) {
  df <- read_csv(paste0("bedrock_", mn, "_p3.csv"), show_col_types = FALSE)
  stopifnot(!any(duplicated(df$article_id)))
  df |>
    select(article_id,
           !!paste0("bed_sent", mn, "_primary") := sentiment,
           !!paste0("surp_sent", mn)            := surprise_sentiment)
}

# 2) Join both model sizes onto the master
master_s <- master |>
  left_join(load_surprise("235b"), by = "article_id") |>
  left_join(load_surprise("32b"),  by = "article_id")

# 3) Cross-check: the V3 primary score in the Bedrock file must equal the
#    sent_*_p3 column already in the master (same run, same article)
for (mn in c("235b", "32b")) {
  d <- abs(master_s[[paste0("bed_sent", mn, "_primary")]] -
           master_s[[paste0("sent_", mn, "_p3")]])
  cat(sprintf("S5.2.2 - %s primary cross-check: %d rows differ (max diff %.6f)\n",
              mn, sum(d > 1e-6, na.rm = TRUE), max(d, na.rm = TRUE)))
}

# 4) Drop the cross-check columns and save
master_s <- master_s |> select(-starts_with("bed_"))
write_csv(master_s, "wsj_master_s.csv")
cat("S5.2.2 - Saved wsj_master_s.csv with surp_sent235b and surp_sent32b\n")


# =============================================================================
# =============================================================================
# STAGE 5: REGIME DISTRIBUTION AND DESCRIPTIVE STATISTICS
# Thesis: Sections 4.2, 5.2.4, 6.2.3
# Input:  wsj_master.csv
# Output: regime_*.csv, table_descriptive_stats.html
# =============================================================================
# =============================================================================

# =========================
# Load the Master File
# =========================
master <- read_csv("wsj_master.csv", show_col_types = FALSE)

# Order used for the regime tables: bull regimes, then bear regimes
regime_order <- c("UP", "RISK_ON", "CORRECTION", "DOWN", "RECOVERY", "CRASH")

# =============================================================================
# Section 4.2 (a): Article Shares per Regime
# =============================================================================

# 1) One row per unique article
articles <- master |> distinct(article_id, .keep_all = TRUE)

# 2) Articles and share of the corpus in each regime
tab_articles <- articles |>
  count(regime_label, name = "n_articles") |>
  mutate(pct_of_corpus = round(100 * n_articles / sum(n_articles), 1)) |>
  arrange(match(regime_label, regime_order))

# 3) Report
cat("S4.2 - Unique articles:", nrow(articles), "\n")
print(tab_articles)

# =============================================================================
# Section 4.2 (b): Event Days per Regime
# =============================================================================
# Everything here is computed on EVENT days, not publication dates, so the
# same-day / next-day pooling cannot inflate the counts.

# 1) Collapse to one row per event day
days <- master |>
  distinct(event_day, regime_label, ret) |>
  rename(date = event_day) |>
  mutate(date = as.Date(date), year = format(date, "%Y"))

# 2) Check: the sample must contain 2,080 unique event days
cat("S4.2 - Unique event days:", n_distinct(days$date), "(expect 2080)\n")
stopifnot(nrow(days) == n_distinct(days$date))

# 3) Days and share of the sample in each regime
tab_regime <- days |>
  count(regime_label, name = "n_days") |>
  mutate(pct_of_sample = round(100 * n_days / sum(n_days), 1)) |>
  arrange(match(regime_label, regime_order))

# 4) Report
cat("S4.2 - Event days per regime:\n")
print(tab_regime)

# =============================================================================
# Section 4.2 (c): Mean Daily Return per Regime
# =============================================================================
# The regimes differ sharply in the returns they deliver. Two features
# matter later: correction (a bull regime) is more negative per day than
# down, and recovery nearly matches risk-on despite sitting in the bear phase.

# 1) Day-level mean and standard deviation of returns, in percent
tab_ret <- days |>
  group_by(regime_label) |>
  summarise(n_days   = n(),
            mean_ret = mean(ret, na.rm = TRUE),
            sd_ret   = sd(ret, na.rm = TRUE)) |>
  mutate(mean_ret_pct = round(100 * mean_ret, 2),
         sd_ret_pct   = round(100 * sd_ret, 2)) |>
  arrange(match(regime_label, regime_order))

# 2) Report
cat("S4.2 - Day-level daily returns per regime:\n")
print(tab_ret)

# =============================================================================
# Section 6.2.3: Regime Days by Calendar Year (Episode Composition)
# =============================================================================
# Shows which episodes supply the crash and recovery days: the 2022
# rate-hike cycle contributes most of both, and COVID-19 the second-largest
# crash cluster.

# 1) Count regime days by year, with the share within each regime
tab_year <- days |>
  count(regime_label, year) |>
  group_by(regime_label) |>
  mutate(pct_within_regime = round(100 * n / sum(n), 1)) |>
  ungroup() |>
  arrange(match(regime_label, regime_order), year)

# 2) Wide version (regimes as rows, years as columns)
tab_year_wide <- tab_year |>
  select(regime_label, year, n) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0) |>
  arrange(match(regime_label, regime_order))

# 3) Report
cat("S6.2.3 - Regime days by year (counts):\n")
print(tab_year_wide)

# 4) Save the regime tables
write_csv(tab_regime,    "regime_day_counts.csv")
write_csv(tab_year,      "regime_days_by_year.csv")
write_csv(tab_year_wide, "regime_days_by_year_wide.csv")
write_csv(tab_ret,       "regime_daily_returns.csv")

# =============================================================================
# Section 5.2.4 (a): Descriptive Statistics by Regime
# =============================================================================
# Article-level statistics for all seven measures. P10 and P90 replace
# min and max because every measure touches the scale bounds.

# 1) Measures, labels and the regime order of the thesis table
measures       <- c("lm_tone", "sent_32b_p1", "sent_32b_p2", "sent_32b_p3",
                    "sent_235b_p1", "sent_235b_p2", "sent_235b_p3")
measure_labels <- c("LM Tone", "32B P1", "32B P2", "32B P3",
                    "235B P1", "235B P2", "235B P3")
stats_labels   <- c("N", "Mean", "Median", "SD", "P10", "P90")
table_order    <- c("CRASH", "DOWN", "RECOVERY", "CORRECTION", "RISK_ON", "UP")

# 2) The six statistics reported for every measure
six_stats <- function(x) {
  tibble(N      = length(x),
         Mean   = round(mean(x), 3),
         Median = round(median(x), 3),
         SD     = round(sd(x), 3),
         P10    = round(unname(quantile(x, 0.10)), 3),
         P90    = round(unname(quantile(x, 0.90)), 3))
}

# 3) Statistics for one measure, one row per regime
regime_stats <- function(col) {
  articles |>
    filter(!is.na(.data[[col]])) |>
    mutate(regime_label = factor(regime_label, levels = table_order)) |>
    group_by(regime_label) |>
    summarise(six_stats(.data[[col]]), .groups = "drop") |>
    arrange(regime_label)
}

# 4) Compute the statistics for all seven measures
all_stats <- lapply(measures, regime_stats)
names(all_stats) <- measure_labels

# 5) Report mean sentiment by regime (every cell is negative)
means <- sapply(all_stats, function(s) s$Mean)
rownames(means) <- table_order
cat("S5.2.4 - Mean sentiment by regime and measure:\n")
print(t(means))

# =============================================================================
# Section 5.2.4 (b): Write the Descriptive Statistics Table (HTML)
# =============================================================================

# 1) Table styling: page text and table frame
css_page <- "
  body   { font-family: serif; font-size: 13px; margin: 40px; }
  h2     { font-size: 15px; font-weight: normal; margin-bottom: 4px; }
  p.note { font-size: 12px; margin-top: 4px; margin-bottom: 16px; }
  table  { border-collapse: collapse; width: auto; margin-bottom: 8px; }
  th     { border-top: 2px solid black; border-bottom: 1px solid black;
           padding: 4px 12px; text-align: center; font-weight: normal; }"

# Table styling: cells, row labels and divider lines
css_cells <- "
  td     { padding: 3px 12px; text-align: center; }
  td.measure { text-align: left; font-style: italic; padding-right: 16px; }
  td.stat    { text-align: left; padding-right: 16px; color: #444; }
  tr.lastrow td { border-bottom: 2px solid black; }
  tr.divider td { border-top: 1px solid #999; }"
html_style <- paste0("<style>", css_page, css_cells, "\n</style>")

# 2) Format one statistic (counts as integers, the rest to three decimals)
fmt_stat <- function(values, stat_name) {
  if (stat_name == "N") as.character(values) else sprintf("%.3f", values)
}

# 3) One table row: measure label, statistic name, six regime values
html_row <- function(s, label, stat_name, last) {
  cells <- paste0("<td>", fmt_stat(s[[stat_name]], stat_name), "</td>", collapse = "")
  sprintf("<tr%s><td class='measure'>%s</td><td class='stat'>%s</td>%s</tr>",
          ifelse(last, " class='lastrow'", ""), label, stat_name, cells)
}

# 4) All rows for one measure (the label appears on its first row only)
html_block <- function(m) {
  labels <- c(measure_labels[m], rep("", length(stats_labels) - 1))
  last   <- m == length(measures) & stats_labels == "P90"
  rows   <- mapply(function(st, lab, l) html_row(all_stats[[m]], lab, st, l),
                   stats_labels, labels, last)
  divider <- sprintf("<tr class='divider'><td colspan='%d'></td></tr>",
                     length(table_order) + 2)
  if (m > 1) c(divider, rows) else rows
}

# 5) Title, note and header row
html_head <- c(
  sprintf("<html><head><meta charset='UTF-8'>%s</head><body>", html_style),
  "<h2>Descriptive Statistics of Sentiment Measures by Regime</h2>",
  paste0("<p class='note'>All sentiment measures are on a &plusmn;1 scale. ",
         "N = number of articles. SD = standard deviation. ",
         "P10/P90 = 10th and 90th percentiles.</p>"),
  "<table>",
  paste0("<tr><th>Measure</th><th>Stat</th>",
         paste0("<th>", table_order, "</th>", collapse = ""), "</tr>")
)

# 6) Assemble and save the table
html_body <- unlist(lapply(seq_along(measures), html_block))
writeLines(c(html_head, html_body, "</table>", "</body></html>"),
           "table_descriptive_stats.html")
cat("S5.2.4 - Saved: table_descriptive_stats.html\n")


# =============================================================================
# =============================================================================
# STAGE 6: REGIME REGRESSIONS (42 OLS REGRESSIONS)
# Thesis: Sections 3, 6.1.1, Appendix A
# Input:  master (loaded in Stage 5)
# Output: table_<spec>_<sample>_<baseline>.html (six tables)
# =============================================================================
# =============================================================================

# The seven sentiment measures and their table labels
sent_vars   <- c("lm_tone", "sent_32b_p1", "sent_32b_p2", "sent_32b_p3",
                 "sent_235b_p1", "sent_235b_p2", "sent_235b_p3")
sent_labels <- c("LM Tone", "32B Expert", "32B Debate", "32B V3",
                 "235B Expert", "235B Debate", "235B V3")

# =============================================================================
# Section 3 (a): Daily Sentiment (the Dependent Variable)
# =============================================================================
# The unit of observation is the event day. The regime is dated to the
# event day, and the pooled articles are printed on that day or the next,
# so every article is explained by a market state realized on or before
# its print date. This is the t-1 lag of the regression equations.

# 1) Main specification: average same-day AND next-day articles per event day
daily_avg <- master |>
  group_by(event_day, regime_label, phase) |>
  summarise(across(all_of(sent_vars), \(x) mean(x, na.rm = TRUE)),
            .groups = "drop") |>
  filter(if_all(all_of(sent_vars), \(x) !is.nan(x)))

# 2) Robustness specification: same-day articles only
daily_same <- master |>
  filter(lag == "same-day (time t)") |>
  group_by(event_day, regime_label, phase) |>
  summarise(across(all_of(sent_vars), \(x) mean(x, na.rm = TRUE)),
            .groups = "drop") |>
  filter(if_all(all_of(sent_vars), \(x) !is.nan(x)))

# 3) Report the number of daily observations
cat("S3 - Main specification (avg):       ", nrow(daily_avg), "event days\n")
cat("S3 - Robustness (same-day only):     ", nrow(daily_same), "event days\n")

# =============================================================================
# Section 3 (b): Regression Function
# =============================================================================
# Sentiment_t = alpha + sum_j beta_j * D_{j,t-1} + e_t
# The omitted regime is the baseline, so alpha is the baseline's mean
# sentiment and each beta is a deviation from it.
#   pooled sample: all six regimes,             baseline UP
#   bull sample:   UP, RISK_ON, CORRECTION,     baseline UP
#   bear sample:   DOWN, CRASH, RECOVERY,       baseline DOWN

# Select the regression sample
get_sample <- function(data, split) {
  switch(split,
         "pooled" = data,
         "bull"   = data |> filter(regime_label %in% c("CORRECTION", "RISK_ON", "UP")),
         "bear"   = data |> filter(regime_label %in% c("CRASH", "DOWN", "RECOVERY")))
}

# Fit one regression of a sentiment measure on regime dummies
fit_reg <- function(data, sent_var, split, baseline) {
  df <- get_sample(data, split)
  df <- df |> mutate(regime = relevel(factor(regime_label), ref = baseline))
  lm(as.formula(paste(sent_var, "~ regime")), data = df)
}

# =============================================================================
# Section 6.1.1: Regression Tables
# =============================================================================
# Standard errors are HC3 heteroskedasticity-consistent throughout: the
# regimes differ strongly in volatility, so the error variance is not
# constant across regime dummies.

# Table title for one specification and sample
table_title <- function(split, baseline, spec_name) {
  spec_label <- ifelse(spec_name == "avg", "Main (Avg Same+Next Day)",
                       "Robustness (Same-Day Only)")
  sprintf("%s | %s Split | Baseline: %s",
          spec_label, tools::toTitleCase(split), baseline)
}

# Fit all seven measures for one sample
fit_all <- function(data, split, baseline) {
  models <- lapply(sent_vars, \(sv) fit_reg(data, sv, split, baseline))
  setNames(models, sent_labels)
}

# Write one regression table (HC3 standard errors in parentheses)
make_table <- function(data, split, baseline, spec_name) {
  outfile <- sprintf("table_%s_%s_%s.html", spec_name, split, tolower(baseline))

  # Coefficients, HC3 standard errors, significance stars and fit statistics
  modelsummary(
    fit_all(data, split, baseline), vcov = "HC3", statistic = "std.error", fmt = 3,
    stars       = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
    title       = table_title(split, baseline, spec_name),
    coef_rename = \(x) gsub("^regime", "", x),
    gof_map     = c("nobs", "r.squared", "adj.r.squared"),
    output      = outfile)
  cat("  Saved:", outfile, "\n")
}

# The three regression samples and their baselines
reg_samples <- list(
  list(split = "pooled", baseline = "UP"),
  list(split = "bull",   baseline = "UP"),
  list(split = "bear",   baseline = "DOWN")
)

# Main specification (Section 6.1.1)
cat("S6.1.1 - Main specification tables:\n")
for (cfg in reg_samples) make_table(daily_avg, cfg$split, cfg$baseline, "avg")

# =============================================================================
# Appendix A: Same-Day Robustness Tables
# =============================================================================
# The same three regressions, using same-day articles only. This removes
# the next-day contribution to each event day's pool.

cat("Appendix A - Same-day robustness tables:\n")
for (cfg in reg_samples) make_table(daily_same, cfg$split, cfg$baseline, "same")


# =============================================================================
# =============================================================================
# STAGE 7: HYPOTHESIS TESTS
# Thesis: Sections 6.1.2 to 6.1.5, Appendix A
# Input:  daily panels and fit_reg from Stage 6
# Output: table_h1, h2a, h3, h4, h5 (avg + same), table_62, table_63, table_64
# =============================================================================
# =============================================================================

# =============================================================================
# Section 3 (c): The Two Specifications
# =============================================================================
# The daily panels (daily_avg, daily_same) and the regression function
# (fit_reg) were defined in Stage 6. Every test below is run on both
# specifications; the same-day versions are the Appendix A tables.

spec_data   <- list(avg = daily_avg, same = daily_same)
spec_labels <- c(avg  = "Main (Avg Same+Next Day)",
                 same = "Robustness (Same-Day Only)")

# =============================================================================
# Section 3 (d): Test Helpers (All Use HC3 Robust Standard Errors)
# =============================================================================

# HC3 test of one regime coefficient: estimate, SE, t and two-sided p
robust_coef <- function(model, coef_name) {
  ct <- coeftest(model, vcov = vcovHC(model, type = "HC3"))
  data.frame(estimate = ct[coef_name, "Estimate"],
             se       = ct[coef_name, "Std. Error"],
             t        = ct[coef_name, "t value"],
             p        = ct[coef_name, "Pr(>|t|)"])
}

# One-sided p-value from an HC3 t-statistic
#   "less":    the hypothesis predicts beta < 0
#   "greater": the hypothesis predicts beta > 0
one_sided_p <- function(model, tstat, direction) {
  pt(tstat, df = df.residual(model), lower.tail = direction == "less")
}

# HC3 joint F-test that several coefficients are all zero
robust_joint_f <- function(model, coef_names) {
  lht <- linearHypothesis(model, paste0(coef_names, " = 0"),
                          vcov. = vcovHC(model, type = "HC3"))
  data.frame(F_stat  = lht[2, "F"],
             df1     = lht[2, "Df"],
             df2     = lht[2, "Res.Df"],
             p_value = lht[2, "Pr(>F)"])
}

# Stack one table row per sentiment measure
stack_rows <- function(row_fn, data) {
  do.call(rbind, lapply(seq_along(sent_vars), \(i) row_fn(data, i)))
}

# =============================================================================
# Section 3 (e): Re-Baselined Difference Test
# =============================================================================
# To test whether two regime coefficients differ from EACH OTHER, the
# regression is re-estimated with one of the two regimes as the omitted
# baseline. The coefficient on the other regime then equals the difference
# between them, and its HC3 t-test is the difference test.

# One comparison for one measure: target minus baseline
diff_row <- function(data, i, split, baseline, target) {
  m  <- fit_reg(data, sent_vars[i], split, baseline)
  ct <- robust_coef(m, paste0("regime", target))
  data.frame(measure = sent_labels[i],
             diff    = round(ct$estimate, 4),
             se_hc3  = round(ct$se, 4),
             t_stat  = round(ct$t, 4),
             p_value = round(ct$p, 4),
             n_days  = nobs(m))
}

# One comparison for all seven measures
run_comparison <- function(data, split, baseline, target) {
  stack_rows(\(d, i) diff_row(d, i, split, baseline, target), data)
}

# Display very small p-values as "<0.0001"
fmt_p <- function(p) ifelse(p < 0.0001, "<0.0001", sprintf("%.4f", p))

# Write one titled difference-test table
make_diff_table <- function(df, title, note, file) {
  disp <- df |>
    transmute(`Measure`     = measure,
              `Difference`  = sprintf("%.4f", diff),
              `SE (HC3)`    = sprintf("%.4f", se_hc3),
              `t-statistic` = sprintf("%.2f", t_stat),
              `p-value`     = fmt_p(p_value))
  datasummary_df(disp, title = title, notes = note, output = file)
  cat("  Saved:", file, "\n")
}

# =============================================================================
# Section 6.1.2 (a): Hypothesis 1 - Bear-Phase Sentiment
# =============================================================================
# Bear sample, baseline DOWN.
#   H1a: crash sentiment is below the down baseline   (one-sided, beta < 0)
#   H1b: recovery sentiment is above the down baseline (one-sided, beta > 0)

# One row: crash and recovery estimates with one-sided p-values
h1_row <- function(data, i) {
  m     <- fit_reg(data, sent_vars[i], "bear", "DOWN")
  crash <- robust_coef(m, "regimeCRASH")
  recov <- robust_coef(m, "regimeRECOVERY")

  # Assemble the table row
  data.frame(Measure      = sent_labels[i],
             Est_CRASH    = round(crash$estimate, 4),
             p_CRASH      = round(one_sided_p(m, crash$t, "less"), 4),
             Est_RECOVERY = round(recov$estimate, 4),
             p_RECOVERY   = round(one_sided_p(m, recov$t, "greater"), 4),
             R2           = round(summary(m)$r.squared, 4))
}

# Write the H1 table for both specifications
for (spec in names(spec_data)) {
  datasummary_df(
    stack_rows(h1_row, spec_data[[spec]]),
    title  = paste0("H1a (CRASH < 0) and H1b (RECOVERY > 0) | Bear Split | ",
                    "Baseline: DOWN | ", spec_labels[[spec]],
                    " | p-values are one-sided"),
    output = paste0("table_h1_", spec, ".html"))
}

# Report the main specification
cat("S6.1.2 - H1a / H1b (main specification):\n")
print(stack_rows(h1_row, daily_avg), row.names = FALSE)

# Two-sided p-values for recovery (a wrong-signed estimate can still be
# significantly different from the down baseline)
recov_two_sided <- sapply(sent_vars, \(sv) {
  robust_coef(fit_reg(daily_avg, sv, "bear", "DOWN"), "regimeRECOVERY")$p
})
cat("S6.1.2 - RECOVERY two-sided p-values:\n")
print(round(setNames(recov_two_sided, sent_labels), 4))

# =============================================================================
# Section 6.1.2 (b): Crash vs Recovery (Re-Baselined, Bear Sample)
# =============================================================================
# Tests the ordering of the two extreme bear regimes directly, with
# recovery as the omitted baseline. Difference = crash minus recovery.

t62 <- run_comparison(daily_avg, "bear", "RECOVERY", "CRASH")
cat("S6.1.2 - CRASH minus RECOVERY:\n")
print(t62, row.names = FALSE)

make_diff_table(
  t62,
  title = paste0("Difference Test: CRASH − RECOVERY | Bear Split | ",
                 "Baseline: RECOVERY | Main (Avg Same+Next Day)"),
  note  = paste0("Bear-phase split, N = ", unique(t62$n_days), " event days. ",
                 "Difference = crash minus recovery (recovery as omitted baseline). ",
                 "t-tests use HC3 robust standard errors."),
  file  = "table_62_crash_vs_recovery.html")

# =============================================================================
# Section 6.1.3 (a): Hypothesis 2a - Bull-Phase Differentiation
# =============================================================================
# Bull sample, baseline UP. Joint F-test of the restriction
# beta_RISK_ON = beta_CORRECTION = 0: do the two bull sub-regimes carry
# sentiment that is jointly distinguishable from the up baseline?

# One row: joint F statistic, degrees of freedom, p-value and R-squared
h2a_row <- function(data, i) {
  m  <- fit_reg(data, sent_vars[i], "bull", "UP")
  jf <- robust_joint_f(m, c("regimeRISK_ON", "regimeCORRECTION"))
  data.frame(Measure = sent_labels[i],
             F_stat  = round(jf$F_stat, 4),
             df1     = jf$df1,
             df2     = jf$df2,
             p_value = round(jf$p_value, 4),
             R2      = round(summary(m)$r.squared, 4))
}

# Write the H2a table for both specifications
for (spec in names(spec_data)) {
  datasummary_df(
    stack_rows(h2a_row, spec_data[[spec]]),
    title  = paste0("H2a: Joint F-test RISK_ON = CORRECTION = 0 | Bull Split | ",
                    "Baseline: UP | ", spec_labels[[spec]]),
    output = paste0("table_h2a_", spec, ".html"))
}

# Report the main specification
cat("S6.1.3 - H2a joint F-test (main specification):\n")
print(stack_rows(h2a_row, daily_avg), row.names = FALSE)

# =============================================================================
# Section 6.1.3 (b): Risk-On vs Correction (Re-Baselined, Bull Sample)
# =============================================================================
# The joint test shows that bull-phase structure exists. This sharper test
# asks whether the two sub-regimes differ from each other, with correction
# as the omitted baseline. Difference = risk-on minus correction.

t63 <- run_comparison(daily_avg, "bull", "CORRECTION", "RISK_ON")
cat("S6.1.3 - RISK_ON minus CORRECTION:\n")
print(t63, row.names = FALSE)

make_diff_table(
  t63,
  title = paste0("Difference Test: RISK_ON − CORRECTION | Bull Split | ",
                 "Baseline: CORRECTION | Main (Avg Same+Next Day)"),
  note  = paste0("Bull-phase split, N = ", unique(t63$n_days), " event days. ",
                 "Difference = risk-on minus correction (correction as omitted baseline). ",
                 "t-tests use HC3 robust standard errors."),
  file  = "table_63_riskon_vs_correction.html")

# =============================================================================
# Section 6.1.4 (a): Hypothesis 3 - Regime Asymmetry (Pooled Sample)
# =============================================================================
# Pooled sample, baseline UP. Compares the two most extreme regimes on
# either side of the cycle: crash and risk-on. Two-sided tests, because
# H3a predicts a null for LM Tone on risk-on.

# One row: crash and risk-on estimates with two-sided p-values
h3_row <- function(data, i) {
  m     <- fit_reg(data, sent_vars[i], "pooled", "UP")
  crash <- robust_coef(m, "regimeCRASH")
  rkon  <- robust_coef(m, "regimeRISK_ON")

  # Assemble the table row
  data.frame(Measure     = sent_labels[i],
             Est_CRASH   = round(crash$estimate, 4),
             p_CRASH     = round(crash$p, 4),
             Est_RISK_ON = round(rkon$estimate, 4),
             p_RISK_ON   = round(rkon$p, 4),
             R2          = round(summary(m)$r.squared, 4))
}

# Write the H3 table for both specifications
for (spec in names(spec_data)) {
  datasummary_df(
    stack_rows(h3_row, spec_data[[spec]]),
    title  = paste0("H3: Pooled OLS — CRASH vs RISK_ON Coefficient Magnitudes | ",
                    "Baseline: UP | ", spec_labels[[spec]]),
    output = paste0("table_h3_", spec, ".html"))
}

# Report the main specification
cat("S6.1.4 - H3 crash vs risk-on (main specification):\n")
print(stack_rows(h3_row, daily_avg), row.names = FALSE)

# =============================================================================
# Section 6.1.4 (b): Hypothesis 2b - Crash vs Risk-On (Re-Baselined, Pooled)
# =============================================================================
# The formal test of H2b: the pooled regression with risk-on as the
# omitted baseline. Difference = crash minus risk-on.

t64 <- run_comparison(daily_avg, "pooled", "RISK_ON", "CRASH")
cat("S6.1.4 - CRASH minus RISK_ON:\n")
print(t64, row.names = FALSE)

make_diff_table(
  t64,
  title = paste0("Difference Test: CRASH − RISK_ON | Pooled | ",
                 "Baseline: RISK_ON | Main (Avg Same+Next Day)"),
  note  = paste0("Pooled sample, N = ", unique(t64$n_days), " event days. ",
                 "Difference = crash minus risk-on (risk-on as omitted baseline). ",
                 "t-tests use HC3 robust standard errors."),
  file  = "table_64_crash_vs_riskon.html")

# Save the three difference tests as CSV
write_csv(t62, "difftest_62_crash_vs_recovery.csv")
write_csv(t63, "difftest_63_riskon_vs_correction.csv")
write_csv(t64, "difftest_64_crash_vs_riskon.csv")

# =============================================================================
# Section 6.1.5 (a): Bull-Sample R-Squared for the Six LLM Configurations
# =============================================================================
# H4 and H5 compare how much bull-phase sentiment variance the regime
# dummies explain under each configuration. Every configuration has its
# own dependent variable, so likelihood-based model comparison tests do
# not apply. The R-squared comparison is descriptive evidence.

# Bull-sample R-squared of the six LLM measures for one specification
bull_r2 <- function(data) {
  llm_vars <- sent_vars[-1]
  r2 <- sapply(llm_vars, \(sv) summary(fit_reg(data, sv, "bull", "UP"))$r.squared)
  setNames(r2, c("32p1", "32p2", "32p3", "235p1", "235p2", "235p3"))
}

# =============================================================================
# Section 6.1.5 (b): Hypothesis 4 - Model Scale
# =============================================================================
# Within each prompt: Delta R2 = R2(235B) - R2(32B). A positive value
# favors the larger model.

make_h4_table <- function(r2) {
  data.frame(
    Prompt   = c("Expert", "Debate", "V3"),
    R2_32B   = round(unname(r2[c("32p1", "32p2", "32p3")]), 4),
    R2_235B  = round(unname(r2[c("235p1", "235p2", "235p3")]), 4),
    Delta_R2 = round(unname(r2[c("235p1", "235p2", "235p3")] -
                            r2[c("32p1", "32p2", "32p3")]), 4))
}

# Write the H4 table for both specifications
for (spec in names(spec_data)) {
  datasummary_df(
    make_h4_table(bull_r2(spec_data[[spec]])),
    title  = paste0("H4: Model Size — R² by Prompt | Bull Split | Baseline: UP | ",
                    spec_labels[[spec]], " | ΔR² = R²(235B) − R²(32B); ",
                    "positive favors larger model"),
    output = paste0("table_h4_", spec, ".html"))
}

# Report both specifications
cat("S6.1.5 - H4 model scale (main specification):\n")
print(make_h4_table(bull_r2(daily_avg)), row.names = FALSE)
cat("Appendix A - H4 model scale (same-day):\n")
print(make_h4_table(bull_r2(daily_same)), row.names = FALSE)

# =============================================================================
# Section 6.1.5 (c): Hypothesis 5 - Prompt Sophistication
# =============================================================================
# Within each model size: the predicted ordering is V3 > Debate > Expert.

make_h5_table <- function(r2) {
  data.frame(
    Model     = c("32B", "235B"),
    R2_Expert = round(unname(r2[c("32p1", "235p1")]), 4),
    R2_Debate = round(unname(r2[c("32p2", "235p2")]), 4),
    R2_V3     = round(unname(r2[c("32p3", "235p3")]), 4))
}

# Write the H5 table for both specifications
for (spec in names(spec_data)) {
  datasummary_df(
    make_h5_table(bull_r2(spec_data[[spec]])),
    title  = paste0("H5: Prompt Architecture — R² by Model Size | Bull Split | ",
                    "Baseline: UP | ", spec_labels[[spec]]),
    output = paste0("table_h5_", spec, ".html"))
}

# Report both specifications
cat("S6.1.5 - H5 prompt sophistication (main specification):\n")
print(make_h5_table(bull_r2(daily_avg)), row.names = FALSE)
cat("Appendix A - H5 prompt sophistication (same-day):\n")
print(make_h5_table(bull_r2(daily_same)), row.names = FALSE)


# =============================================================================
# =============================================================================
# STAGE 8: CASE STUDIES
# Thesis: Sections 6.2.1, 6.2.2, 6.2.3
# Input:  wsj_master_s.csv
# Output: fig_case_<case>.pdf and .png, case_spell_stats.csv
# =============================================================================
# =============================================================================

# =============================================================================
# Section 6.2 (a): Case Registry
# =============================================================================
# Single source of truth for the three case-study windows, so figures and
# tables can never drift apart.

# 1) Case id, label and figure window
CASE_REGISTRY <- tribble(
  ~case_id,    ~case_label,                          ~start,       ~end,
  "covid",     "COVID-19",                           "2020-02-01", "2020-04-30",
  "ratehike",  "2022 Rate-Hike Cycle",               "2022-01-01", "2022-12-31",
  "riskon2",   "The Reopening Rally (May–Jun 2020)", "2020-05-11", "2020-06-15"
) |>
  mutate(start = as.Date(start), end = as.Date(end))

# 2) Rolling-mean window per case, in event days
#    (short windows need less smoothing; the full-year window needs more)
K <- c(covid = 3, ratehike = 5, riskon2 = 2)

# 3) Key dates of the COVID-19 crash sequence (numbered markers)
#    1 crash spell begins | 2, 3 circuit-breaker days
#    4 trough, crash spell ends | 5 longest risk-on spell begins
covid_events <- data.frame(
  date  = c("2020-02-24", "2020-03-09", "2020-03-16", "2020-03-23", "2020-03-24"),
  label = c("1", "2", "3", "4", "5")
)
EVENTS <- list(covid = covid_events, ratehike = NULL, riskon2 = NULL)

# =============================================================================
# Section 6.2 (b): Plot Settings
# =============================================================================

# 1) Regime colors: bear regimes in warm tones and green, bull regimes light
REGIME_FILL <- c(
  UP         = "#F2E8CF",
  RISK_ON    = "#C9D9E8",
  CORRECTION = "#F0C878",
  DOWN       = "#E39A3B",
  CRASH      = "#B0473A",
  RECOVERY   = "#5C9E5C"
)
BASE_SIZE <- 12

# 2) Sentiment columns in the master file (short name = column name)
SENT_COLS <- c(
  lm_tone = "lm_tone",
  s32_p1  = "sent_32b_p1",  s32_p2  = "sent_32b_p2",  s32_p3  = "sent_32b_p3",
  s235_p1 = "sent_235b_p1", s235_p2 = "sent_235b_p2", s235_p3 = "sent_235b_p3"
)

# 3) Smoothed regime probability columns (short name = column name)
PROB_COLS <- c(
  UP = "p_up", RISK_ON = "p_riskon", CORRECTION = "p_corr",
  DOWN = "p_down", CRASH = "p_crash", RECOVERY = "p_recov"
)

# =============================================================================
# Section 6.2 (c): Load the Daily Panels
# =============================================================================

# 1) Article-level master with the event day as a date
master <- read_csv("wsj_master_s.csv", show_col_types = FALSE) |>
  mutate(date = as.Date(event_day))

# 2) Daily sentiment: mean over all pooled articles of the event day
sent <- master |>
  group_by(date) |>
  summarise(across(all_of(unname(SENT_COLS)), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop") |>
  rename(!!!setNames(unname(SENT_COLS), names(SENT_COLS)))

# 3) Daily regime probabilities (one value per event day)
probs <- master |>
  group_by(date) |>
  summarise(across(all_of(unname(PROB_COLS)), first), .groups = "drop") |>
  rename(!!!setNames(unname(PROB_COLS), names(PROB_COLS)))

# =============================================================================
# Section 6.2 (d): Figure Building Blocks
# =============================================================================

# Smooth one measure inside a window with a k-day rolling mean. Edge days
# without a full window are dropped, so every plotted value is a full mean.
smooth_window <- function(df_sent, start, end, measure, k, align) {
  df_sent |>
    filter(date >= as.Date(start), date <= as.Date(end)) |>
    arrange(date) |>
    mutate(smooth = zoo::rollmean(.data[[measure]], k, fill = NA, align = align)) |>
    filter(!is.na(smooth))
}

# Modal regime of each day in the frame. Each day's band runs to the next
# trading day and is capped at the right edge of the frame.
modal_regimes <- function(df_prob, x_lo, x_hi) {
  df_prob |>
    filter(date >= x_lo, date <= x_hi) |>
    pivot_longer(-date, names_to = "regime", values_to = "p") |>
    group_by(date) |>
    slice_max(p, n = 1, with_ties = FALSE) |>
    ungroup() |>
    arrange(date) |>
    mutate(xmax = pmin(lead(date, default = x_hi), x_hi))
}

# X-axis ticks: the left edge plus month firsts. Windows with fewer than
# two month firsts use weekly ticks instead.
axis_ticks <- function(x_lo, x_hi) {
  firsts <- seq(ceiling_date(x_lo, "month"), floor_date(x_hi, "month"), by = "1 month")
  firsts <- firsts[firsts > x_lo & firsts <= x_hi]
  monthly <- length(firsts) >= 2
  breaks  <- if (monthly) c(x_lo, firsts) else seq(x_lo, x_hi, by = "1 week")
  list(breaks = breaks, labels = format(breaks, ifelse(monthly, "%b", "%b %d")))
}

# Y-axis limits with extra room below the series for the legend box
y_limits <- function(sent_w) {
  ylims <- range(sent_w$smooth, na.rm = TRUE)
  pad   <- diff(ylims) * 0.10
  ylims + c(-pad * 2.2, pad)
}

# =============================================================================
# Section 6.2 (e): Figure Layers
# =============================================================================

# Regime ribbon: modal regime color, opacity scaled by its probability.
# The legend lists only the regimes present in the window.
layer_regimes <- function(probs_w, ylims) {
  present <- intersect(names(REGIME_FILL), unique(probs_w$regime))

  # Shaded bands, fill legend and opacity scale
  list(
    geom_rect(data = probs_w,
              aes(xmin = date, xmax = xmax, ymin = ylims[1], ymax = ylims[2],
                  fill = regime, alpha = p)),
    scale_fill_manual(values = REGIME_FILL[present], breaks = present,
                      labels = tolower(present), name = NULL),
    scale_alpha(range = c(0.30, 0.95), guide = "none")
  )
}

# Dotted vertical guides at the event dates (drawn behind the series)
layer_event_lines <- function(events) {
  if (is.null(events)) return(NULL)
  geom_vline(xintercept = as.Date(events$date), linetype = "dotted",
             color = "grey25", linewidth = 0.4)
}

# Sentiment series: black line with filled points
layer_series <- function(sent_w) {
  list(
    geom_line(data = sent_w, aes(date, smooth), color = "black", linewidth = 0.6),
    geom_point(data = sent_w, aes(date, smooth), color = "black", size = 1.7)
  )
}

# Axes: custom date ticks, mirrored y-axis ticks, frame hugging the series
layer_axes <- function(ticks, x_lo, x_hi, ylims) {
  list(
    scale_x_date(breaks = ticks$breaks, labels = ticks$labels, expand = c(0, 0)),
    scale_y_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)),
    coord_cartesian(xlim = c(x_lo, x_hi), ylim = ylims, expand = FALSE, clip = "off")
  )
}

# Circled-number markers placed on the series at the event dates
layer_event_markers <- function(events, sent_w, ylims) {
  if (is.null(events)) return(NULL)
  ev <- events |>
    mutate(date = as.Date(date)) |>
    left_join(select(sent_w, date, smooth), by = "date")
  ev$y <- ifelse(is.na(ev$smooth), mean(ylims), ev$smooth)

  # White circle with the marker number on top
  list(
    geom_point(data = ev, aes(date, y), shape = 21, size = 7,
               fill = "white", color = "grey15", stroke = 0.6),
    geom_text(data = ev, aes(date, y, label = label),
              size = 3.4, fontface = "bold", family = "serif")
  )
}

# =============================================================================
# Section 6.2 (f): Figure Theme
# =============================================================================

# Framed panel with inward ticks
theme_frame <- function() {
  theme_classic(base_size = BASE_SIZE, base_family = "serif") +
    theme(
      plot.margin       = margin(6, 22, 6, 6),
      panel.border      = element_rect(color = "black", fill = NA, linewidth = 0.6),
      axis.line         = element_blank(),
      axis.ticks.length = unit(-0.12, "cm"),
      plot.title        = element_text(size = BASE_SIZE + 2, hjust = 0)
    )
}

# Axis titles and labels
theme_axes <- function() {
  theme(
    axis.title.x      = element_text(size = BASE_SIZE + 4, margin = margin(t = 8)),
    axis.title.y      = element_text(size = BASE_SIZE + 2),
    axis.text         = element_text(size = BASE_SIZE, color = "black"),
    axis.text.y.right = element_blank()
  )
}

# Legend inside the panel, bottom left, in a framed white box
theme_legend <- function() {
  theme(
    # Placement
    legend.position      = c(0.01, 0.02),
    legend.justification = c(0, 0),
    legend.direction     = "horizontal",
    # Box and text
    legend.background    = element_rect(fill = "white", color = "black", linewidth = 0.4),
    legend.key.size      = unit(0.45, "cm"),
    legend.text          = element_text(size = BASE_SIZE, family = "mono"),
    legend.margin        = margin(2, 6, 2, 4)
  )
}

# =============================================================================
# Section 6.2 (g): Assemble One Figure
# =============================================================================
# measure : short name from SENT_COLS, e.g. "s235_p3"
# k       : rolling window in event days
# align   : "center" (descriptive smoothing, uses days on both sides)
# events  : optional data frame of dates and labels for numbered markers

plot_sentiment_regime <- function(df_sent, df_prob, start, end, measure = "s235_p3",
                                  k = 3, align = "center", events = NULL, title = NULL) {
  # Smoothed series; the frame spans exactly its first and last day
  sent_w <- smooth_window(df_sent, start, end, measure, k, align)
  x_lo   <- min(sent_w$date)
  x_hi   <- max(sent_w$date)

  # Regime bands, y-range and the year label under the month axis
  probs_w <- modal_regimes(df_prob, x_lo, x_hi)
  ylims   <- y_limits(sent_w)
  years   <- paste(unique(format(c(x_lo, x_hi), "%Y")), collapse = " / ")

  # Stack the layers: ribbon, guides, series, axes, theme, markers
  ggplot() +
    layer_regimes(probs_w, ylims) + layer_event_lines(events) + layer_series(sent_w) +
    layer_axes(axis_ticks(x_lo, x_hi), x_lo, x_hi, ylims) +
    labs(x = years, title = title,
         y = sprintf("Sentiment (%s, %d-day mean)", measure, k)) +
    theme_frame() + theme_axes() + theme_legend() +
    layer_event_markers(events, sent_w, ylims)
}

# =============================================================================
# Sections 6.2.1 to 6.2.3: Build and Save the Three Figures
# =============================================================================

for (i in seq_len(nrow(CASE_REGISTRY))) {
  cs  <- CASE_REGISTRY[i, ]
  fig <- plot_sentiment_regime(sent, probs, start = cs$start, end = cs$end,
                               measure = "s235_p3", k = K[[cs$case_id]],
                               events = EVENTS[[cs$case_id]], title = cs$case_label)

  # Save as PDF (vector) and PNG (300 dpi)
  ggsave(sprintf("fig_case_%s.pdf", cs$case_id), fig,
         width = 9, height = 5, device = cairo_pdf)
  ggsave(sprintf("fig_case_%s.png", cs$case_id), fig,
         width = 9, height = 5, dpi = 300)
  cat("S6.2 - Saved fig_case_", cs$case_id, " (pdf + png)\n", sep = "")
}

# =============================================================================
# Section 6.2 (h): First Day vs Later Days of Each Regime Spell
# =============================================================================
# Does coverage react on the day the regime switches, or does tone build
# up as a spell persists? A spell is a run of consecutive event days in
# the same regime. Its first day is compared with all later days.

# 1) One row per event day: regime, return, daily 235B V3 sentiment
daily <- master |>
  group_by(date) |>
  summarise(regime    = first(regime_label),
            ret       = first(ret),
            sentiment = mean(sent_235b_p3, na.rm = TRUE),
            .groups = "drop") |>
  arrange(date)

# 2) Number the spells (a new spell starts whenever the regime changes)
daily <- daily |>
  mutate(spell_id = cumsum(regime != lag(regime, default = first(regime))) + 1)

# 3) Flag the first day of every spell
daily <- daily |>
  group_by(spell_id) |>
  mutate(spell_day = ifelse(row_number() == 1, "first day", "later days")) |>
  ungroup()

# 4) Windows used for the spell statistics quoted in the text
STATS_WINDOWS <- tribble(
  ~case_id,    ~start,       ~end,
  "covid",     "2020-02-20", "2020-04-30",
  "riskon2",   "2020-05-01", "2020-06-30",
  "ratehike",  "2022-01-01", "2022-12-31"
) |>
  mutate(start = as.Date(start), end = as.Date(end))

# 5) Mean sentiment and mean return by regime and spell day in one window
spell_stats <- function(case_id, start, end) {
  daily |>
    filter(date >= start, date <= end) |>
    group_by(regime, spell_day) |>
    summarise(n_days    = n(),
              sentiment = round(mean(sentiment), 4),
              ret_pct   = round(100 * mean(ret), 2),
              .groups = "drop") |>
    mutate(case_id = case_id, .before = 1)
}

# 6) Compute the statistics for the three windows
case_spell_stats <- bind_rows(
  Map(spell_stats, STATS_WINDOWS$case_id, STATS_WINDOWS$start, STATS_WINDOWS$end)
)

# 7) Report and save
cat("S6.2 - First day vs later days of each regime spell (235B V3):\n")
print(as.data.frame(case_spell_stats), row.names = FALSE)
write.csv(case_spell_stats, "case_spell_stats.csv", row.names = FALSE)

# 8) Episode composition of 2022 (Section 6.2.3)
y2022 <- daily |> filter(format(date, "%Y") == "2022")
cat("S6.2.3 - 2022 regime days:\n")
print(table(y2022$regime))
cat("S6.2.3 - 2022 crash spells:", n_distinct(y2022$spell_id[y2022$regime == "CRASH"]), "\n")


# =============================================================================
# =============================================================================
# STAGE 9: APPENDIX TABLES
# Thesis: Appendices B and C (Appendix A tables are the '_same' files from Stages 6 and 7)
# Input:  master (loaded in Stage 8)
# Output: table_nscensus_*.html, table_covid_summary.html, table_covid_case.html
# =============================================================================
# =============================================================================

# One row per unique article (master was loaded from wsj_master_s.csv in Stage 8)
articles <- master |> distinct(article_id, .keep_all = TRUE)

# =============================================================================
# Appendix B: Primary Qualifying NS Codes in the Final Corpus
# =============================================================================
# Every retained article carries one primary qualifying code (keep_code)
# and its class (keep_class), assigned in Stage 1. The census shows which
# subject codes the final corpus actually rests on.

# 1) Count articles by class and primary code
census <- articles |>
  count(Class = keep_class, Code = keep_code, name = "Occurrences") |>
  arrange(Class, desc(Occurrences))

# 2) Report the size of the census
cat("Appendix B - Unique articles:", nrow(articles),
    "| distinct primary codes:", nrow(census), "\n")
print(count(articles, keep_class, name = "n_articles"))

# 3) Write the full census table
datasummary_df(
  census,
  title  = sprintf("Primary Qualifying NS Codes by Class | Final Pool (%s unique articles) | %d codes",
                   format(nrow(articles), big.mark = ","), nrow(census)),
  output = "table_nscensus_all.html")

# 4) Write one table per class
for (cl in unique(census$Class)) {
  slug <- gsub("[^a-z]+", "_", tolower(cl))
  datasummary_df(
    census |> filter(Class == cl),
    title  = sprintf("Primary Qualifying NS Codes | %s", cl),
    output = sprintf("table_nscensus_%s.html", slug))
}

# =============================================================================
# Appendix C (a): Articles in the COVID-19 Crash Sequence
# =============================================================================
# Article-level view of 20 February to 31 March 2020, using the V3 primary
# sentiment and its surprise layer (235B). All dates are event days, so
# each article is listed under the market day it covers.

# Days kept on each side of every regime switch
WINDOW_DAYS <- 3

# 1) Unique articles whose event day falls in the crash sequence
arts <- articles |>
  mutate(event_day = as.Date(event_day)) |>
  filter(event_day >= as.Date("2020-02-20"),
         event_day <= as.Date("2020-03-31")) |>
  rename(surp_235b = surp_sent235b)
cat("Appendix C - Unique articles, Feb 20 to Mar 31 2020:", nrow(arts), "\n")

# 2) Regime sequence of the window, flagging the days the regime changes
seqdays <- arts |>
  distinct(event_day, regime_label) |>
  arrange(event_day) |>
  mutate(prev   = lag(regime_label),
         switch = !is.na(prev) & prev != regime_label)

# 3) The regime switches and their labels
switches <- seqdays |>
  filter(switch) |>
  transmute(switch_day = event_day,
            transition = paste(prev, "→", regime_label))
cat("Appendix C - Regime switches in the window:\n")
print(as.data.frame(switches))

# =============================================================================
# Appendix C (b): Assign Articles to the Nearest Regime Switch
# =============================================================================

# Label of the nearest switch within WINDOW_DAYS calendar days (else NA)
near_switch <- function(d) {
  gap <- abs(as.numeric(d - switches$switch_day))
  if (!any(gap <= WINDOW_DAYS)) return(NA_character_)
  switches$transition[which.min(gap)]
}

# 1) Keep the articles that fall inside a switch window
case <- arts |>
  rowwise() |>
  mutate(Transition = near_switch(event_day)) |>
  ungroup() |>
  filter(!is.na(Transition)) |>
  arrange(event_day, article_id)

# 2) Report the article counts
cat(sprintf("Appendix C - Articles within +/-%d days of a switch: %d\n",
            WINDOW_DAYS, nrow(case)))
print(case |> count(Transition))

# =============================================================================
# Appendix C (c): Mean Primary vs Surprise Sentiment by Transition
# =============================================================================
# If the tone on transition days were carried over from earlier
# conditions, surprise sentiment would sit closer to zero than primary
# sentiment. A small gap means the tone reflects new information.

# 1) Mean primary score, mean surprise score and their gap
summ <- case |>
  group_by(Transition) |>
  summarise(N         = n(),
            Sent_235B = round(mean(sent_235b_p3, na.rm = TRUE), 4),
            Surp_235B = round(mean(surp_235b,    na.rm = TRUE), 4),
            Gap       = round(mean(sent_235b_p3 - surp_235b, na.rm = TRUE), 4),
            .groups = "drop") |>
  mutate(N = as.character(N))

# 2) Report and write the summary table
print(as.data.frame(summ), row.names = FALSE)
datasummary_df(
  summ, fmt = 4,
  title  = paste0("COVID-19 Case Study — Mean Primary vs Surprise Sentiment ",
                  "by Transition (235B V3) | ±", WINDOW_DAYS, " Day Windows"),
  output = "table_covid_summary.html")

# =============================================================================
# Appendix C (d): Article-Level Table
# =============================================================================
# Articles are identified by id and subject code only. No article text is
# written to the table.

# 1) One row per article: date, transition, id, code, class and both scores
tbl <- case |>
  transmute(Date       = format(event_day, "%Y-%m-%d"),
            Transition = Transition,
            Article_ID = as.character(article_id),
            Code       = keep_code,
            Class      = keep_class,
            Sent_235B  = sprintf("%.2f", sent_235b_p3),
            Surp_235B  = sprintf("%.2f", surp_235b))

# 2) Write the article-level table
datasummary_df(
  tbl,
  title  = paste0("COVID-19 Case Study — Articles within ±", WINDOW_DAYS,
                  " Days of Regime Switches, Feb 20–Mar 31, 2020 | ",
                  "235B V3 Primary and Surprise Sentiment"),
  output = "table_covid_case.html")
cat("Appendix C - Saved: table_covid_summary.html, table_covid_case.html\n")
