#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 01_prepare_unga_data.R
#
# Builds the merged 1946-2023 UNGA roll-call dataset combining:
#   1. Bailey, Strezhnev & Voeten (2017; Apr 2020 update):
#        - data/unga/voeten/UNVotes.RData       (Sessions 1-74, 1946-2019)
#        - data/unga/voeten/Matches.csv         (955 bridging resolution pairs)
#        - data/unga/voeten/IdealpointestimatesAll_Apr2020.csv (benchmark scores)
#        - data/unga/voeten/COW_country_codes.csv
#   2. UNGAInsight v2.2 (Coggins, Hong, Morse & Vester, 2026; Fjelstul et al. 2026):
#        - data/unga/unga_insight/UNGAInsight_CountryDecisionData.csv (1990-2023)
#
# Output:
#   data/unga/unga_merged_1946_2023.rds
#     - votes_long:    country x final-passage-resolution long panel (1946-2023)
#                      with bridged_item_id, session_num, time_idx, outcome_ord,
#                      abs_category, and pre-built filtering flags for:
#                        * mar                  (observed votes only)
#                        * all_abs              (all absences in hurdle)
#                        * strategic_abs        (voluntary/strategic absences in
#                                                hurdle; Art. 19 bans & Polity5
#                                                domestic instability dropped)
#                        * strict_strategic_abs (only verified same-day strategic
#                                                absences in hurdle; unexplained
#                                                whole-day, Art. 19 & instability
#                                                absences dropped)
#     - items:         resolution/bridged-item metadata (topics, targets, counts)
#     - countries:     country lookup table (country_id, ccode, iso3c, name, active range)
#     - active_panel:  (country_id, session_num, time_idx) grid of active UN members
#     - voeten_scores: published Bailey/Strezhnev/Voeten ideal points with country_id
#                      crosswalk (including Session 45 Germany/Yemen harmonization)
#     - merge_report:  reproducible audit table of merge rates & counts
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
})

voeten_dir <- "data/unga/voeten"
ui_dir     <- "data/unga/unga_insight"
out_path   <- "data/unga/unga_merged_1946_2023.rds"

cat("=== Loading Voeten/Bailey and UNGAInsight raw files ===\n")
load(file.path(voeten_dir, "UNVotes.RData")) # loads `completeVotes`
matches <- read_csv(file.path(voeten_dir, "Matches.csv"), show_col_types = FALSE)
voeten_ip <- read_csv(file.path(voeten_dir, "IdealpointestimatesAll_Apr2020.csv"),
                      show_col_types = FALSE)
cow_codes <- read_csv(file.path(voeten_dir, "COW_country_codes.csv"),
                      show_col_types = FALSE)
ui_raw <- read_csv(file.path(ui_dir, "UNGAInsight_CountryDecisionData.csv"),
                   show_col_types = FALSE)

# ------------------------------------------------------------------------------
# 1. Helper: normalize resolution numbers for Voeten <-> UNGAInsight crosswalk
# ------------------------------------------------------------------------------
norm_res <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- str_replace(x, "^A/RES/", "")
  x <- str_replace(x, "^R/", "")
  x <- str_replace_all(x, "[\\[\\]()\\s]", "")
  x
}

# ------------------------------------------------------------------------------
# 2. Build Voeten transitive bridging groups (Matches.csv -> rcidL)
#    Follows UN_DataProcessing.R exactly: iteratively map rcid2 -> min(rcid1)
#    until fixed point (handles snakes and multi-way merges cleanly).
# ------------------------------------------------------------------------------
cat("=== Computing Voeten bridging resolution groups (Matches.csv) ===\n")
all_rcids <- sort(unique(completeVotes$rcid))
rcid_map <- setNames(all_rcids, as.character(all_rcids))

matches_ord <- matches %>%
  filter(!is.na(rcid1), !is.na(rcid2)) %>%
  arrange(desc(rcid2))

# Compute connected components via union-find so every bridged chain collapses
# to the smallest rcid in the component (matches UN_DataProcessing.R snakes)
find_root <- function(x, parent) {
  k <- as.character(x)
  while (!is.na(parent[[k]]) && parent[[k]] != x) {
    x <- parent[[k]]
    k <- as.character(x)
  }
  x
}

parent <- setNames(all_rcids, as.character(all_rcids))
extra_rcids <- setdiff(unique(c(matches_ord$rcid1, matches_ord$rcid2)), all_rcids)
if (length(extra_rcids) > 0) {
  parent <- c(parent, setNames(extra_rcids, as.character(extra_rcids)))
}

for (i in seq_len(nrow(matches_ord))) {
  r1 <- find_root(matches_ord$rcid1[i], parent)
  r2 <- find_root(matches_ord$rcid2[i], parent)
  if (r1 != r2) {
    lo <- min(r1, r2)
    hi <- max(r1, r2)
    parent[[as.character(hi)]] <- lo
  }
}

rcid_bridge_df <- tibble(
  rcid = as.numeric(names(parent)),
  rcidL = vapply(as.numeric(names(parent)), find_root, numeric(1), parent = parent)
)

cat(sprintf("  Total unique Voeten rcids: %d -> %d bridged IDs (%d collapsed)\n",
            length(all_rcids),
            n_distinct(rcid_bridge_df$rcidL[rcid_bridge_df$rcid %in% all_rcids]),
            length(all_rcids) - n_distinct(rcid_bridge_df$rcidL[rcid_bridge_df$rcid %in% all_rcids])))

# ------------------------------------------------------------------------------
# 3. Crosswalk UNGAInsight 1990-2019 final-passage decisions to Voeten rcidL
# ------------------------------------------------------------------------------
cat("=== Building Voeten <-> UNGAInsight resolution crosswalk (1990-2019) ===\n")

v_fp_1990_2019 <- completeVotes %>%
  filter(session >= 45, (is.na(para) | para == 0), (is.na(amend) | amend == 0)) %>%
  distinct(rcid, session, year, date, unres) %>%
  left_join(rcid_bridge_df, by = "rcid") %>%
  mutate(res_key = norm_res(unres))

ui_fp_all <- ui_raw %>%
  filter(final.decision == 1)

ui_fp_res <- ui_fp_all %>%
  distinct(decision_id, resolution_id, session, date, year) %>%
  mutate(res_key = norm_res(resolution_id))

# Exact normalized res_key match (1:1 or collapsed part-resolutions like 50/38, 61/128)
# Handle the 4 Voeten resolutions where UNGA-I adds [A] (e.g., 57/228 -> 57/228A)
# and the 2 resolutions UNGA-I explicitly collapsed (50/38, 61/128).
v_res_keys <- v_fp_1990_2019 %>%
  mutate(
    res_key_match = case_when(
      res_key %in% ui_fp_res$res_key ~ res_key,
      paste0(res_key, "A") %in% ui_fp_res$res_key ~ paste0(res_key, "A"),
      str_detect(res_key, "^50/38") ~ "50/38",
      str_detect(res_key, "^61/128") ~ "61/128",
      TRUE ~ res_key
    )
  ) %>%
  filter(res_key_match != "") %>%
  group_by(res_key_match) %>%
  summarise(
    voeten_rcid  = min(rcid),
    voeten_rcidL = min(rcidL),
    n_voeten_rcid = n_distinct(rcid),
    .groups = "drop"
  )

ui_fp_res <- ui_fp_res %>%
  left_join(v_res_keys, by = c("res_key" = "res_key_match"))

n_ui_le2019 <- sum(ui_fp_res$year <= 2019)
n_ui_matched <- sum(ui_fp_res$year <= 2019 & !is.na(ui_fp_res$voeten_rcidL))
cat(sprintf("  UNGAInsight FP decisions (1990-2019): %d / %d matched to Voeten rcidL (%.1f%%)\n",
            n_ui_matched, n_ui_le2019, 100 * n_ui_matched / n_ui_le2019))
cat(sprintf("  UNGAInsight FP decisions (2020-2023): %d\n",
            sum(ui_fp_res$year >= 2020)))

# ------------------------------------------------------------------------------
# 4. Prepare Pre-1990 panel from Voeten UNVotes.RData (Sessions 1-44, 1946-1989)
#    Follows Bailey/Strezhnev/Voeten UN_DataProcessing.R exclusions:
#      - Final passage only (para != 1 & amend != 1)
#      - Drop Session 19 (only 1 vote due to Article 19 crisis)
#      - Drop Zanzibar (ccode == 511, only 2 votes)
#      - Keep member observations (vote != 9; vote %in% c(1, 2, 3, 8))
# ------------------------------------------------------------------------------
cat("=== Preparing 1946-1989 (Sessions 1-44) from Voeten UNVotes.RData ===\n")

pre90 <- completeVotes %>%
  filter(
    session <= 44,
    session != 19,
    ccode != 511,
    (is.na(para) | para == 0),
    (is.na(amend) | amend == 0),
    vote %in% c(1, 2, 3, 8)
  ) %>%
  left_join(rcid_bridge_df, by = "rcid")

# Apply Morse & Coggins (2024) same-day strategic absence rule to pre-1990 absences
# (whether country cast at least one observed vote on the same calendar date;
# evaluated across ALL roll calls on that date, including para/amend, matching the rule)
pre90_voted_day <- completeVotes %>%
  filter(session <= 44, session != 19, ccode != 511, vote %in% c(1, 2, 3)) %>%
  distinct(ccode, date) %>%
  mutate(voted_that_day = TRUE)

pre90 <- pre90 %>%
  left_join(pre90_voted_day, by = c("ccode", "date")) %>%
  mutate(
    voted_that_day = coalesce(voted_that_day, FALSE),
    source_era = "voeten_1946_1989",
    decision_id = paste0("VOETEN_", rcid),
    resolution_id = ifelse(is.na(unres) | unres == "", paste0("RCID_", rcid), unres),
    bridged_item_id = paste0("B_", rcidL),
    session_num = as.integer(session),
    vote_date = as.Date(date),
    vote_year = as.integer(year),
    # Ordinal coding: 0 = No, 1 = Abstain, 2 = Yes, NA = Absent
    # Note Voeten coding: 1 = Yes, 2 = Abstain, 3 = No, 8 = Absent
    outcome_ord = case_when(
      vote == 3 ~ 0L,
      vote == 2 ~ 1L,
      vote == 1 ~ 2L,
      vote == 8 ~ NA_integer_
    ),
    is_absent = (vote == 8),
    # Pre-1990 lacks Article 19 / Polity5 coding; use same-day rule for strict strategic
    abs_reason = case_when(
      !is_absent ~ NA_integer_,
      voted_that_day ~ 1L,   # same-day strategic absence (Morse & Coggins rule)
      TRUE ~ 0L              # unexplained / full-day absence
    ),
    abs_type = case_when(
      !is_absent ~ "observed",
      abs_reason == 1L ~ "strategic_same_day",
      TRUE ~ "unexplained_absence"
    ),
    art19 = NA_integer_,
    topic = NA_integer_,
    topic_name = NA_character_,
    committee = NA_integer_
  ) %>%
  select(
    source_era, decision_id, resolution_id, bridged_item_id,
    ccode, session_num, vote_date, vote_year,
    outcome_ord, is_absent, abs_reason, abs_type, art19, voted_that_day,
    topic, topic_name, committee
  )

# ------------------------------------------------------------------------------
# 5. Prepare 1990-2023 panel from UNGAInsight v2.2 (Sessions 45-77 + ESS)
# ------------------------------------------------------------------------------
cat("=== Preparing 1990-2023 (Sessions 45-77 + ESS) from UNGAInsight ===\n")

# Parse dates cleanly (note: A/RES/ES-10/20-FP has date typo "6/13/2008" with year=2018)
parse_ui_session_num <- function(session_str, vote_date, vote_year) {
  is_rs <- str_starts(session_str, "RS-")
  out <- ifelse(is_rs, as.integer(str_remove(session_str, "^RS-")), NA_integer_)
  # For emergency/special sessions (ESS-010, ESS-011), map to concurrent regular session:
  # UNGA regular session S begins in mid-September of year (1945 + S).
  # E.g. Sep 15, 2022 - Sep 14, 2023 = Session 77; Mar 2022 = Session 76.
  m <- month(vote_date)
  d <- day(vote_date)
  eff_yr <- ifelse(session_str == "ESS-010" & vote_year == 2018, 2018L, as.integer(vote_year))
  est_sess <- ifelse(m > 9 | (m == 9 & d >= 15), eff_yr - 1945L, eff_yr - 1946L)
  out <- ifelse(is.na(out), as.integer(est_sess), out)
  pmin(pmax(out, 45L), 77L)
}

post90 <- ui_fp_all %>%
  left_join(
    ui_fp_res %>% select(decision_id, voeten_rcidL),
    by = "decision_id"
  ) %>%
  mutate(
    vote_date = as.Date(date, format = "%m/%d/%Y"),
    vote_date = if_else(decision_id == "A/RES/ES-10/20-FP", as.Date("2018-06-13"), vote_date),
    vote_year = as.integer(year),
    session_num = parse_ui_session_num(session, vote_date, vote_year),
    source_era = "ungainsight_1990_2023",
    # Inherit Voeten bridging ID if matched; otherwise keep unique UNGAInsight decision_id
    bridged_item_id = ifelse(!is.na(voeten_rcidL), paste0("B_", voeten_rcidL), paste0("UI_", decision_id)),
    # Ordinal coding: 0 = against, 1 = abstaining, 2 = in favor, NA = not voting / suspended
    outcome_ord = case_when(
      original_vote == "against" ~ 0L,
      original_vote == "abstaining" ~ 1L,
      original_vote == "in favor" ~ 2L,
      original_vote %in% c("not voting", "not voting (suspended)") ~ NA_integer_,
      TRUE ~ NA_integer_
    ),
    is_absent = original_vote %in% c("not voting", "not voting (suspended)"),
    # Clean absence classification per UNGAInsight codebook + FHK suspended status
    abs_reason_clean = case_when(
      !is_absent ~ NA_integer_,
      original_vote == "not voting (suspended)" ~ 2L,   # Article 19 ban (FHK or UNGA-I)
      abs.reason == 2 ~ 2L,                             # Article 19 ban (UNGA-I)
      abs.reason == 3 ~ 3L,                             # Interruption / Interregnum / Occupation
      abs.reason == 1 | stratabs.fhk == 1 ~ 1L,         # Strategic same-day absence
      TRUE ~ 0L                                         # Unexplained absence
    ),
    abs_type = case_when(
      !is_absent ~ "observed",
      abs_reason_clean == 1L ~ "strategic_same_day",
      abs_reason_clean == 2L ~ "article19_ban",
      abs_reason_clean == 3L ~ "domestic_instability",
      TRUE ~ "unexplained_absence"
    ),
    voted_that_day = ifelse(is_absent, abs_reason_clean == 1L, TRUE),
    art19 = as.integer(art19),
    topic = as.integer(topic),
    topic_name = as.character(topic.name),
    committee = as.integer(committee)
  ) %>%
  # Match Bailey/Strezhnev/Voeten exclusion of South Africa's single vote in Session 48 (1993)
  filter(!(ccode == 560 & session_num == 48 & !is_absent)) %>%
  select(
    source_era, decision_id, resolution_id, bridged_item_id,
    ccode, session_num, vote_date, vote_year,
    outcome_ord, is_absent, abs_reason = abs_reason_clean, abs_type, art19, voted_that_day,
    topic, topic_name, committee
  )

# ------------------------------------------------------------------------------
# 6. Combine 1946-1989 and 1990-2023, drop unanimous items, build IDs & flags
# ------------------------------------------------------------------------------
cat("=== Combining 1946-1989 and 1990-2023 panels ===\n")

votes_all <- bind_rows(pre90, post90)

# Deduplicate if any country x decision_id appears twice (sanity guard)
n_before_dedup <- nrow(votes_all)
votes_all <- votes_all %>%
  distinct(decision_id, ccode, .keep_all = TRUE)
if (nrow(votes_all) < n_before_dedup) {
  cat(sprintf("  Removed %d duplicate (decision_id, ccode) rows.\n", n_before_dedup - nrow(votes_all)))
}

# Build unambiguous country lookup (ccode-prefixed ID so FRG/GDR/DEU and YAR/YPR/YEM stay distinct)
v_names <- completeVotes %>%
  distinct(ccode, iso3c = Country, name_voeten = Countryname) %>%
  group_by(ccode) %>%
  slice(1) %>%
  ungroup()

u_names <- ui_raw %>%
  distinct(ccode, name_ui = member_state) %>%
  group_by(ccode) %>%
  slice(1) %>%
  ungroup()

cow_lookup <- cow_codes %>%
  rename(cow_abbr = 1, ccode = 2, cow_name = 3) %>%
  distinct(ccode, .keep_all = TRUE)

countries_tbl <- tibble(ccode = sort(unique(votes_all$ccode))) %>%
  left_join(v_names, by = "ccode") %>%
  left_join(u_names, by = "ccode") %>%
  left_join(cow_lookup, by = "ccode") %>%
  mutate(
    iso3c = coalesce(iso3c, cow_abbr, paste0("C", ccode)),
    country_name = coalesce(name_ui, name_voeten, cow_name, paste0("COW_", ccode)),
    country_id = paste0(ccode, "_", iso3c)
  )

# Check uniqueness of country_id
stopifnot(n_distinct(countries_tbl$country_id) == nrow(countries_tbl))

votes_all <- votes_all %>%
  left_join(countries_tbl %>% select(ccode, country_id, iso3c, country_name), by = "ccode")

# Drop bridged items that are strictly unanimous across all observed votes
# (or have zero observed votes), matching Voeten's UN_DataProcessing.R
item_obs_stats <- votes_all %>%
  group_by(bridged_item_id) %>%
  summarise(
    n_total = n(),
    n_obs   = sum(!is_absent),
    n_no    = sum(outcome_ord == 0L, na.rm = TRUE),
    n_abst  = sum(outcome_ord == 1L, na.rm = TRUE),
    n_yes   = sum(outcome_ord == 2L, na.rm = TRUE),
    n_abs_total   = sum(is_absent),
    n_abs_strat   = sum(abs_type == "strategic_same_day"),
    n_abs_unexp   = sum(abs_type == "unexplained_absence"),
    n_abs_art19   = sum(abs_type == "article19_ban"),
    n_abs_instab  = sum(abs_type == "domestic_instability"),
    n_cats_obs    = (n_no > 0) + (n_abst > 0) + (n_yes > 0),
    is_unanimous  = (n_cats_obs <= 1),
    n_sessions    = n_distinct(session_num),
    first_session = min(session_num),
    last_session  = max(session_num),
    first_year    = min(vote_year),
    last_year     = max(vote_year),
    .groups = "drop"
  )

n_unam <- sum(item_obs_stats$is_unanimous)
cat(sprintf("  Dropping %d unanimous (or zero-observed) bridged items out of %d.\n",
            n_unam, nrow(item_obs_stats)))

keep_items <- item_obs_stats %>% filter(!is_unanimous) %>% pull(bridged_item_id)
votes_all <- votes_all %>% filter(bridged_item_id %in% keep_items)

# Drop countries with fewer than 5 observed votes total (if any)
country_obs <- votes_all %>%
  group_by(country_id) %>%
  summarise(
    n_obs_total = sum(!is_absent),
    n_sessions  = n_distinct(session_num),
    first_session = min(session_num),
    last_session  = max(session_num),
    .groups = "drop"
  )

drop_countries <- country_obs %>% filter(n_obs_total < 5)
if (nrow(drop_countries) > 0) {
  cat("  Dropping countries with <5 observed votes:\n")
  print(drop_countries)
  votes_all <- votes_all %>% filter(!(country_id %in% drop_countries$country_id))
}

# Create consecutive integer time_idx (1..76 for sessions 1..77 excluding 19)
sessions_sorted <- sort(unique(votes_all$session_num))
session_map <- tibble(
  session_num = sessions_sorted,
  time_idx    = seq_along(sessions_sorted)
)

votes_all <- votes_all %>%
  left_join(session_map, by = "session_num") %>%
  mutate(
    # Inclusion flags for each of the 4 modeling specifications:
    # 1. mar: observed votes only (all absences dropped)
    keep_mar = !is_absent,
    # 2. all_abs: all eligible country-resolution observations (all absences = NA)
    keep_all_abs = TRUE,
    # 3. strategic_abs: drops verified non-strategic/incapacity absences
    #    (Article 19 voting bans & Polity5 domestic instability/occupation)
    keep_strategic_abs = !(abs_type %in% c("article19_ban", "domestic_instability")),
    # 4. strict_strategic_abs: models ONLY verified same-day strategic absences
    #    as NA in the hurdle; unexplained whole-day, Art 19 & instability dropped
    keep_strict_strategic = (!is_absent) | (abs_type == "strategic_same_day")
  )

# Active country-session panel (only sessions where the country actually appears in UNGA)
active_panel <- votes_all %>%
  group_by(country_id, ccode, iso3c, country_name, session_num, time_idx) %>%
  summarise(
    n_res_total   = n(),
    n_votes_obs   = sum(!is_absent),
    n_abs_total   = sum(is_absent),
    n_abs_strat   = sum(abs_type == "strategic_same_day"),
    n_abs_art19   = sum(abs_type == "article19_ban"),
    n_abs_instab  = sum(abs_type == "domestic_instability"),
    n_abs_unexp   = sum(abs_type == "unexplained_absence"),
    .groups = "drop"
  )

# Update countries table with panel stats
countries_tbl <- countries_tbl %>%
  inner_join(
    active_panel %>%
      group_by(country_id) %>%
      summarise(
        n_sessions_active = n(),
        n_votes_obs = sum(n_votes_obs),
        n_abs_total = sum(n_abs_total),
        first_session = min(session_num),
        last_session  = max(session_num),
        .groups = "drop"
      ),
    by = "country_id"
  )

# Bridged item metadata table
items_tbl <- item_obs_stats %>%
  filter(!is_unanimous) %>%
  left_join(
    votes_all %>%
      group_by(bridged_item_id) %>%
      summarise(
        n_decisions = n_distinct(decision_id),
        sample_res_id = first(resolution_id),
        primary_topic = first(na.omit(topic)),
        primary_topic_name = first(na.omit(topic_name)),
        primary_committee = first(na.omit(committee)),
        .groups = "drop"
      ),
    by = "bridged_item_id"
  )

# Prepare benchmark Voeten/Bailey scores with country_id crosswalk
# Harmonize Session 45 Germany (Voeten 260 -> UNGA-I 255) & Yemen (Voeten 678 -> UNGA-I 679)
voeten_scores <- voeten_ip %>%
  mutate(
    ccode_harm = case_when(
      session == 45 & ccode == 260 ~ 255,
      session == 45 & ccode == 678 ~ 679,
      TRUE ~ ccode
    )
  ) %>%
  left_join(
    countries_tbl %>% select(ccode, country_id),
    by = c("ccode_harm" = "ccode")
  ) %>%
  left_join(session_map, by = c("session" = "session_num")) %>%
  select(
    country_id, ccode, ccode_harm, iso3c, Countryname,
    session_num = session, time_idx,
    voeten_nvotes = NVotes,
    voeten_ip = IdealPoint,
    voeten_q05 = `Q5%`,
    voeten_q50 = `Q50%`,
    voeten_q95 = `Q95%`
  )

# ------------------------------------------------------------------------------
# 7. Audit summary and save
# ------------------------------------------------------------------------------
merge_report <- list(
  n_rows_total          = nrow(votes_all),
  n_rows_pre90          = sum(votes_all$source_era == "voeten_1946_1989"),
  n_rows_post90         = sum(votes_all$source_era == "ungainsight_1990_2023"),
  n_countries           = nrow(countries_tbl),
  n_sessions            = nrow(session_map),
  session_range         = range(session_map$session_num),
  n_bridged_items       = nrow(items_tbl),
  n_multises_bridges    = sum(items_tbl$n_sessions > 1),
  ui_1990_2019_matched  = n_ui_matched,
  ui_1990_2019_total    = n_ui_le2019,
  spec_counts = tibble(
    spec = c("mar", "all_abs", "strategic_abs", "strict_strategic_abs"),
    n_rows = c(
      sum(votes_all$keep_mar),
      sum(votes_all$keep_all_abs),
      sum(votes_all$keep_strategic_abs),
      sum(votes_all$keep_strict_strategic)
    ),
    n_absences_modeled = c(
      0L,
      sum(votes_all$is_absent[votes_all$keep_all_abs]),
      sum(votes_all$is_absent[votes_all$keep_strategic_abs]),
      sum(votes_all$is_absent[votes_all$keep_strict_strategic])
    ),
    pct_missing_in_spec = 100 * n_absences_modeled / n_rows
  ),
  abs_breakdown_by_era = votes_all %>%
    count(source_era, abs_type) %>%
    group_by(source_era) %>%
    mutate(pct = 100 * n / sum(n)) %>%
    ungroup(),
  voeten_scores_matched = sum(!is.na(voeten_scores$country_id) & !is.na(voeten_scores$time_idx)),
  voeten_scores_total   = nrow(voeten_scores)
)

cat("\n=== MERGE AUDIT SUMMARY ===\n")
cat(sprintf("Total rows (1946-2023): %s (pre-1990: %s | 1990-2023: %s)\n",
            format(merge_report$n_rows_total, big.mark = ","),
            format(merge_report$n_rows_pre90, big.mark = ","),
            format(merge_report$n_rows_post90, big.mark = ",")))
cat(sprintf("Countries: %d | Sessions: %d (%d-%d excl. 19) | Bridged items: %d (%d span >1 session)\n",
            merge_report$n_countries, merge_report$n_sessions,
            merge_report$session_range[1], merge_report$session_range[2],
            merge_report$n_bridged_items, merge_report$n_multises_bridges))
cat(sprintf("Voeten benchmark scores matched: %d / %d (%.2f%%)\n",
            merge_report$voeten_scores_matched, merge_report$voeten_scores_total,
            100 * merge_report$voeten_scores_matched / merge_report$voeten_scores_total))
cat("\nSpecification row & modeled-absence counts:\n")
print(merge_report$spec_counts)
cat("\nAbsence breakdown by era:\n")
print(merge_report$abs_breakdown_by_era)

unga_bundle <- list(
  votes_long    = votes_all,
  items         = items_tbl,
  countries     = countries_tbl,
  sessions      = session_map,
  active_panel  = active_panel,
  voeten_scores = voeten_scores,
  merge_report  = merge_report
)

saveRDS(unga_bundle, out_path, compress = "xz")
cat(sprintf("\nSaved merged UNGA dataset to %s (%.1f MB)\n",
            out_path, file.size(out_path) / 1e6))
