# build-data.R
# ---------------------------------------------------------------------------
# Data pipeline for the static Quarto site.
#
# This script does the heavy lifting ONCE, at build time (locally or in CI):
#   1. fetches the live NHS Scotland open data from the CKAN API
#   2. wrangles + PRE-AGGREGATES it to the exact grain each chart needs
#      (keeping the published "All" specialties total)
#   3. writes compact JSON into site/data/ for the Quarto dashboard to read
#
# Because all aggregation happens here, the published site is fully static:
# the browser only ever *filters* pre-computed rows — no R server required.
#
# To extend the site to another tab, add a new section following the
# `waiting_distribution` example below and write another JSON file.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(lubridate)
  library(janitor)
  library(jsonlite)
  library(phsmethods)
})

# Resolve output dir relative to this script's location so it works from
# anywhere (CI runs it from the repo root).
out_dir <- file.path("site", "data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- Network helpers --------------------------------------------------------
# The NHS open-data API occasionally drops a connection mid-download, so wrap
# every network call in a retry with exponential backoff. This keeps the
# weekly scheduled build resilient to transient API hiccups.
with_retry <- function(fn, tries = 5, wait = 5) {
  for (i in seq_len(tries)) {
    result <- tryCatch(fn(), error = function(e) e)
    if (!inherits(result, "error")) return(result)
    if (i == tries) stop(result)
    message(sprintf("  attempt %d/%d failed (%s) — retrying in %ds",
                    i, tries, conditionMessage(result), wait))
    Sys.sleep(wait)
    wait <- wait * 2
  }
}

get_ckan_url <- function(resource_id) {
  api_url <- paste0(
    "https://www.opendata.nhs.scot/api/3/action/resource_show?id=",
    resource_id
  )
  with_retry(function() fromJSON(api_url)$result$url)
}

# Resolve a CKAN resource and read it as a CSV, retrying transient failures.
read_ckan_csv <- function(resource_id) {
  with_retry(function() read_csv(get_ckan_url(resource_id), show_col_types = FALSE))
}

# --- Health board lookup ---------------------------------------------------
# The original Shiny app's `area_lookup` mapped NHS geography codes to names.
# phsmethods::match_area() does exactly that, so we use it directly (this is
# the faithful, auto-maintained equivalent). match_area() returns NA for the
# Scotland country code, so we special-case it, and fall back to the raw code
# for anything unmatched rather than silently dropping rows.
add_area_name <- function(df, code_col = "hbt") {
  df %>%
    mutate(
      hb_name = if_else(
        .data[[code_col]] == "S92000003",
        "Scotland",
        suppressWarnings(match_area(.data[[code_col]]))
      ),
      # A national board, not an area, so match_area() doesn't know it
      hb_name = if_else(.data[[code_col]] == "SB0801", "Golden Jubilee", hb_name),
      hb_name = coalesce(hb_name, .data[[code_col]])
    )
}

write_data <- function(df, name) {
  path <- file.path(out_dir, paste0(name, ".json"))
  write_json(df, path, dataframe = "rows", auto_unbox = TRUE, na = "null")
  message(sprintf("wrote %s (%d rows)", path, nrow(df)))
}

# --- Specialty lookup ------------------------------------------------------
# The lookup has no entry for Z9, the published "all specialties" total, so add
# it. "All" then comes straight from the source instead of being added up here.
specialty_lookup <- read_ckan_csv("6f2e3da0-b1b5-46cc-ac04-78495daedfa3") %>%
  clean_names() %>%
  filter(specialty != "Z9") %>%
  add_row(specialty = "Z9", specialty_name = "All")

# Stop the build, rather than publish wrong figures, if any group lacks its total
check_totals <- function(df, is_total, ...) {
  missing <- df %>%
    group_by(...) %>%
    summarise(totals = sum({{ is_total }}), .groups = "drop") %>%
    filter(totals == 0)
  if (nrow(missing) > 0) stop(nrow(missing), " groups have no published total row")
  df
}

# ===========================================================================
# Waiting Profile tab  (ongoing waits / stage of treatment)
# ===========================================================================
message("Building waiting profile data ...")

raw <- read_ckan_csv("093f04a5-bb8f-4ce6-9016-d4fa0a912630") %>%
  clean_names() %>%
  mutate(month_date = ymd(as.character(month_end))) %>%
  filter(month_date >= ymd("2019-01-01")) %>%
  add_area_name("hbt") %>%
  left_join(specialty_lookup, by = c("specialty" = "specialty")) %>%
  filter(!is.na(specialty_name)) %>%
  check_totals(specialty == "Z9", hbt, patient_type, month_date) %>%
  mutate(
    w1 = less_than4week_wait + x4to8week_wait + x8to12week_wait +
      x12to16week_wait + x16to20week_wait + x20to24week_wait,
    w2 = x24to28week_wait + x28to32week_wait + x32to36week_wait +
      x36to40week_wait + x40to44week_wait + x44to48week_wait + x48to52week_wait,
    w3 = x52to65week_wait + x65to78week_wait,
    w4 = x78to91week_wait + x91to104week_wait + x104to117week_wait +
      x117to130week_wait + x130to143week_wait + x143to156week_wait +
      over156week_wait
  ) %>%
  # Blank means "not available" in the source, so drop it: summing would show 0
  filter(!is.na(w1 + w2 + w3 + w4))

# Some datasets don't carry patient_type; guard against that.
if (!"patient_type" %in% names(raw)) raw$patient_type <- "All"

# Aggregate to (board, patient type, specialty, month). Both "General Surgery"
# and "General Surgery (excl Vascular)" stay: most boards use one or the other.
by_specialty <- raw %>%
  group_by(hb_name, patient_type, spec = specialty_name, date = month_date) %>%
  summarise(across(c(w1, w2, w3, w4), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

waiting_profile <- by_specialty %>%
  transmute(
    hb = hb_name,
    ptype = patient_type,
    spec,
    date = format(date, "%Y-%m-%d"),
    w1 = round(w1), w2 = round(w2), w3 = round(w3), w4 = round(w4)
  ) %>%
  arrange(hb, ptype, spec, date)

write_data(waiting_profile, "waiting_profile")

# ===========================================================================
# Balance tab  (additions to / removals from the waiting list)
# ===========================================================================
message("Building balance data ...")

bal_cols <- c("additions", "removals", "attended", "referred_back_to_gp",
              "transferred", "treatment_no_longer_required", "other_reasons")

raw_bal <- read_ckan_csv("10dd6ca4-1868-464c-8d20-7f9261070484") %>%
  clean_names() %>%
  mutate(date = ymd(as.character(quarter_ending))) %>%
  filter(date >= ymd("2019-01-01")) %>%
  add_area_name("hbt") %>%
  left_join(specialty_lookup, by = c("specialty" = "specialty")) %>%
  filter(!is.na(specialty_name)) %>%
  check_totals(specialty == "Z9", hbt, patient_type, date) %>%
  # Blank means "not available" in the source, so drop it: summing would show 0
  filter(!is.na(additions), !is.na(removals))

if (!"patient_type" %in% names(raw_bal)) raw_bal$patient_type <- "All"

bal_by_specialty <- raw_bal %>%
  group_by(hb_name, patient_type, spec = specialty_name, date) %>%
  summarise(across(all_of(bal_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

balance <- bal_by_specialty %>%
  transmute(
    hb = hb_name,
    ptype = patient_type,
    spec,
    date = format(date, "%Y-%m-%d"),
    add = round(additions),
    rem = round(removals),
    bal = round(additions - removals),
    attended = round(attended),
    referred = round(referred_back_to_gp),
    transferred = round(transferred),
    notreat = round(treatment_no_longer_required),
    other = round(other_reasons)
  ) %>%
  arrange(hb, ptype, spec, date)

write_data(balance, "balance")

# ===========================================================================
# 12-week Target Performance  (completed waits / stage of treatment)
# ===========================================================================
message("Building 12-week target data ...")

raw_wt <- read_ckan_csv("4c091d26-1492-41e5-9577-832cbc1cd4cf") %>%
  clean_names() %>%
  rename(waited_over_12_weeks = waited_over12weeks) %>%
  mutate(date = ymd(as.character(quarter_ending))) %>%
  filter(date >= ymd("2019-01-01")) %>%
  filter(!is.na(number_seen)) %>%
  add_area_name("hbt") %>%
  left_join(specialty_lookup, by = c("specialty" = "specialty")) %>%
  filter(!is.na(specialty_name)) %>%
  check_totals(specialty == "Z9", hbt, patient_type, date)

if (!"patient_type" %in% names(raw_wt)) raw_wt$patient_type <- "All"

summarise_target <- function(df, ...) {
  df %>%
    group_by(...) %>%
    summarise(
      seen   = sum(number_seen, na.rm = TRUE),
      over12 = sum(waited_over_12_weeks, na.rm = TRUE),
      # weighted by number seen, matching the Shiny app's weighted.mean()
      median = weighted.mean(median, number_seen, na.rm = TRUE),
      p90    = weighted.mean(x90th_percentile, number_seen, na.rm = TRUE),
      .groups = "drop"
    )
}

wt_by_specialty <- summarise_target(raw_wt, hb_name, patient_type,
                                    spec = specialty_name, date)

target12 <- wt_by_specialty %>%
  transmute(
    hb = hb_name,
    ptype = patient_type,
    spec,
    date = format(date, "%Y-%m-%d"),
    seen = round(seen),
    over12 = round(over12),
    within12 = round(seen - over12),
    median = ifelse(is.nan(median), NA, round(median)),
    p90 = ifelse(is.nan(p90), NA, round(p90))
  ) %>%
  arrange(hb, ptype, spec, date)

write_data(target12, "target12")

# ===========================================================================
# Diagnostic Waits
# ===========================================================================
message("Building diagnostic waits data ...")

raw_diag <- read_ckan_csv("10dfe6f3-32de-4039-84c2-7e7794a06b31") %>%
  clean_names() %>%
  rename(waiting_time_category = waiting_time, number_waiting = number_on_list) %>%
  mutate(
    date = ymd(as.character(month_ending)),
    waiting_time_group = case_when(
      waiting_time_category %in% c("0-7 days", "8-14 days", "15-21 days", "22-28 days") ~ "0 to 4 weeks",
      waiting_time_category %in% c("29-35 days", "36-42 days", "43-49 days", "50-56 days") ~ "4 to 8 weeks",
      waiting_time_category %in% c("57-63 days", "64-70 days", "71-77 days", "78-84 days", "85-91 days", "92-182 days") ~ "8 to 26 weeks",
      waiting_time_category %in% c("183-273 days", "274-364 days") ~ "6 to 12 months",
      waiting_time_category == "365 days and over" ~ "Over 1 year",
      TRUE ~ "Other"
    )
  ) %>%
  filter(date >= ymd("2020-10-01")) %>%
  add_area_name("hbt")

# Board-level totals (exclude any country row, then synthesise Scotland)
diag_board <- raw_diag %>%
  filter(hb_name != "Scotland") %>%
  group_by(hb_name, diagnostic_test_type, diagnostic_test_description,
           date, waiting_time_group) %>%
  summarise(n = sum(number_waiting, na.rm = TRUE), .groups = "drop")

diag_scot <- diag_board %>%
  group_by(diagnostic_test_type, diagnostic_test_description, date, waiting_time_group) %>%
  summarise(n = sum(n, na.rm = TRUE), .groups = "drop") %>%
  mutate(hb_name = "Scotland")

diagnostics <- bind_rows(diag_board, diag_scot) %>%
  transmute(
    hb = hb_name,
    type = diagnostic_test_type,
    desc = diagnostic_test_description,
    date = format(date, "%Y-%m-%d"),
    grp = waiting_time_group,
    n = round(n)
  ) %>%
  arrange(hb, type, desc, date)

write_data(diagnostics, "diagnostics")

# ===========================================================================
# Cancer Waiting Times (31-day and 62-day standards)
# ===========================================================================
message("Building cancer waits data ...")

quarter_to_date <- function(q) {
  ymd(paste0(
    str_sub(q, 1, 4),
    case_when(
      str_sub(q, -2) == "Q1" ~ "-03-31",
      str_sub(q, -2) == "Q2" ~ "-06-30",
      str_sub(q, -2) == "Q3" ~ "-09-30",
      str_sub(q, -2) == "Q4" ~ "-12-31"
    )
  ))
}

# Aggregate a cancer dataset to (board, quarter) % treated within standard.
# `code_col` is the geography column; `ref_col`/`within_col` the count columns.
build_cancer <- function(resource_id, code_col, ref_col, within_col) {
  raw <- read_ckan_csv(resource_id) %>%
    clean_names() %>%
    add_area_name(code_col) %>%
    filter(!is.na(hb_name), hb_name != "Scotland") %>%
    # Each board also has a row per cancer type; adding those would double count
    check_totals(cancer_type == "All Cancer Types", hb_name, quarter) %>%
    filter(cancer_type == "All Cancer Types")

  board <- raw %>%
    group_by(hb_name, quarter) %>%
    summarise(
      referrals = sum(.data[[ref_col]], na.rm = TRUE),
      within    = sum(.data[[within_col]], na.rm = TRUE),
      .groups = "drop"
    )

  scotland <- board %>%
    group_by(quarter) %>%
    summarise(referrals = sum(referrals), within = sum(within), .groups = "drop") %>%
    mutate(hb_name = "Scotland")

  bind_rows(board, scotland) %>%
    transmute(
      hb = hb_name,
      date = format(quarter_to_date(quarter), "%Y-%m-%d"),
      pct = ifelse(referrals > 0, round(within / referrals * 100, 1), NA),
      referrals = round(referrals)
    ) %>%
    arrange(hb, date)
}

cancer31 <- build_cancer(
  "58527343-a930-4058-bf9e-3c6e5cb04010", "hbt",
  "number_of_eligible_referrals31day_standard",
  "number_of_eligible_referrals_treated_within31days"
)
write_data(cancer31, "cancer31")

cancer62 <- build_cancer(
  "23b3bbf7-7a37-4f86-974b-6360d6748e08", "hb",
  "number_of_eligible_referrals62day_standard",
  "number_of_eligible_referrals_treated_within62days"
)
write_data(cancer62, "cancer62")

# ===========================================================================
# A&E Waits (weekly attendances and 4/8/12-hour waits by treatment location)
# ===========================================================================
message("Building A&E waits data ...")

hospital_lookup <- read_ckan_csv("c698f450-eeed-41a0-88f7-c1e40a568acc") %>%
  clean_names() %>%
  select(hospital_code, hospital_name)

raw_ae <- read_ckan_csv("a5f7ca94-c810-41b5-a7c9-25c18d43e5a4") %>%
  clean_names() %>%
  filter(attendance_category == "All") %>%
  mutate(week_ending = ymd(as.character(week_ending_date))) %>%
  add_area_name("hbt") %>%
  filter(!is.na(hb_name), hb_name != "Scotland") %>%
  left_join(hospital_lookup, by = c("treatment_location" = "hospital_code")) %>%
  mutate(hospital_name = coalesce(hospital_name, treatment_location))

ae <- raw_ae %>%
  group_by(hb_name, hospital_name, week_ending) %>%
  summarise(
    attendances = sum(number_of_attendances_episode, na.rm = TRUE),
    within4     = sum(number_within4hours_episode, na.rm = TRUE),
    over4       = sum(number_over4hours_episode, na.rm = TRUE),
    over8       = sum(number_over8hours_episode, na.rm = TRUE),
    over12      = sum(number_over12hours_episode, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  transmute(
    hb = hb_name,
    loc = hospital_name,
    date = format(week_ending, "%Y-%m-%d"),
    att = round(attendances),
    p4  = ifelse(attendances > 0, round(within4 / attendances * 100, 1), NA),
    p48 = ifelse(attendances > 0, round((over4 - over8) / attendances * 100, 1), NA),
    p812 = ifelse(attendances > 0, round((over8 - over12) / attendances * 100, 1), NA),
    p12 = ifelse(attendances > 0, round(over12 / attendances * 100, 1), NA)
  ) %>%
  arrange(hb, loc, date)

write_data(ae, "ae")

message("Done.")
