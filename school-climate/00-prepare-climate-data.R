################################################################################
##
## [ PROJ ] < STAC / CCSPP APR >
## [ FILE ] < 00-prepare-climate-data.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 9/29/26 >
##
################################################################################

#Goal: Shared data-prep script for the School Climate + Capacity-Building
#Strategies dashboard. Reads the raw Qualtrics export from Box, cleans it,
#and builds the two data frames the dashboard needs:
#
#   school_climate_long  - one row per school x CBS strategy (5 rows/school)
#   phase_definitions    - the phase-of-growth definition text for each
#                           strategy x phase combination (from the actual
#                           survey question wording), for hover tooltips
#
#This script has NO file-write side effects -- it only creates the two data
#frames above in whatever environment sources it. It is used two ways:
#   1. school-climate-dashboard.qmd sources this directly in an {r} chunk
#      and hands the results to Observable JS via ojs_define(), so the
#      dashboard always renders from a fresh pull of the data -- no manual
#      export/copy step needed.
#   2. 05-export-for-dashboard.R sources this and then writes the two data
#      frames out as CSVs, for anyone who wants flat files (e.g. to load
#      into Tableau or Excel) instead of / in addition to the Quarto page.

################################################################################

## ---------------------------
## libraries
## ---------------------------
library(tidyverse)
library(janitor)
library(readxl)

## ---------------------------
## directory paths
## ---------------------------

#resolve the current user's home folder, then locate Box Drive -- its mount
#point differs by OS/version, so try the common locations and use whichever
#one actually exists on this machine
user_home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else Sys.getenv("HOME")

user_home <- gsub("\\\\", "/", user_home)

box_candidates <- file.path(user_home, c(
  "Box",                              # Windows, and older Mac Box Drive
  "Library/CloudStorage/Box-Box",     # newer Mac Box Drive
  "Library/CloudStorage/Box"          # newer Mac Box Drive, alternate naming
))

box_root <- box_candidates[dir.exists(box_candidates)][1]

if (is.na(box_root)) {
  stop("Could not find your Box Drive folder in any of the usual locations. ",
       "Check that Box Drive is installed and synced, or set `data_dir` ",
       "manually below.")
}

apr_dir <- file.path(box_root, "UCLA Center for Community Schooling - STAC",
                     "APR", "APR Analysis", "2026")

data_dir <- file.path(apr_dir, "data", "cleaned dataset")

apr_file <- "APR_2025-2026_0901_deduped.xlsx"

## ---------------------------
## helper functions & strings
## ---------------------------

split_qualtrics_header <- function(raw_all) {
  qid_row  <- as.character(raw_all[1, ])
  text_row <- as.character(raw_all[2, ])

  names(raw_all) <- qid_row
  raw_all <- raw_all %>% clean_names()

  codebook <- tibble(variable = names(raw_all), qid = qid_row, question_text = text_row)
  data <- raw_all[-c(1, 2), ]

  list(data = data, codebook = codebook)
}

phase_levels <- c("Visioning", "Engaging", "Transforming")

extract_phase <- function(x) {
  lvl <- str_extract(x, "^(Visioning|Engaging|Transforming)")
  factor(lvl, levels = phase_levels, ordered = TRUE)
}

# Same idea as extract_phase(), but keeps the descriptive sentence that
# follows the phase label -- this is the actual survey wording used as the
# dashboard's tooltip "definition" text, not summarized/rewritten.
extract_phase_definition <- function(x) {
  str_trim(str_remove(x, "^(Visioning|Engaging|Transforming)\\s*"))
}

extract_school_cds <- function(school_field) {
  m <- str_match(school_field, "^(.*) - (\\d{1,2}) (\\d{4,5}) (\\d{6,7})$")
  tibble(
    school_name   = str_trim(m[, 2]),
    county_code   = str_pad(m[, 3], width = 2, side = "left", pad = "0"),
    district_code = str_pad(m[, 4], width = 5, side = "left", pad = "0"),
    school_code   = str_pad(m[, 5], width = 7, side = "left", pad = "0")
  ) %>%
    mutate(cds_code = str_c(county_code, district_code, school_code))
}

climate_levels <- c("Strongly disagree", "Somewhat disagree",
                     "Neither agree nor disagree", "Somewhat agree",
                     "Strongly agree")

strategy_labels <- c(
  phase_shared_commitment          = "Shared Commitment, Understanding and Priorities",
  phase_community_based_learning   = "Centering Community-Based Learning",
  phase_collaborative_leadership   = "Collaborative Leadership",
  phase_sustaining_staff_resources = "Sustaining Staff and Resources",
  phase_strategic_partnerships     = "Strategic Community Partnerships"
)

strategy_qids <- c(
  phase_shared_commitment          = "qid82",
  phase_community_based_learning   = "qid85",
  phase_collaborative_leadership   = "qid90",
  phase_sustaining_staff_resources = "qid93",
  phase_strategic_partnerships     = "qid96"
)

## ---------------------------
## load & inspect data
## ---------------------------

raw_all <- read_excel(file.path(data_dir, apr_file), col_names = FALSE)

split    <- split_qualtrics_header(raw_all)
apr_raw  <- split$data

## -----------------------------------------------------------------------------
## Part 1 - Clean data
## -----------------------------------------------------------------------------

apr <- apr_raw %>%
  mutate(
    region = qid143_1,
    lea    = qid143_2,
    cohort = factor(qid143_3, levels = paste("Cohort", 1:4)),
    school_field = qid143_4
  ) %>%
  bind_cols(extract_school_cds(.$qid143_4)) %>%
  mutate(
    climate_tracks_data = case_when(
      qid137 == "Yes" ~ "Yes",
      qid137 == "No"  ~ "No",
      TRUE ~ NA_character_
    ),
    climate_improved = factor(qid171, levels = climate_levels, ordered = TRUE),
    climate_improved_num = as.integer(climate_improved),
    climate_agree3 = case_when(
      climate_improved_num %in% 4:5 ~ "Agree",
      climate_improved_num == 3     ~ "Neutral",
      climate_improved_num %in% 1:2 ~ "Disagree",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    phase_shared_commitment          = extract_phase(qid82),
    phase_community_based_learning   = extract_phase(qid85),
    phase_collaborative_leadership   = extract_phase(qid90),
    phase_sustaining_staff_resources = extract_phase(qid93),
    phase_strategic_partnerships     = extract_phase(qid96)
  ) %>%
  filter(!is.na(cohort), !is.na(region), !is.na(cds_code))

## -----------------------------------------------------------------------------
## Part 2 - Long-format: one row per school x CBS strategy
## -----------------------------------------------------------------------------
## "Null" = school did not answer that particular strategy's phase question.

school_climate_long <- apr %>%
  select(cds_code, school_name, lea, cohort, region,
         climate_tracks_data, climate_improved, climate_improved_num, climate_agree3,
         all_of(names(strategy_labels))) %>%
  pivot_longer(
    cols = all_of(names(strategy_labels)),
    names_to = "strategy_var",
    values_to = "phase"
  ) %>%
  mutate(
    strategy = strategy_labels[strategy_var],
    phase = ifelse(is.na(as.character(phase)), "Null", as.character(phase))
  ) %>%
  select(-strategy_var) %>%
  arrange(school_name, strategy)

## -----------------------------------------------------------------------------
## Part 3 - Phase definitions lookup (actual survey wording, for tooltips)
## -----------------------------------------------------------------------------

phase_definitions <- map2_dfr(names(strategy_qids), strategy_qids, function(var, qid) {
  apr_raw %>%
    distinct(.data[[qid]]) %>%
    filter(!is.na(.data[[qid]]), .data[[qid]] != "None") %>%
    transmute(
      strategy   = strategy_labels[[var]],
      phase      = extract_phase(.data[[qid]]),
      definition = extract_phase_definition(.data[[qid]])
    )
}) %>%
  filter(!is.na(phase)) %>%
  distinct(strategy, phase, .keep_all = TRUE)

#add a generic "Null" row per strategy so every strategy x phase combo the
#dashboard can show has a definition to display
phase_definitions <- phase_definitions %>%
  bind_rows(
    tibble(
      strategy = unname(strategy_labels),
      phase = "Null",
      definition = "This school did not answer the phase-of-growth question for this strategy."
    )
  ) %>%
  arrange(strategy, factor(phase, levels = c("Visioning", "Engaging", "Transforming", "Null")))

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
## After sourcing, the objects `school_climate_long` and `phase_definitions`
## are available in the calling environment.
