################################################################################
##
## [ PROJ ] < STAC / CCSPP APR >
## [ FILE ] < 03-school-climate-analysis.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 9/21/26 >
##
################################################################################

#Goal: Examine the School Climate Measure ("Our school climate has improved
#since we started implementing the CCSPP") from the Site/School-level APR
#survey, broken out by CCSPP Cohort and Region, and compared against the
#Capacity-Building Strategies (CBS) phase-of-growth items -- including
#"Centering Community-Based Learning" (CBL) specifically. Exports summary
#tables and graphs styled to match the stac-apr-site color palette.

#Data source note: the LEA-level APR file (APR_LEA_2025-2026...) does NOT
#contain a School Climate measure -- that section (QID137/QID171/QID172,
#"d. School Climate Measure") only exists on the Site/School-level APR file
#(APR_2025-2026_0901_deduped.xlsx), which is what this script reads. The
#Site-level file also repeats the 5 CBS phase-of-growth items, so cohort/
#region/CBS/climate can all be analyzed together at the school level without
#needing to merge in the LEA file.

################################################################################

## ---------------------------
## libraries
## ---------------------------
library(tidyverse)
library(janitor)
library(readxl)
library(scales)

## ---------------------------
## directory paths
## ---------------------------

#see current directory
getwd()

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
       "Check that Box Drive is installed and synced, or set `data_dir`/",
       "`export_dir` manually below.")
}

apr_dir <- file.path(box_root, "UCLA Center for Community Schooling - STAC",
                     "APR", "APR Analysis", "2026")

data_dir   <- file.path(apr_dir, "data", "cleaned dataset")
#export_dir <- file.path(apr_dir, "output")

apr_file <- "APR_2025-2026_0901_deduped.xlsx"

## ---------------------------
## helper functions & strings
## ---------------------------

# Qualtrics exports two header rows: QID variable names, then the full
# question text. This splits a "col_names = FALSE" read into (1) a codebook
# of question text and (2) the actual data, with clean_names() applied to
# the QID row so downstream code can refer to readable column names.
split_qualtrics_header <- function(raw_all) {

  qid_row  <- as.character(raw_all[1, ])
  text_row <- as.character(raw_all[2, ])

  names(raw_all) <- qid_row
  raw_all <- raw_all %>% clean_names()

  codebook <- tibble(
    variable      = names(raw_all),
    qid           = qid_row,
    question_text = text_row
  )

  data <- raw_all[-c(1, 2), ]

  list(data = data, codebook = codebook)
}

# The three CBS phase-of-growth questions all encode the phase as a prefix
# glued directly onto the descriptive sentence (e.g. "EngagingWe have..." or
# "Transforming We have..." -- spacing is inconsistent in the raw export).
# This pulls out just the phase label as an ordered factor.
phase_levels <- c("Visioning", "Engaging", "Transforming")

extract_phase <- function(x) {
  lvl <- str_extract(x, "^(Visioning|Engaging|Transforming)")
  factor(lvl, levels = phase_levels, ordered = TRUE)
}

# Splits the "<School Name> - <county> <district> <school>" school-identifier
# field into a name + zero-padded CDS code, mirroring the add_cds_code()
# helper from 02-merge-data-generic.R.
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

## STAC / UCLA brand palette --------------------------------------------
## Pulled from stac-apr-site's styles.css / brand.yml so exported charts
## match the live site.

stac_teal       <- "#097691"
stac_dark_teal  <- "#27475C"
stac_green      <- "#5CBC5A"
stac_blue_1     <- "#1D6EA5"
stac_blue_2     <- "#005DAA"   # site primary
ucla_blue       <- "#2774AE"
ucla_gold       <- "#FFD100"
ucla_dark_blue  <- "#003B5C"
ucla_light_blue <- "#DAEBFE"
stac_cyan       <- "#0DB0D8"
stac_gray       <- "#7F7F7F"

# Sequential: growth phase (Visioning -> Engaging -> Transforming)
phase_pal <- c(Visioning = ucla_gold, Engaging = stac_teal, Transforming = stac_green)

# Diverging: 5-point climate agreement scale. The site's own palette
# deliberately avoids red (styles.css maps "danger" to gray, not red), so the
# "disagree" end is anchored in the dark/neutral tones instead.
climate_levels <- c("Strongly disagree", "Somewhat disagree",
                     "Neither agree nor disagree", "Somewhat agree",
                     "Strongly agree")

climate_pal <- c(
  "Strongly disagree"          = ucla_dark_blue,
  "Somewhat disagree"          = stac_blue_1,
  "Neither agree nor disagree" = stac_gray,
  "Somewhat agree"             = stac_cyan,
  "Strongly agree"             = stac_green
)

# Qualitative: Cohort (4 levels) / Region (8 levels)
cohort_pal <- c("Cohort 1" = stac_blue_2, "Cohort 2" = stac_teal,
                "Cohort 3" = ucla_gold,   "Cohort 4" = stac_green)

region_pal_vec <- c(stac_blue_2, stac_teal, ucla_gold, stac_green,
                     ucla_blue, stac_dark_teal, stac_cyan, stac_gray)

# ggplot theme matching site typography/branding -------------------------
theme_stac <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", color = stac_dark_teal, size = rel(1.15)),
      plot.subtitle   = element_text(color = stac_gray),
      axis.title      = element_text(color = stac_dark_teal),
      axis.text       = element_text(color = "grey30"),
      legend.title    = element_text(color = stac_dark_teal, face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", color = "white"),
      strip.background = element_rect(fill = stac_dark_teal, color = NA)
    )
}

## ---------------------------
## load & inspect data
## ---------------------------

#Download/refresh the dataset from Qualtrics before running this script.
#Please review README.qmd in the main repository
#(https://github.com/uclacommschool/stac-apr-site)

raw_all <- read_excel(file.path(data_dir, apr_file), col_names = FALSE)

split   <- split_qualtrics_header(raw_all)
apr_raw <- split$data
codebook <- split$codebook

#check
dim(apr_raw)
count(apr_raw, qid143_3)

## -----------------------------------------------------------------------------
## Part 1 - Clean Data
## -----------------------------------------------------------------------------

apr <- apr_raw %>%
  # identifiers -----------------------------------------------------------
  mutate(
    region = factor(qid143_1),
    lea    = qid143_2,
    cohort = factor(qid143_3, levels = paste("Cohort", 1:4)),
    school_field = qid143_4
  ) %>%
  bind_cols(extract_school_cds(.$qid143_4)) %>%
  # School Climate Measure (Part 3d of the APR) ----------------------------
  mutate(
    climate_tracks_data = case_when(
      qid137 == "Yes" ~ "Yes",
      qid137 == "No"  ~ "No",
      TRUE ~ NA_character_
    ),
    climate_improved      = factor(qid171, levels = climate_levels, ordered = TRUE),
    climate_improved_num  = as.integer(climate_improved)
  ) %>%
  # Capacity-Building Strategies phase-of-growth items ---------------------
  mutate(
    phase_shared_commitment     = extract_phase(qid82),
    phase_community_based_learning = extract_phase(qid85),   # <- CBL
    phase_collaborative_leadership = extract_phase(qid90),
    phase_sustaining_staff_resources = extract_phase(qid93),
    phase_strategic_partnerships = extract_phase(qid96),

    phase_shared_commitment_num       = as.integer(phase_shared_commitment),
    phase_community_based_learning_num = as.integer(phase_community_based_learning),
    phase_collaborative_leadership_num = as.integer(phase_collaborative_leadership),
    phase_sustaining_staff_resources_num = as.integer(phase_sustaining_staff_resources),
    phase_strategic_partnerships_num  = as.integer(phase_strategic_partnerships)
  )

# Composite CBS score = mean of all 5 individual strategy scores (1-3 scale),
# per user request each strategy (incl. CBL) is ALSO reported on its own below.
apr <- apr %>%
  rowwise() %>%
  mutate(
    cbs_composite_num = mean(
      c(phase_shared_commitment_num, phase_community_based_learning_num,
        phase_collaborative_leadership_num, phase_sustaining_staff_resources_num,
        phase_strategic_partnerships_num),
      na.rm = TRUE
    )
  ) %>%
  ungroup() %>%
  mutate(cbs_composite_num = ifelse(is.nan(cbs_composite_num), NA, cbs_composite_num))

#keep only responses with a usable region/cohort/school identifier
apr <- apr %>% filter(!is.na(cohort), !is.na(region), !is.na(cds_code))

#check
check_cohort <- apr %>% count(cohort)
check_region <- apr %>% count(region)
check_climate_missing <- apr %>% count(is.na(climate_improved_num))

## -----------------------------------------------------------------------------
## Part 2 - Analysis Variables / Long-format helpers
## -----------------------------------------------------------------------------

# Long-format table of all 5 CBS strategies (incl. CBL) for faceted plots and
# for computing per-strategy summaries in one pass.
strategy_labels <- c(
  phase_shared_commitment           = "Shared Commitment, Understanding\n& Priorities",
  phase_community_based_learning    = "Centering Community-Based\nLearning (CBL)",
  phase_collaborative_leadership    = "Collaborative Leadership",
  phase_sustaining_staff_resources  = "Sustaining Staff\n& Resources",
  phase_strategic_partnerships      = "Strategic Community\nPartnerships"
)

apr_long_strategies <- apr %>%
  select(cds_code, cohort, region, climate_improved_num,
         all_of(names(strategy_labels))) %>%
  pivot_longer(
    cols = all_of(names(strategy_labels)),
    names_to = "strategy",
    values_to = "phase"
  ) %>%
  mutate(
    strategy = recode(strategy, !!!strategy_labels),
    strategy = factor(strategy, levels = strategy_labels),
    phase_num = as.integer(phase)
  ) %>%
  filter(!is.na(phase))

## -----------------------------------------------------------------------------
## Part 3 - School Climate by Cohort (and Region)
## -----------------------------------------------------------------------------

## Table 3.1 - Climate agreement summary by Cohort -----------------------
tbl_climate_cohort <- apr %>%
  filter(!is.na(climate_improved_num)) %>%
  group_by(cohort) %>%
  summarise(
    n_schools    = n(),
    mean_climate = mean(climate_improved_num),
    pct_agree    = mean(climate_improved_num >= 4) * 100,   # somewhat + strongly agree
    .groups = "drop"
  )

print(tbl_climate_cohort)

## Plot 3.1 - 100% stacked distribution of climate agreement by Cohort ---
plot_climate_cohort <- apr %>%
  filter(!is.na(climate_improved)) %>%
  count(cohort, climate_improved) %>%
  group_by(cohort) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = cohort, y = pct, fill = climate_improved)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = climate_pal, name = NULL,
                     guide = guide_legend(nrow = 2)) +
  labs(
    title = "\"Our school climate has improved since implementing CCSPP\"",
    subtitle = "School-reported agreement, by CCSPP Cohort",
    x = NULL, y = "Share of schools"
  ) +
  theme_stac()

print(plot_climate_cohort)

## Table/Plot 3.2 - Same, by Region --------------------------------------
tbl_climate_region <- apr %>%
  filter(!is.na(climate_improved_num)) %>%
  group_by(region) %>%
  summarise(
    n_schools    = n(),
    mean_climate = mean(climate_improved_num),
    pct_agree    = mean(climate_improved_num >= 4) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(mean_climate))

print(tbl_climate_region)

plot_climate_region <- tbl_climate_region %>%
  mutate(region = fct_reorder(region, mean_climate)) %>%
  ggplot(aes(x = region, y = mean_climate, fill = region)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = number(mean_climate, accuracy = 0.01)),
            hjust = -0.15, color = stac_dark_teal, size = 3.4) +
  scale_fill_manual(values = region_pal_vec) +
  coord_flip(clip = "off") +
  scale_y_continuous(limits = c(0, 5), expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Mean School Climate agreement score by Region",
    subtitle = "1 = Strongly disagree ... 5 = Strongly agree",
    x = NULL, y = "Mean climate score"
  ) +
  theme_stac() +
  theme(legend.position = "none")

print(plot_climate_region)

## Table/Plot 3.3 - Does the school currently track climate data? --------
tbl_climate_tracking_cohort <- apr %>%
  filter(!is.na(climate_tracks_data)) %>%
  group_by(cohort) %>%
  summarise(
    n_schools   = n(),
    pct_tracks  = mean(climate_tracks_data == "Yes") * 100,
    .groups = "drop"
  )

print(tbl_climate_tracking_cohort)

plot_climate_tracking_cohort <- tbl_climate_tracking_cohort %>%
  ggplot(aes(x = cohort, y = pct_tracks, fill = cohort)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_tracks), "%")),
            vjust = -0.5, color = stac_dark_teal, fontface = "bold") +
  scale_fill_manual(values = cohort_pal) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Schools that currently collect data & track progress on school climate",
    x = NULL, y = "% of schools tracking climate data"
  ) +
  theme_stac()

print(plot_climate_tracking_cohort)

## -----------------------------------------------------------------------------
## Part 4 - School Climate vs. Capacity-Building Strategies (incl. CBL)
## -----------------------------------------------------------------------------

## Table 4.1 - Correlation between Climate and each CBS strategy ---------
cbs_vars <- c("cbs_composite_num", names(strategy_labels) %>% paste0("_num"))
cbs_var_labels <- c("CBS composite (all 5 strategies)", unname(strategy_labels))

tbl_climate_cbs_corr <- map2_dfr(cbs_vars, cbs_var_labels, function(v, lbl) {
  d <- apr %>% select(climate_improved_num, val = all_of(v)) %>% drop_na()
  tibble(
    strategy   = str_replace_all(lbl, "\n", " "),
    n          = nrow(d),
    spearman_r = suppressWarnings(cor(d$climate_improved_num, d$val, method = "spearman"))
  )
}) %>%
  arrange(desc(spearman_r))

print(tbl_climate_cbs_corr)

## Table 4.2 - Mean climate score by phase, for each strategy incl. CBL --
tbl_climate_by_strategy_phase <- apr_long_strategies %>%
  filter(!is.na(climate_improved_num)) %>%
  group_by(strategy, phase) %>%
  summarise(
    n_schools    = n(),
    mean_climate = mean(climate_improved_num),
    .groups = "drop"
  )

print(tbl_climate_by_strategy_phase)

## Plot 4.1 - Mean climate score by phase, faceted across all 5 strategies
## (CBL is one panel -- directly comparable to the other capacity strategies)
plot_climate_by_strategy_phase <- tbl_climate_by_strategy_phase %>%
  ggplot(aes(x = phase, y = mean_climate, fill = phase)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = number(mean_climate, accuracy = 0.01)),
            vjust = -0.4, size = 3, color = stac_dark_teal) +
  facet_wrap(~ strategy, nrow = 1) +
  scale_fill_manual(values = phase_pal) +
  scale_y_continuous(limits = c(0, 5), expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "School Climate agreement by Capacity-Building Strategies phase of growth",
    subtitle = "Mean \"climate improved\" score (1-5) at each phase, per strategy",
    x = "Phase of growth", y = "Mean climate score"
  ) +
  theme_stac() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

print(plot_climate_by_strategy_phase)

## Plot 4.2 - Climate vs. CBL specifically (as requested) -----------------
plot_climate_by_cbl <- apr %>%
  filter(!is.na(climate_improved_num), !is.na(phase_community_based_learning)) %>%
  ggplot(aes(x = phase_community_based_learning, y = climate_improved_num,
             fill = phase_community_based_learning)) +
  geom_boxplot(alpha = 0.9, width = 0.5, show.legend = FALSE, outlier.alpha = 0.35) +
  scale_fill_manual(values = phase_pal) +
  scale_y_continuous(breaks = 1:5, limits = c(1, 5)) +
  labs(
    title = "School Climate agreement vs. \"Centering Community-Based Learning\" phase",
    x = "Community-Based Learning phase of growth",
    y = "Climate improved (1 = Strongly disagree ... 5 = Strongly agree)"
  ) +
  theme_stac()

print(plot_climate_by_cbl)

## Plot 4.3 - Climate vs. overall CBS composite, with trend line ---------
plot_climate_by_cbs_composite <- apr %>%
  filter(!is.na(climate_improved_num), !is.na(cbs_composite_num)) %>%
  ggplot(aes(x = cbs_composite_num, y = climate_improved_num)) +
  geom_jitter(width = 0.05, height = 0.15, alpha = 0.15, color = stac_blue_1) +
  geom_smooth(method = "lm", se = TRUE, color = stac_green, fill = stac_green) +
  scale_x_continuous(limits = c(1, 3), breaks = 1:3,
                      labels = c("Visioning", "Engaging", "Transforming")) +
  scale_y_continuous(breaks = 1:5, limits = c(1, 5)) +
  labs(
    title = "School Climate agreement vs. overall Capacity-Building Strategies composite",
    x = "CBS composite phase (avg. of all 5 strategies)",
    y = "Climate improved (1-5)"
  ) +
  theme_stac()

print(plot_climate_by_cbs_composite)

## -----------------------------------------------------------------------------
## Part 5 - Other Related Analyses
## -----------------------------------------------------------------------------

## 5.1 - Distribution of every CBS strategy phase (incl. CBL), all at once
plot_all_strategy_phases <- apr_long_strategies %>%
  count(strategy, phase) %>%
  group_by(strategy) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = strategy, y = pct, fill = phase)) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = phase_pal, name = "Phase of growth") +
  labs(
    title = "Phase of growth across all five Capacity-Building Strategies",
    subtitle = "Community-Based Learning shown alongside the other four strategies",
    x = NULL, y = "Share of schools"
  ) +
  theme_stac()

print(plot_all_strategy_phases)

## 5.2 - Does tracking climate data relate to reported climate improvement?
tbl_climate_by_tracking <- apr %>%
  filter(!is.na(climate_improved_num), !is.na(climate_tracks_data)) %>%
  group_by(climate_tracks_data) %>%
  summarise(
    n_schools    = n(),
    mean_climate = mean(climate_improved_num),
    pct_agree    = mean(climate_improved_num >= 4) * 100,
    .groups = "drop"
  )

print(tbl_climate_by_tracking)

## 5.3 - Cohort x Region heatmap of mean climate score --------------------
tbl_climate_cohort_region <- apr %>%
  filter(!is.na(climate_improved_num)) %>%
  group_by(region, cohort) %>%
  summarise(mean_climate = mean(climate_improved_num), n_schools = n(), .groups = "drop")

plot_climate_heatmap <- tbl_climate_cohort_region %>%
  ggplot(aes(x = cohort, y = region, fill = mean_climate)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = number(mean_climate, accuracy = 0.01)),
            color = "white", fontface = "bold", size = 3.3) +
  scale_fill_gradient(low = ucla_light_blue, high = stac_dark_teal,
                       name = "Mean\nclimate\nscore", limits = c(1, 5)) +
  labs(
    title = "Mean School Climate agreement score, by Region and Cohort",
    x = NULL, y = NULL
  ) +
  theme_stac() +
  theme(panel.grid = element_blank())

print(plot_climate_heatmap)

## -----------------------------------------------------------------------------
## Part 6 - Export Tables & Graphs (disabled by default)
## -----------------------------------------------------------------------------

#Uncomment this section to write the tables (CSV) and graphs (PNG, matching
#the STAC brand colors above) to export_dir. Left off by default per request.

# dir.create(export_dir, showWarnings = FALSE)
# dir.create(file.path(export_dir, "tables"), showWarnings = FALSE)
# dir.create(file.path(export_dir, "figures"), showWarnings = FALSE)
#
# tables_to_export <- list(
#   "climate-by-cohort"          = tbl_climate_cohort,
#   "climate-by-region"          = tbl_climate_region,
#   "climate-tracking-by-cohort" = tbl_climate_tracking_cohort,
#   "climate-cbs-correlation"    = tbl_climate_cbs_corr,
#   "climate-by-strategy-phase"  = tbl_climate_by_strategy_phase,
#   "climate-by-tracking-status" = tbl_climate_by_tracking,
#   "climate-by-cohort-region"   = tbl_climate_cohort_region
# )
#
# iwalk(tables_to_export, function(df, nm) {
#   write_csv(df, file.path(export_dir, "tables", str_c(nm, ".csv")))
# })
#
# figures_to_export <- list(
#   "climate-by-cohort-stacked"    = plot_climate_cohort,
#   "climate-by-region-bar"        = plot_climate_region,
#   "climate-tracking-by-cohort"   = plot_climate_tracking_cohort,
#   "climate-by-strategy-phase"    = plot_climate_by_strategy_phase,
#   "climate-by-cbl-boxplot"       = plot_climate_by_cbl,
#   "climate-by-cbs-composite"     = plot_climate_by_cbs_composite,
#   "all-strategy-phases"          = plot_all_strategy_phases,
#   "climate-heatmap-region-cohort" = plot_climate_heatmap
# )
#
# iwalk(figures_to_export, function(p, nm) {
#   ggsave(file.path(export_dir, "figures", str_c(nm, ".png")), plot = p,
#          width = 9, height = 5.5, dpi = 300, bg = "white")
# })
#
# #export codebook for reference
# write_csv(codebook, file.path(export_dir, "tables", "codebook.csv"))

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
