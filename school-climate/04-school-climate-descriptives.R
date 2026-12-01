################################################################################
##
## [ PROJ ] < STAC / CCSPP APR >
## [ FILE ] < 04-school-climate-descriptives.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 9/29/26 >
##
################################################################################

#Goal: A focused, standalone deep-dive on the two School Climate Measure
#questions from the Site/School-level APR survey:
#
#   QID137 - "Does your school currently collect data and track progress
#             on school climate?" (Yes / No)
#   QID171 - "Our school climate has improved since we started implementing
#             the CCSPP" (5-point agreement scale)
#
#For each question: descriptive breakdowns Overall, by Cohort, by Region,
#by LEA, and by Site (incl. ranked/interactive charts for LEA & Site), plus
#an interactive (plotly) view. Then, for each of the 5 Capacity-Building
#Strategies (incl. Centering Community-Based Learning), a set of bar graphs
#showing the breakdown of School Climate responses among schools at each
#phase of growth (Transforming / Engaging / Visioning / Null = did not
#answer that strategy's phase question) -- for both QID137 and QID171.
#
#This is a single survey wave -- no longitudinal / year-over-year comparison.

################################################################################

## ---------------------------
## libraries
## ---------------------------
library(tidyverse)
library(janitor)
library(readxl)
library(scales)
library(plotly)     # install.packages("plotly") if not already installed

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

# Generic Yes/No descriptive summarizer -- used for QID137, grouped by
# whatever column is passed in (cohort, region, lea, ...).
summarize_binary_by <- function(df, group_var, response_var) {
  df %>%
    filter(!is.na({{ response_var }})) %>%
    group_by({{ group_var }}) %>%
    summarise(
      n_total = n(),
      n_yes   = sum({{ response_var }} == "Yes"),
      n_no    = sum({{ response_var }} == "No"),
      pct_yes = mean({{ response_var }} == "Yes") * 100,
      .groups = "drop"
    )
}

# Generic School Climate (QID171) descriptive summarizer -- full 5-point
# mean/agreement AND the collapsed Agree/Neutral/Disagree breakdown in one
# table, grouped by whatever column is passed in.
summarize_climate_by <- function(df, group_var) {
  df %>%
    filter(!is.na(climate_improved_num)) %>%
    group_by({{ group_var }}) %>%
    summarise(
      n_total       = n(),
      mean_climate  = mean(climate_improved_num),
      pct_agree     = mean(climate_agree3 == "Agree") * 100,
      pct_neutral   = mean(climate_agree3 == "Neutral") * 100,
      pct_disagree  = mean(climate_agree3 == "Disagree") * 100,
      .groups = "drop"
    )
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

# Sequential: growth phase (Visioning -> Engaging -> Transforming -> Null)
phase_pal <- c(Visioning = ucla_gold, Engaging = stac_teal,
               Transforming = stac_green, Null = stac_gray)
phase_levels_with_null <- c("Visioning", "Engaging", "Transforming", "Null")

# QID137 (Yes/No)
q137_pal <- c(Yes = stac_green, No = ucla_dark_blue)

# QID171 full 5-point agreement scale. The site's own palette deliberately
# avoids red (styles.css maps "danger" to gray, not red), so the "disagree"
# end is anchored in the dark/neutral tones instead.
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

# QID171 collapsed to Agree / Neutral / Disagree
agree3_pal <- c(Disagree = ucla_dark_blue, Neutral = stac_gray, Agree = stac_green)

# Qualitative: Cohort (4 levels) / Region (8 levels)
cohort_pal <- c("Cohort 1" = stac_blue_2, "Cohort 2" = stac_teal,
                "Cohort 3" = ucla_gold,   "Cohort 4" = stac_green)

region_pal_vec <- c(stac_blue_2, stac_teal, ucla_gold, stac_green,
                     ucla_blue, stac_dark_teal, stac_cyan, stac_gray)

# The 5 CBS phase-of-growth strategies (incl. CBL), for the Part 5 breakdown
strategy_labels <- c(
  phase_shared_commitment           = "Shared Commitment, Understanding\n& Priorities",
  phase_community_based_learning    = "Centering Community-Based\nLearning (CBL)",
  phase_collaborative_leadership    = "Collaborative Leadership",
  phase_sustaining_staff_resources  = "Sustaining Staff\n& Resources",
  phase_strategic_partnerships      = "Strategic Community\nPartnerships"
)

# ggplot theme matching site typography/branding -------------------------
theme_stac <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", color = stac_dark_teal, size = rel(1.1)),
      plot.subtitle   = element_text(color = stac_gray),
      axis.title      = element_text(color = stac_dark_teal),
      axis.text       = element_text(color = "grey30"),
      legend.title    = element_text(color = stac_dark_teal, face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", color = "white", size = rel(0.85)),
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

split    <- split_qualtrics_header(raw_all)
apr_raw  <- split$data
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
    climate_improved     = factor(qid171, levels = climate_levels, ordered = TRUE),
    climate_improved_num = as.integer(climate_improved),
    climate_agree3 = case_when(
      climate_improved_num %in% 4:5 ~ "Agree",
      climate_improved_num == 3     ~ "Neutral",
      climate_improved_num %in% 1:2 ~ "Disagree",
      TRUE ~ NA_character_
    ),
    climate_agree3 = factor(climate_agree3, levels = c("Disagree", "Neutral", "Agree"))
  ) %>%
  # Capacity-Building Strategies phase-of-growth items ---------------------
  mutate(
    phase_shared_commitment          = extract_phase(qid82),
    phase_community_based_learning   = extract_phase(qid85),   # <- CBL
    phase_collaborative_leadership   = extract_phase(qid90),
    phase_sustaining_staff_resources = extract_phase(qid93),
    phase_strategic_partnerships     = extract_phase(qid96)
  )

#keep only responses with a usable region/cohort/school identifier
apr <- apr %>% filter(!is.na(cohort), !is.na(region), !is.na(cds_code))

#check
check_cohort  <- apr %>% count(cohort)
check_region  <- apr %>% count(region)
check_q137_na <- apr %>% count(is.na(climate_tracks_data))
check_q171_na <- apr %>% count(is.na(climate_improved_num))

## -----------------------------------------------------------------------------
## Part 2 - Long-format table for the strategy-phase breakdown (Part 5)
## -----------------------------------------------------------------------------

# "Null" = school did not answer that particular strategy's phase question
# (kept as its own explicit category rather than dropped).
apr_breakdown <- apr %>%
  select(cds_code, cohort, region, lea, climate_tracks_data,
         climate_improved, climate_agree3, all_of(names(strategy_labels))) %>%
  pivot_longer(
    cols = all_of(names(strategy_labels)),
    names_to = "strategy_var",
    values_to = "phase"
  ) %>%
  mutate(
    strategy = factor(strategy_labels[strategy_var], levels = strategy_labels),
    phase_grp = factor(
      ifelse(is.na(as.character(phase)), "Null", as.character(phase)),
      levels = phase_levels_with_null
    )
  )

## -----------------------------------------------------------------------------
## Part 3 - QID137: "Does your school track school climate data?" (Yes/No)
## -----------------------------------------------------------------------------

## 3.1 - Overall ----------------------------------------------------------
tbl_q137_overall <- apr %>%
  filter(!is.na(climate_tracks_data)) %>%
  count(climate_tracks_data) %>%
  mutate(pct = n / sum(n) * 100)

print(tbl_q137_overall)

plot_q137_overall <- tbl_q137_overall %>%
  ggplot(aes(x = climate_tracks_data, y = pct, fill = climate_tracks_data)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct), "%")), vjust = -0.4,
            color = stac_dark_teal, fontface = "bold") +
  scale_fill_manual(values = q137_pal) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Do schools currently track school climate data? (Overall)",
       x = NULL, y = "% of schools") +
  theme_stac()

print(plot_q137_overall)

## 3.2 - By Cohort ---------------------------------------------------------
tbl_q137_cohort <- summarize_binary_by(apr, cohort, climate_tracks_data)
print(tbl_q137_cohort)

plot_q137_cohort <- tbl_q137_cohort %>%
  ggplot(aes(x = cohort, y = pct_yes, fill = cohort)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_yes), "%")), vjust = -0.5,
            color = stac_dark_teal, fontface = "bold") +
  scale_fill_manual(values = cohort_pal) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(title = "% of schools tracking climate data, by Cohort", x = NULL, y = "% tracking climate data") +
  theme_stac()

print(plot_q137_cohort)

## 3.3 - By Region ----------------------------------------------------------
tbl_q137_region <- summarize_binary_by(apr, region, climate_tracks_data) %>%
  arrange(desc(pct_yes))
print(tbl_q137_region)

plot_q137_region <- tbl_q137_region %>%
  mutate(region = fct_reorder(region, pct_yes)) %>%
  ggplot(aes(x = region, y = pct_yes, fill = region)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_yes), "%")), hjust = -0.15,
            color = stac_dark_teal, size = 3.4) +
  scale_fill_manual(values = region_pal_vec) +
  coord_flip(clip = "off") +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "% of schools tracking climate data, by Region", x = NULL, y = "% tracking climate data") +
  theme_stac()

print(plot_q137_region)

## 3.4 - By LEA (table + ranked chart, interactive) ------------------------
tbl_q137_lea <- summarize_binary_by(apr, lea, climate_tracks_data) %>%
  arrange(desc(pct_yes))
print(tbl_q137_lea)

plot_q137_lea <- tbl_q137_lea %>%
  mutate(
    lea = fct_reorder(lea, pct_yes),
    tooltip_text = paste0(lea, "<br>n = ", n_total,
                           "<br>% tracking climate data: ", round(pct_yes, 1), "%")
  ) %>%
  ggplot(aes(x = lea, y = pct_yes, fill = pct_yes, text = tooltip_text)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_gradient(low = ucla_light_blue, high = stac_dark_teal) +
  labs(title = "% of sites tracking school climate data, by LEA",
       x = NULL, y = "% of sites tracking climate data") +
  theme_stac() +
  theme(axis.text.y = element_text(size = 6))

#interactive -- ~60 LEAs read far better with hover + zoom than as a static bar
plotly_q137_lea <- ggplotly(plot_q137_lea, tooltip = "text")
plotly_q137_lea

## 3.5 - By Site (table + interactive dot-strip) ---------------------------
tbl_q137_site <- apr %>%
  filter(!is.na(climate_tracks_data)) %>%
  select(school_name, lea, cohort, region, climate_tracks_data) %>%
  arrange(school_name)

print(head(tbl_q137_site, 20))   # ~2,380 rows -- see codebook/export for full list

#one dot per site (jittered within Cohort), colored Yes/No, hover shows the
#school -- this is the readable way to show ~2,380 individual site responses
set.seed(42)
plot_q137_site <- apr %>%
  filter(!is.na(climate_tracks_data)) %>%
  mutate(
    y_jitter = runif(n(), -0.4, 0.4),
    tooltip_text = paste0(school_name, "<br>LEA: ", lea, "<br>Region: ", region,
                           "<br>Cohort: ", cohort,
                           "<br>Tracks climate data: ", climate_tracks_data)
  ) %>%
  ggplot(aes(x = cohort, y = y_jitter, color = climate_tracks_data, text = tooltip_text)) +
  geom_point(size = 1.3, alpha = 0.6) +
  scale_color_manual(values = q137_pal, name = NULL) +
  labs(title = "Every site's response: tracks school climate data?", x = NULL, y = NULL) +
  theme_stac() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        panel.grid.major.y = element_blank())

plotly_q137_site <- ggplotly(plot_q137_site, tooltip = "text")
plotly_q137_site

## -----------------------------------------------------------------------------
## Part 4 - QID171: "Our school climate has improved since CCSPP" (5-pt scale)
## -----------------------------------------------------------------------------

## 4.1 - Overall (full scale + collapsed Agree/Neutral/Disagree) -----------
tbl_q171_overall_full <- apr %>%
  filter(!is.na(climate_improved)) %>%
  count(climate_improved) %>%
  mutate(pct = n / sum(n) * 100)
print(tbl_q171_overall_full)

tbl_q171_overall_simple <- apr %>%
  filter(!is.na(climate_agree3)) %>%
  count(climate_agree3) %>%
  mutate(pct = n / sum(n) * 100)
print(tbl_q171_overall_simple)

plot_q171_overall_full <- tbl_q171_overall_full %>%
  ggplot(aes(x = "Overall", y = pct, fill = climate_improved)) +
  geom_col(width = 0.4) +
  coord_flip() +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  scale_fill_manual(values = climate_pal, name = NULL, guide = guide_legend(nrow = 2)) +
  labs(title = "\"Our school climate has improved since implementing CCSPP\" (Overall)",
       x = NULL, y = "Share of schools") +
  theme_stac()

print(plot_q171_overall_full)

plot_q171_overall_simple <- tbl_q171_overall_simple %>%
  ggplot(aes(x = climate_agree3, y = pct, fill = climate_agree3)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct), "%")), vjust = -0.4,
            color = stac_dark_teal, fontface = "bold") +
  scale_fill_manual(values = agree3_pal) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(title = "School climate has improved -- Agree / Neutral / Disagree (Overall)",
       x = NULL, y = "% of schools") +
  theme_stac()

print(plot_q171_overall_simple)

## 4.2 - By Cohort (both formats) -------------------------------------------
tbl_q171_cohort <- summarize_climate_by(apr, cohort)
print(tbl_q171_cohort)

plot_q171_cohort_full <- apr %>%
  filter(!is.na(climate_improved)) %>%
  count(cohort, climate_improved) %>%
  group_by(cohort) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = cohort, y = pct, fill = climate_improved)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = climate_pal, name = NULL, guide = guide_legend(nrow = 2)) +
  labs(title = "School Climate agreement (full scale), by Cohort", x = NULL, y = "Share of schools") +
  theme_stac()

print(plot_q171_cohort_full)

plot_q171_cohort_simple <- tbl_q171_cohort %>%
  select(cohort, pct_disagree, pct_neutral, pct_agree) %>%
  pivot_longer(-cohort, names_to = "response", values_to = "pct") %>%
  mutate(response = recode(response, pct_disagree = "Disagree",
                            pct_neutral = "Neutral", pct_agree = "Agree"),
         response = factor(response, levels = c("Disagree", "Neutral", "Agree"))) %>%
  ggplot(aes(x = cohort, y = pct, fill = response)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  scale_fill_manual(values = agree3_pal, name = NULL) +
  labs(title = "School climate has improved -- Agree/Neutral/Disagree, by Cohort",
       x = NULL, y = "Share of schools") +
  theme_stac()

print(plot_q171_cohort_simple)

#interactive versions of the Cohort overview charts
plotly_q171_cohort_full   <- ggplotly(plot_q171_cohort_full)
plotly_q171_cohort_simple <- ggplotly(plot_q171_cohort_simple)

## 4.3 - By Region (both formats) --------------------------------------------
tbl_q171_region <- summarize_climate_by(apr, region) %>% arrange(desc(mean_climate))
print(tbl_q171_region)

plot_q171_region_mean <- tbl_q171_region %>%
  mutate(region = fct_reorder(region, mean_climate)) %>%
  ggplot(aes(x = region, y = mean_climate, fill = region)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = number(mean_climate, accuracy = 0.01)), hjust = -0.15,
            color = stac_dark_teal, size = 3.4) +
  scale_fill_manual(values = region_pal_vec) +
  coord_flip(clip = "off") +
  scale_y_continuous(limits = c(0, 5), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Mean School Climate agreement score (1-5), by Region", x = NULL, y = "Mean climate score") +
  theme_stac()

print(plot_q171_region_mean)

plot_q171_region_simple <- tbl_q171_region %>%
  select(region, pct_disagree, pct_neutral, pct_agree) %>%
  pivot_longer(-region, names_to = "response", values_to = "pct") %>%
  mutate(response = recode(response, pct_disagree = "Disagree",
                            pct_neutral = "Neutral", pct_agree = "Agree"),
         response = factor(response, levels = c("Disagree", "Neutral", "Agree")),
         region = fct_reorder(region, pct, .fun = function(x) x[3])) %>%  # order by Agree %
  ggplot(aes(x = region, y = pct, fill = response)) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  scale_fill_manual(values = agree3_pal, name = NULL) +
  labs(title = "School climate has improved -- Agree/Neutral/Disagree, by Region",
       x = NULL, y = "Share of schools") +
  theme_stac()

print(plot_q171_region_simple)

plotly_q171_region_mean <- ggplotly(plot_q171_region_mean)

## 4.4 - By LEA (table + ranked chart, interactive) ---------------------------
tbl_q171_lea <- summarize_climate_by(apr, lea) %>% arrange(desc(mean_climate))
print(tbl_q171_lea)

plot_q171_lea <- tbl_q171_lea %>%
  mutate(
    lea = fct_reorder(lea, mean_climate),
    tooltip_text = paste0(lea, "<br>n = ", n_total,
                           "<br>Mean climate score: ", number(mean_climate, accuracy = 0.01),
                           "<br>% Agree: ", round(pct_agree, 1), "%")
  ) %>%
  ggplot(aes(x = lea, y = mean_climate, fill = mean_climate, text = tooltip_text)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_gradient(low = ucla_light_blue, high = stac_dark_teal) +
  labs(title = "Mean School Climate agreement score, by LEA", x = NULL, y = "Mean climate score (1-5)") +
  theme_stac() +
  theme(axis.text.y = element_text(size = 6))

plotly_q171_lea <- ggplotly(plot_q171_lea, tooltip = "text")
plotly_q171_lea

## 4.5 - By Site (table + interactive dot-strip) -------------------------------
tbl_q171_site <- apr %>%
  filter(!is.na(climate_improved)) %>%
  select(school_name, lea, cohort, region, climate_improved, climate_agree3) %>%
  arrange(school_name)

print(head(tbl_q171_site, 20))   # ~2,370 rows -- see codebook/export for full list

set.seed(42)
plot_q171_site <- apr %>%
  filter(!is.na(climate_improved)) %>%
  mutate(
    y_jitter = runif(n(), -0.4, 0.4),
    tooltip_text = paste0(school_name, "<br>LEA: ", lea, "<br>Region: ", region,
                           "<br>Cohort: ", cohort,
                           "<br>Climate improved: ", climate_improved)
  ) %>%
  ggplot(aes(x = cohort, y = y_jitter, color = climate_agree3, text = tooltip_text)) +
  geom_point(size = 1.3, alpha = 0.6) +
  scale_color_manual(values = agree3_pal, name = NULL) +
  labs(title = "Every site's response: has school climate improved?", x = NULL, y = NULL) +
  theme_stac() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        panel.grid.major.y = element_blank())

plotly_q171_site <- ggplotly(plot_q171_site, tooltip = "text")
plotly_q171_site

## -----------------------------------------------------------------------------
## Part 5 - Breakdown of School Climate Responses by CBS Strategy Phase
## -----------------------------------------------------------------------------
## For each of the 5 Capacity-Building Strategies (incl. CBL): among schools
## at each phase of growth (Transforming / Engaging / Visioning / Null), what
## is the breakdown of School Climate responses? One faceted bar chart per
## strategy (4 phase panels side-by-side), for both QID137 and QID171
## (full scale, and collapsed Agree/Neutral/Disagree).

make_breakdown_plot <- function(data, strategy_name, response_var, pal, y_title, title_prefix) {
  data %>%
    filter(strategy == strategy_name, !is.na(.data[[response_var]])) %>%
    count(phase_grp, resp = .data[[response_var]]) %>%
    group_by(phase_grp) %>%
    mutate(pct = n / sum(n)) %>%
    ungroup() %>%
    ggplot(aes(x = resp, y = pct, fill = resp)) +
    geom_col(width = 0.7, show.legend = FALSE) +
    geom_text(aes(label = percent(pct, accuracy = 1)), vjust = -0.3,
              size = 2.6, color = stac_dark_teal) +
    facet_wrap(~ phase_grp, nrow = 1) +
    scale_fill_manual(values = pal) +
    scale_y_continuous(labels = percent_format(), limits = c(0, 1.08),
                        expand = expansion(mult = c(0, 0.03))) +
    labs(
      title = paste0(title_prefix, "\n", str_replace_all(strategy_name, "\n", " ")),
      x = NULL, y = y_title
    ) +
    theme_stac() +
    theme(axis.text.x = element_text(angle = 20, hjust = 1, size = 7.5))
}

## 5.1 - QID137 breakdown by strategy phase (5 figures) -----------------------
breakdown_q137_plots <- map(
  strategy_labels,
  ~ make_breakdown_plot(apr_breakdown, .x, "climate_tracks_data", q137_pal,
                         "Share of schools",
                         "QID137: Tracks school climate data? -- by phase of growth in")
)

iwalk(breakdown_q137_plots, ~ print(.x))

## 5.2 - QID171 full-scale breakdown by strategy phase (5 figures) ------------
breakdown_q171_full_plots <- map(
  strategy_labels,
  ~ make_breakdown_plot(apr_breakdown, .x, "climate_improved", climate_pal,
                         "Share of schools",
                         "QID171: School climate has improved (full scale) -- by phase of growth in") +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 6.5))
)

iwalk(breakdown_q171_full_plots, ~ print(.x))

## 5.3 - QID171 Agree/Neutral/Disagree breakdown by strategy phase (5 figures)
breakdown_q171_agree3_plots <- map(
  strategy_labels,
  ~ make_breakdown_plot(apr_breakdown, .x, "climate_agree3", agree3_pal,
                         "Share of schools",
                         "QID171: School climate has improved (Agree/Neutral/Disagree) -- by phase of growth in")
)

iwalk(breakdown_q171_agree3_plots, ~ print(.x))

## -----------------------------------------------------------------------------
## Part 6 - Export Tables & Graphs (disabled by default)
## -----------------------------------------------------------------------------

#Uncomment this section to write the tables (CSV), static graphs (PNG,
#matching the STAC brand colors above), and interactive charts (self-
#contained HTML via htmlwidgets) to export_dir. Left off by default per
#the same convention as 03-school-climate-analysis.R.

# dir.create(export_dir, showWarnings = FALSE, recursive = TRUE)
# dir.create(file.path(export_dir, "tables"),  showWarnings = FALSE)
# dir.create(file.path(export_dir, "figures"), showWarnings = FALSE)
# dir.create(file.path(export_dir, "interactive"), showWarnings = FALSE)
#
# tables_to_export <- list(
#   "q137-overall"     = tbl_q137_overall,
#   "q137-by-cohort"   = tbl_q137_cohort,
#   "q137-by-region"   = tbl_q137_region,
#   "q137-by-lea"      = tbl_q137_lea,
#   "q137-by-site"     = tbl_q137_site,
#   "q171-overall-full"   = tbl_q171_overall_full,
#   "q171-overall-simple" = tbl_q171_overall_simple,
#   "q171-by-cohort"      = tbl_q171_cohort,
#   "q171-by-region"      = tbl_q171_region,
#   "q171-by-lea"         = tbl_q171_lea,
#   "q171-by-site"        = tbl_q171_site
# )
#
# iwalk(tables_to_export, function(df, nm) {
#   write_csv(df, file.path(export_dir, "tables", str_c(nm, ".csv")))
# })
#
# figures_to_export <- c(
#   list(
#     "q137-overall" = plot_q137_overall, "q137-by-cohort" = plot_q137_cohort,
#     "q137-by-region" = plot_q137_region,
#     "q171-overall-full" = plot_q171_overall_full,
#     "q171-overall-simple" = plot_q171_overall_simple,
#     "q171-by-cohort-full" = plot_q171_cohort_full,
#     "q171-by-cohort-simple" = plot_q171_cohort_simple,
#     "q171-by-region-mean" = plot_q171_region_mean,
#     "q171-by-region-simple" = plot_q171_region_simple
#   ),
#   setNames(breakdown_q137_plots, str_c("breakdown-q137-", names(breakdown_q137_plots))),
#   setNames(breakdown_q171_full_plots, str_c("breakdown-q171-full-", names(breakdown_q171_full_plots))),
#   setNames(breakdown_q171_agree3_plots, str_c("breakdown-q171-agree3-", names(breakdown_q171_agree3_plots)))
# )
#
# iwalk(figures_to_export, function(p, nm) {
#   ggsave(file.path(export_dir, "figures", str_c(nm, ".png")), plot = p,
#          width = 9, height = 5.5, dpi = 300, bg = "white")
# })
#
# interactive_to_export <- list(
#   "q137-by-lea"  = plotly_q137_lea,  "q137-by-site" = plotly_q137_site,
#   "q171-by-lea"  = plotly_q171_lea,  "q171-by-site" = plotly_q171_site,
#   "q171-by-cohort-full" = plotly_q171_cohort_full,
#   "q171-by-region-mean" = plotly_q171_region_mean
# )
#
# iwalk(interactive_to_export, function(p, nm) {
#   htmlwidgets::saveWidget(p, file.path(export_dir, "interactive", str_c(nm, ".html")),
#                            selfcontained = TRUE)
# })
#
# #export codebook for reference
# write_csv(codebook, file.path(export_dir, "tables", "codebook.csv"))

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
