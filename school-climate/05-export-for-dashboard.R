################################################################################
##
## [ PROJ ] < STAC / CCSPP APR >
## [ FILE ] < 05-export-for-dashboard.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 9/29/26 >
##
################################################################################

#Goal: Optional standalone export of the cleaned School Climate + Capacity-
#Building Strategies data as flat CSVs (e.g. for Tableau, Excel, or sharing
#outside of R/Quarto).
#
#You do NOT need to run this script to use school-climate-dashboard.qmd --
#that page sources 00-prepare-climate-data.R directly and gets fresh data
#at render time, so there's nothing to export/copy for the dashboard itself.
#Use this script only when you want the data as CSV files for some other
#purpose.
#
#Produces, in export_dir:
#   school_climate_long.csv   - one row per school x CBS strategy (5 rows/school)
#   phase_definitions.csv     - the phase-of-growth definition text for each
#                                strategy x phase combination (from the actual
#                                survey question wording)

################################################################################

## ---------------------------
## build the data
## ---------------------------
## school_climate_long and phase_definitions are created by this source()
## call -- see 00-prepare-climate-data.R for the cleaning logic itself.

source("00-prepare-climate-data.R")

## ---------------------------
## export
## ---------------------------

export_dir <- file.path(apr_dir, "dashboard-data")

dir.create(export_dir, showWarnings = FALSE, recursive = TRUE)

write_csv(school_climate_long, file.path(export_dir, "school_climate_long.csv"))
write_csv(phase_definitions,   file.path(export_dir, "phase_definitions.csv"))

message("Exported to: ", export_dir)

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
