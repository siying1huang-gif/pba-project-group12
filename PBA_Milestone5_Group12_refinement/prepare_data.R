# PBA Group 12 - Prepare the data
#
# Building the compact analysis file data/processed/colleges.csv from the
#   original College Scorecard release (June 10, 2026).
#
# Input: Most-Recent-Cohorts-Institution_06102026.csv  (about 99 MB, not in GitHub;
# from https://collegescorecard.ed.gov/data/)
#
# Output: data/processed/colleges.csv  (1,660 colleges)
#
# This step is optional; the processed file is already part of the repository,
# so final_analysis.R and sensitivity_analysis.R can be run without it.


# -----Packages ----------------------------------------------------------------

library(readr)
library(dplyr)


# -----Locating the raw file ---------------------------------------------------

# The path of the raw Scorecard file is given in the command line
args <- commandArgs(trailingOnly = TRUE)

default_path <- "data/raw/Most-Recent-Cohorts-Institution_06102026.csv"

raw_file <- if (length(args) == 1) args[1] else default_path

if (!file.exists(raw_file)) {
  stop(
    "Raw file not found: ", raw_file, "\n",
    "Download the College Scorecard institution file and give its path ",
    "as the first argument."
  )
}


# -----Variables to keep -------------------------------------------------------

fields <- c(
  "PCIP52", "PCIP51", "PCIP42", "PCIP26",
  "PCIP13", "PCIP50", "PCIP14", "PCIP11"
)

keep_columns <- c(
  "UNITID",           # institution identifier
  "INSTNM",           # institution name
  "PREDDEG",          # predominant degree awarded
  "CONTROL",          # sector (1 = public, 2 = private nonprofit)
  "PCTPELL",          # share of students receiving a Pell Grant
  "MD_EARN_WNE_P10",  # median earnings ten years after entry
  "SAT_AVG",          # average SAT score (only some colleges report it)
  fields
)


# -----Read the raw file -------------------------------------------------------

# Only the needed columns are read; the Scorecard marks hidden values as
# "PS" or "PrivacySuppressed"; these are treated as missing
raw <- read_csv(
  raw_file,
  col_select = all_of(keep_columns),
  na = c("", "NA", "NULL", "PS", "PrivacySuppressed"),
  show_col_types = FALSE
)


# -----Select the analysis sample ----------------------------------------------

# Keep public and private nonprofit colleges that mainly award bachelor's
# degrees, and only those with complete data on the variables used for the
# ranking (Pell share, earnings and the eight field shares).
complete_variables <- c("PCTPELL", "MD_EARN_WNE_P10", fields)

colleges <- raw |>
  filter(PREDDEG == 3, CONTROL %in% c(1, 2)) |>
  filter(if_all(all_of(complete_variables), ~ !is.na(.)))


# -----Check the sample --------------------------------------------------------

# The analysis expects exactly 1,660 colleges, each appearing once.
stopifnot(nrow(colleges) == 1660)
stopifnot(!anyDuplicated(colleges$UNITID))


# -----Save --------------------------------------------------------------------

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

write_csv(
  colleges[, keep_columns],
  "data/processed/colleges.csv",
  na = ""
)

cat("Saved", nrow(colleges), "colleges to data/processed/colleges.csv\n")
