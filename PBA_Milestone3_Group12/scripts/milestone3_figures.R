# Group 12 - Milestone 3 - Data preparation


# 1. Find the original CSV 
raw_path <- "PBA_Milestone3_Group12/data/Most-Recent-Cohorts-Institution.csv"
small_path <- "PBA_Milestone3_Group12/data/processed/milestone3_colleges.csv"

if (!file.exists(raw_path)) {
  stop(paste("CSV not found at:", raw_path,
             "\nOpen your main pba-project-group12 RStudio project first."))
}

# 2. Read the dataset. PrivacySuppressed and NA count as missing.
college <- read.csv(
  raw_path,
  na.strings = c("", "NA", "PrivacySuppressed"),
  stringsAsFactors = FALSE
)

# 3. Convert important columns to numbers.
# Some columns arrive as text because the source has suppressed values.
for (variable in c("PCTPELL", "MN_EARN_WNE_P10", "SAT_AVG",
                   "CONTROL", "PREDDEG")) {
  college[[variable]] <- suppressWarnings(
    as.numeric(as.character(college[[variable]]))
  )
}

# 4. Keep public (CONTROL=1) and private nonprofit (CONTROL=2)
# institutions where bachelor's degrees are the predominant degree (PREDDEG=3).
# Require valid Pell share and mean earnings for Figure 1.
keep <- with(college,
  CONTROL %in% c(1, 2) &
  PREDDEG == 3 &
  is.finite(PCTPELL) & PCTPELL >= 0 & PCTPELL <= 1 &
  is.finite(MN_EARN_WNE_P10) & MN_EARN_WNE_P10 > 0
)

# 5. Create a small, shareable data file with only necessary columns.
columns <- c("UNITID", "INSTNM", "CONTROL", "PREDDEG",
             "PCTPELL", "MN_EARN_WNE_P10", "SAT_AVG")
sample <- college[which(keep), columns]

# Verify unique institutions to avoid accidental double-counting.
if (anyDuplicated(sample$UNITID)) {
  stop("Duplicate UNITID values found. Check the input data before continuing.")
}

# Figure 2 will use only rows with available, positive SAT averages.
sat_sample <- subset(sample, is.finite(SAT_AVG) & SAT_AVG > 0)

if (nrow(sample) == 0 || nrow(sat_sample) == 0) {
  stop("Empty sample after filtering. Verify the data and variable names.")
}

# 6. Write the smaller dataset to the repository.
dir.create(dirname(small_path), recursive = TRUE, showWarnings = FALSE)
write.csv(sample, small_path, row.names = FALSE, na = "")

# 7. Print checks. Running the separate .qmd file afterward to make the figures/PDF.
cat("\nDATA PREPARATION COMPLETED\n")
cat("Original rows:", nrow(college), "\n")
cat("Figure 1 sample (Pell + earnings):", nrow(sample), "\n")
cat("Figure 2 sample (plus available SAT):", nrow(sat_sample), "\n")
cat("Pell/earnings Pearson r:", round(cor(sample$PCTPELL, sample$MN_EARN_WNE_P10), 3), "\n")
cat("Pell/SAT Pearson r:", round(cor(sat_sample$PCTPELL, sat_sample$SAT_AVG), 3), "\n")
cat("Small file saved to:", small_path, "\n")
