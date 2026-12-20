# PBA Group 12 - Sensitivity analysis
#
# Two additional checks of the main (eight-field) model:
#   1. Influence check: do a few unusual colleges drive the results?
#   2. Paired bootstrap: how large is the change in the Low-High gap when
#      SAT scores are added to the model, and how certain is it?
#
# Input: data/processed/colleges.csv   (made by prepare_data.R)
#
# Output (written to output/): influential_institutions.csv, influence_sensitivity.csv,
# paired_sat_bootstrap.csv


# -----Data and checks ---------------------------------------------------------

# One row is one college (1,660 colleges)
d <- read.csv("data/processed/colleges.csv")

stopifnot(nrow(d) == 1660)
stopifnot(length(unique(d$UNITID)) == 1660)

dir.create("output", showWarnings = FALSE)


# -----Model formulas ----------------------------------------------------------

# Main model: earnings explained by sector and eight field shares
main_formula <- MD_EARN_WNE_P10 ~
  factor(CONTROL) +
  PCIP52 + PCIP51 + PCIP42 + PCIP26 +
  PCIP13 + PCIP50 + PCIP14 + PCIP11

# The same model with the SAT score added as a further predictor
sat_formula <- update(main_formula, . ~ . + SAT_AVG)


# -----Pell groups -------------------------------------------------------------

# Thirds of the Pell share across all 1,660 colleges. The cut-offs are fixed,
# so every college stays in the same group in all checks below
pell_cuts <- quantile(d$PCTPELL, probs = c(1 / 3, 2 / 3), na.rm = TRUE)

d$pell <- cut(
  d$PCTPELL,
  breaks = c(-Inf, pell_cuts, Inf),
  labels = c("Low", "Middle", "High"),
  include.lowest = TRUE
)

print(table(d$pell))
print(pell_cuts)


# -----Helper functions --------------------------------------------------------

# Percentile rank from 0 (lowest) to 100 (highest)
percentile <- function(x) {
  100 * (rank(x, ties.method = "average") - 1) / (length(x) - 1)
}

# Fit a model and return the headline numbers of the report:
#   R2             share of the variation in earnings explained
#   move10         % of colleges that move 10+ percentile points (up or down)
#   spearman       rank correlation between raw and adjusted ranking
#   raw_gap        median raw rank of Low minus High Pell colleges
#   adjusted_gap   the same gap after adjustment
#   abs_middle_low difference in typical size of shift, Middle minus Low
#   signed_high_low difference in typical direction of shift, High minus Low
#   up_high_low    difference in % moving up 10+ points, High minus Low
get_stats <- function(dat, formula) {
  fit <- lm(formula, data = dat)
  
  raw      <- percentile(dat$MD_EARN_WNE_P10)
  adjusted <- percentile(residuals(fit))
  change   <- adjusted - raw   # rank shift
  
  low    <- dat$pell == "Low"
  middle <- dat$pell == "Middle"
  high   <- dat$pell == "High"
  
  c(
    N = nrow(dat),
    R2 = summary(fit)$r.squared,
    move10 = 100 * mean(abs(change) >= 10),
    spearman = cor(raw, adjusted, method = "spearman"),
    raw_gap = median(raw[low]) - median(raw[high]),
    adjusted_gap = median(adjusted[low]) - median(adjusted[high]),
    abs_middle_low = median(abs(change[middle])) - median(abs(change[low])),
    signed_high_low = median(change[high]) - median(change[low]),
    up_high_low = 100 * (mean(change[high] >= 10) - mean(change[low] >= 10))
  )
}

# Gap in the median adjusted rank between Low and High Pell colleges
get_gap <- function(dat, formula) {
  fit <- lm(formula, data = dat)
  adjusted <- percentile(residuals(fit))
  
  median(adjusted[dat$pell == "Low"]) - median(adjusted[dat$pell == "High"])
}


# -----Influence check ---------------------------------------------------------

# Cook's distance; The five colleges with the largest values are listed and then
# removed
fit <- lm(main_formula, data = d)
cook <- cooks.distance(fit)
top5 <- order(cook, decreasing = TRUE)[1:5]

influential <- data.frame(
  UNITID = d$UNITID[top5],
  Institution = d$INSTNM[top5],
  Pell_group = d$pell[top5],
  Earnings = d$MD_EARN_WNE_P10[top5],
  Cooks_distance = cook[top5]
)

write.csv(influential, "output/influential_institutions.csv", row.names = FALSE)

# Main results with all colleges, without the top 1 and without the top 5
influence_results <- rbind(
  Full_sample   = get_stats(d, main_formula),
  Exclude_top_1 = get_stats(d[-top5[1], ], main_formula),
  Exclude_top_5 = get_stats(d[-top5, ], main_formula)
)

write.csv(influence_results, "output/influence_sensitivity.csv")

cat("\nINFLUENTIAL INSTITUTIONS\n")
print(influential)

cat("\nINFLUENCE SENSITIVITY RESULTS\n")
print(round(influence_results, 4))


# -----SAT comparison in the same colleges -------------------------------------

# Only colleges with a reported SAT score (988) can be used for this check
sat <- subset(d, is.finite(SAT_AVG) & SAT_AVG > 0)

stopifnot(nrow(sat) == 988)

# Gap between Low and High Pell colleges without and with SAT in the model
gap_without <- get_gap(sat, main_formula)
gap_with    <- get_gap(sat, sat_formula)

observed_reduction <- gap_without - gap_with


# -----Paired bootstrap --------------------------------------------------------

B <- as.integer(Sys.getenv("SENS_B", "5000"))

set.seed(2027)

boot_reduction <- replicate(B, {
  index <- sample.int(nrow(sat), size = nrow(sat), replace = TRUE)
  resample <- sat[index, ]
  
  get_gap(resample, main_formula) - get_gap(resample, sat_formula)
})

interval <- quantile(boot_reduction, probs = c(0.025, 0.975), na.rm = TRUE)

paired_results <- data.frame(
  N = nrow(sat),
  B = B,
  gap_without_SAT = gap_without,
  gap_with_SAT = gap_with,
  gap_reduction = observed_reduction,
  lower_95 = unname(interval[1]),
  upper_95 = unname(interval[2])
)

write.csv(paired_results, "output/paired_sat_bootstrap.csv", row.names = FALSE)

cat("\nPAIRED SAT BOOTSTRAP RESULTS\n")
print(paired_results)

cat("\nSensitivity analysis completed.\n")
