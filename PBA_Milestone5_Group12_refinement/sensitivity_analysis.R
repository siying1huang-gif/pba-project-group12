
# Group 12 - Final sensitivity analysis
# Does not overwrite the original analysis outputs.

d <- read.csv("data/processed/colleges.csv")

stopifnot(nrow(d) == 1660)
stopifnot(length(unique(d$UNITID)) == 1660)

dir.create("output", showWarnings = FALSE)

set.seed(2027)

# 1. Model specifications

expanded_formula <- MD_EARN_WNE_P10 ~
  factor(CONTROL) +
  PCIP52 + PCIP51 + PCIP42 + PCIP26 +
  PCIP13 + PCIP50 + PCIP14 + PCIP11

sat_formula <- update(
  expanded_formula, . ~ . + SAT_AVG
)

# 2. Fixed Pell group thresholds

cuts <- quantile(
  d$PCTPELL,
  probs = c(1/3, 2/3),
  na.rm = TRUE
)

d$pell <- cut(
  d$PCTPELL,
  breaks = c(-Inf, cuts, Inf),
  labels = c("Low", "Middle", "High"),
  include.lowest = TRUE
)

print(table(d$pell))
print(cuts)

# 3. Percentile ranking function

percentile <- function(x) {
  100 * (rank(x, ties.method = "average") - 1) /
    (length(x) - 1)
}

# 4. Calculate headline statistics

get_stats <- function(dat, formula) {
  
  fit <- lm(formula, data = dat)
  
  raw <- percentile(dat$MD_EARN_WNE_P10)
  adjusted <- percentile(residuals(fit))
  
  change <- adjusted - raw
  
  low <- dat$pell == "Low"
  middle <- dat$pell == "Middle"
  high <- dat$pell == "High"
  
  c(
    N = nrow(dat),
    R2 = summary(fit)$r.squared,
    
    move10 = 100 * mean(abs(change) >= 10),
    
    spearman = cor(
      raw, adjusted, method = "spearman"
    ),
    
    raw_gap =
      median(raw[low]) -
      median(raw[high]),
    
    adjusted_gap =
      median(adjusted[low]) -
      median(adjusted[high]),
    
    abs_middle_low =
      median(abs(change[middle])) -
      median(abs(change[low])),
    
    signed_high_low =
      median(change[high]) -
      median(change[low]),
    
    up_high_low =
      100 * (
        mean(change[high] >= 10) -
          mean(change[low] >= 10)
      )
  )
}

# 5. Influential-observation sensitivity

fit <- lm(expanded_formula, data = d)

cook <- cooks.distance(fit)

top5 <- order(cook, decreasing = TRUE)[1:5]

influential <- data.frame(
  UNITID = d$UNITID[top5],
  Institution = d$INSTNM[top5],
  Pell_group = d$pell[top5],
  Earnings = d$MD_EARN_WNE_P10[top5],
  Cooks_distance = cook[top5]
)

write.csv(
  influential,
  "output/influential_institutions.csv",
  row.names = FALSE
)

influence_results <- rbind(
  Full_sample = get_stats(
    d, expanded_formula
  ),
  Exclude_top_1 = get_stats(
    d[-top5[1], ], expanded_formula
  ),
  Exclude_top_5 = get_stats(
    d[-top5, ], expanded_formula
  )
)

write.csv(
  influence_results,
  "output/influence_sensitivity.csv"
)

cat("\nINFLUENTIAL INSTITUTIONS\n")
print(influential)

cat("\nINFLUENCE SENSITIVITY RESULTS\n")
print(round(influence_results, 4))

# 6. Same-sample SAT comparison

sat <- subset(
  d, is.finite(SAT_AVG) & SAT_AVG > 0
)

stopifnot(nrow(sat) == 988)

get_gap <- function(dat, formula) {
  
  fit <- lm(formula, data = dat)
  
  adjusted <- percentile(residuals(fit))
  
  median(adjusted[dat$pell == "Low"]) -
    median(adjusted[dat$pell == "High"])
}

gap_without <- get_gap(
  sat, expanded_formula
)

gap_with <- get_gap(
  sat, sat_formula
)

observed_reduction <- gap_without - gap_with

# 7. Paired bootstrap
# Both models use the same resampled institutions.

B <- as.integer(Sys.getenv("SENS_B", "5000"))

boot_reduction <- replicate(B, {
  
  index <- sample.int(
    nrow(sat),
    size = nrow(sat),
    replace = TRUE
  )
  
  sample_data <- sat[index, ]
  
  get_gap(sample_data, expanded_formula) -
    get_gap(sample_data, sat_formula)
})

ci <- quantile(
  boot_reduction,
  probs = c(0.025, 0.975),
  na.rm = TRUE
)

paired_results <- data.frame(
  N = nrow(sat),
  B = B,
  gap_without_SAT = gap_without,
  gap_with_SAT = gap_with,
  gap_reduction = observed_reduction,
  lower_95 = unname(ci[1]),
  upper_95 = unname(ci[2])
)

write.csv(
  paired_results,
  "output/paired_sat_bootstrap.csv",
  row.names = FALSE
)

cat("\nPAIRED SAT BOOTSTRAP RESULTS\n")
print(paired_results)

cat("\nSensitivity analysis completed.\n")
