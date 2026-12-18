# PBA Group 12 - Main analysis
#
# RQ: Do changes between raw and model-adjusted college earnings rankings differ
# across colleges with low, middle and high shares of Pell Grant students?
#
# Input: data/processed/colleges.csv   (made by prepare_data.R)
#
# Output (written to output/ and figures/): models.csv, groups.csv, rank_bands.csv, 
# institution_ranks.csv, bootstrap.csv, coefficients_HC2.csv, vif.csv, diagnostics.csv,
# diagnostics.png, ranks.png, sessionInfo.txt
#
# Packages (install once): dplyr, ggplot2, lmtest, sandwich, car


# -----Packages and folders ----------------------------------------------------

library(dplyr)
library(ggplot2)
library(lmtest)     # for diagnostics 
library(sandwich)   # for diagnostics 
library(car)        # for diagnostics 

dir.create("output", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# -----Data and checks ---------------------------------------------------------

# One row is one college (1,660 colleges: public or private nonprofit,
# predominantly bachelor's-degree granting, with complete data)

d <- read.csv("data/processed/colleges.csv")

stopifnot(nrow(d) == 1660)
stopifnot(!anyDuplicated(d$UNITID))
stopifnot(all(d$PCTPELL >= 0 & d$PCTPELL <= 1))


# -----Settings ----------------------------------------------------------------

fields_6 <- c("PCIP52", "PCIP51", "PCIP42", "PCIP26", "PCIP13", "PCIP50")
fields_8 <- c(fields_6, "PCIP14", "PCIP11")

# Pell groups: thirds of the Pell share across all 1,660 colleges
pell_cuts   <- quantile(d$PCTPELL, c(1 / 3, 2 / 3))
pell_labels <- c("Low", "Middle", "High")

# Number of bootstrap repetitions 
B <- as.integer(Sys.getenv("BOOT_B", "5000"))
stopifnot(B >= 100)


# -----Helper functions --------------------------------------------------------

# Percentile rank from 0 (lowest) to 100 (highest)
rank_pct <- function(x) {
  100 * (rank(x, ties.method = "average") - 1) / (length(x) - 1)
}

# Model formula - earnings explained by sector plus a set of predictors
make_formula <- function(predictors, log = FALSE) {
  outcome <- if (log) "log(MD_EARN_WNE_P10)" else "MD_EARN_WNE_P10"
  reformulate(c("factor(CONTROL)", predictors), response = outcome)
}

# Fit one model and compute the rank shift of every college
run_model <- function(dat, formula) {
  fit <- lm(formula, data = dat, na.action = na.fail)
  
  raw      <- rank_pct(dat$MD_EARN_WNE_P10)
  adjusted <- rank_pct(residuals(fit))
  
  ranks <- data.frame(
    UNITID   = dat$UNITID,
    pell     = cut(dat$PCTPELL, c(-Inf, pell_cuts, Inf), labels = pell_labels),
    raw      = raw,
    adjusted = adjusted,
    shift    = adjusted - raw,
    band     = cut(raw, c(0, 25, 50, 75, 100), include.lowest = TRUE)
  )
  
  list(fit = fit, ranks = ranks)
}

# 6 comparisons between Pell groups, used for the bootstrap intervals
compare_groups <- function(ranks) {
  shift_of <- function(g) ranks$shift[ranks$pell == g]
  
  size   <- function(g) median(abs(shift_of(g)))       # typical size of shift
  signed <- function(g) median(shift_of(g))            # typical direction
  up10   <- function(g) 100 * mean(shift_of(g) >= 10)  # % moving up 10+ points
  
  # Size of the shift among colleges that start in the bottom quarter
  size_bottom <- function(g) {
    median(abs(ranks$shift[ranks$pell == g & ranks$raw <= 25]))
  }
  
  c(
    abs_middle_low  = size("Middle") - size("Low"),
    abs_high_low    = size("High") - size("Low"),
    signed_high_low = signed("High") - signed("Low"),
    up_high_low     = up10("High") - up10("Low"),
    bottom_low_high = size_bottom("Low") - size_bottom("High"),
    median_rank_gap = median(ranks$adjusted[ranks$pell == "Low"]) -
      median(ranks$adjusted[ranks$pell == "High"])
  )
}

# Bootstrap
bootstrap_intervals <- function(dat, formula) {
  set.seed(2026)
  
  draws <- replicate(B, {
    resample <- dat[sample.int(nrow(dat), replace = TRUE), ]
    compare_groups(run_model(resample, formula)$ranks)
  })
  
  estimate <- compare_groups(run_model(dat, formula)$ranks)
  
  data.frame(
    comparison = names(estimate),
    estimate   = unname(estimate),
    lower      = apply(draws, 1, quantile, 0.025),
    upper      = apply(draws, 1, quantile, 0.975)
  )
}


# -----Models ------------------------------------------------------------------

# Colleges that report an SAT score 
sat_colleges <- subset(d, is.finite(SAT_AVG) & SAT_AVG > 0)

# Each entry holds the data and the formula of one model
models <- list(
  Baseline   = list(d,            make_formula(fields_6)),
  Expanded   = list(d,            make_formula(fields_8)),
  Log        = list(d,            make_formula(fields_8, log = TRUE)),
  SAT_subset = list(sat_colleges, make_formula(fields_8)),
  SAT_added  = list(sat_colleges, make_formula(c(fields_8, "SAT_AVG"))),
  Pell_added = list(d,            make_formula(c(fields_8, "PCTPELL")))
)

fits <- lapply(models, function(m) run_model(m[[1]], m[[2]]))


# -----Summary tables ----------------------------------------------------------

# One row per model: fit and overall amount of movement
models_table <- bind_rows(lapply(names(fits), function(name) {
  fit   <- fits[[name]]$fit
  ranks <- fits[[name]]$ranks
  
  data.frame(
    model       = name,
    N           = nrow(ranks),
    R2          = summary(fit)$r.squared,
    adjusted_R2 = summary(fit)$adj.r.squared,
    spearman    = cor(ranks$raw, ranks$adjusted, method = "spearman"),
    move10      = 100 * mean(abs(ranks$shift) >= 10)
  )
}))

# One row per model and Pell group: ranks and shifts
groups_table <- bind_rows(lapply(names(fits), function(name) {
  fits[[name]]$ranks |>
    group_by(pell) |>
    summarise(
      N        = n(),
      raw      = median(raw),
      adjusted = median(adjusted),
      signed   = median(shift),
      absolute = median(abs(shift)),
      up10     = 100 * mean(shift >= 10),
      down10   = 100 * mean(shift <= -10),
      .groups  = "drop"
    ) |>
    mutate(model = name, .before = 1)
}))

# Shifts within the four starting quarters of the raw ranking (main model)
bands_table <- fits$Expanded$ranks |>
  group_by(pell, band) |>
  summarise(
    N        = n(),
    absolute = median(abs(shift)),
    signed   = median(shift),
    .groups  = "drop"
  )

write.csv(models_table, "output/models.csv", row.names = FALSE)
write.csv(groups_table, "output/groups.csv", row.names = FALSE)
write.csv(fits$Expanded$ranks, "output/institution_ranks.csv", row.names = FALSE)
write.csv(bands_table, "output/rank_bands.csv", row.names = FALSE)


# -----Bootstrap confidence intervals ------------------------------------------

# The pell_cuts stay fixed, so the Low, Middle and High groups contain the same
# colleges in every repetition (takes some time)
intervals <- bind_rows(lapply(names(models), function(name) {
  bootstrap_intervals(models[[name]][[1]], models[[name]][[2]]) |>
    mutate(model = name, .before = 1)
}))

write.csv(intervals, "output/bootstrap.csv", row.names = FALSE)
writeLines(as.character(B), "output/bootstrap_B.txt")


# -----Model diagnostics (main model) ------------------------------------------
# extra checks: 
# - Robust (HC2) standard errors: p-values that stay valid even if the
#     spread of the residuals differs between colleges
# - VIF: shows whether predictors overlap too much (preferably values below about 
#     5 
# - Breusch-Pagan test: tests whether the spread of the residuals is equal
#     for all colleges (a small p-value means it is not)
# - Cook's distance: shows how strongly one college changes the fitted line

main_fit <- fits$Expanded$fit

robust_test <- coeftest(main_fit, vcov. = vcovHC(main_fit, type = "HC2"))
write.csv(
  as.data.frame(unclass(robust_test)),
  "output/coefficients_HC2.csv"
)

vif_values <- vif(main_fit)
write.csv(
  data.frame(term = names(vif_values), VIF = as.numeric(vif_values)),
  "output/vif.csv",
  row.names = FALSE
)

bp_test <- bptest(main_fit)
write.csv(
  data.frame(
    BP       = unname(bp_test$statistic),
    p        = bp_test$p.value,
    max_cook = max(cooks.distance(main_fit))
  ),
  "output/diagnostics.csv",
  row.names = FALSE
)

# The four standard residual plots of the main model
png("figures/diagnostics.png", width = 1500, height = 1200, res = 150)
par(mfrow = c(2, 2))
plot(main_fit)
dev.off()


# -----Figure --------------------------------------------------------------------

# Median adjusted rank of each Pell group in three of the models
ranks_plot <- ggplot(
  filter(groups_table, model %in% c("Expanded", "SAT_subset", "SAT_added")),
  aes(pell, adjusted, fill = model)
) +
  geom_col(position = "dodge") +
  labs(x = "Pell group", y = "Median adjusted percentile", fill = "Model") +
  theme_minimal()

ggsave("figures/ranks.png", ranks_plot, width = 8, height = 5, dpi = 300)


# -----Record the software versions --------------------------------------------

writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")

cat("Main analysis completed.\n")
