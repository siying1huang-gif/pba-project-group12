# PBA Group 12 - Analysis code
#
# RQ: Do changes between raw and model-adjusted college earnings rankings differ
# across colleges with low, middle and high shares of Pell Grant students?
#
# HOW TO RUN: open PBA_final-project.Rproj, then run this file from top to bottom
# (click "Source", or press Ctrl+Shift+Enter). 
# Run once if needed: install.packages(c("dplyr", "readr", "ggplot2", "broom"))

# WORKING COMMENTS AT THE BEGINNINGS OF CHUNKS OF CODES THAT HAVE TO BE DELETED 
# MARKING WHETHER THE CODE IS FULLY OR PARTIALLY FROM PREVIOUS MILESTONES


# -----SETUP-----

# TO BE DELETED - NEW 
# Loading the packages and defining the folders for data, figures and tables
library(dplyr)
library(readr)
library(ggplot2)
library(broom)

folder    <- "PBA_Milestone5_Group12"
data_file <- file.path(folder, "data/processed/milestone4_colleges.csv")
raw_file  <- file.path(folder, "data/raw/Most-Recent-Cohorts-Institution_06102026.csv")
fig_dir   <- file.path(folder, "figures")
out_dir   <- file.path(folder, "output")
dir.create(fig_dir, showWarnings = FALSE)
dir.create(out_dir, showWarnings = FALSE)

# TO BE DELETED - COPIED FROM M4; UNCHANGED
# The six degree fields used to predict earnings (business, health, psychology,
# biological sciences, education, visual and performing arts)
fields <- c("PCIP52", "PCIP51", "PCIP42", "PCIP26", "PCIP13", "PCIP50")

# TO BE DELETED - M3 + WHITE BACKGR
# One shared theme for all the charts 
plot_theme <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10),
        plot.caption = element_text(size = 8),
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", color = NA))


# -----DATA-----

# TO BE DELETED - ADAPTED FROM M2 - REWRITTEN WITH DPLYR. RUNS ONLY IF THE LARGE RAW FILE IS IN data/raw/
# Build the small data file from the large raw Scorecard file. Runs only if the 
# raw file is present
if (file.exists(raw_file)) {
  all_columns  <- names(read_csv(raw_file, n_max = 0, show_col_types = FALSE))
  pcip_columns <- grep("^PCIP[0-9]{2}$", all_columns, value = TRUE)
  numbers <- c("PREDDEG", "CONTROL", "PCTPELL", "MD_EARN_WNE_P10", "SAT_AVG")
  
  raw <- read_csv(raw_file,
                  col_select = all_of(c("UNITID", "INSTNM", numbers, pcip_columns)),
                  col_types = cols(.default = col_character()),
                  na = c("", "NA", "NULL", "PS", "PrivacySuppressed")) |>
    mutate(across(all_of(c("UNITID", numbers, pcip_columns)), as.numeric))
  
  bachelors <- raw |> filter(PREDDEG == 3, CONTROL %in% c(1, 2))
  complete  <- bachelors |> filter(!is.na(MD_EARN_WNE_P10), !is.na(PCTPELL))
  
  cat("All institutions:", nrow(raw), "\n")
  cat("Public/nonprofit bachelor's:", nrow(bachelors), "\n")
  cat("With earnings and Pell share:", nrow(complete), "\n")
  
  # Check that our six fields are the six largest average award shares
  print(head(sort(colMeans(complete[pcip_columns], na.rm = TRUE),
                  decreasing = TRUE), 10))
  
  if (!file.exists(data_file)) {
    dir.create(dirname(data_file), recursive = TRUE, showWarnings = FALSE)
    write_csv(select(complete, UNITID, INSTNM, PREDDEG, CONTROL, PCTPELL,
                     MD_EARN_WNE_P10, SAT_AVG, all_of(fields)),
              data_file, na = "")
  }
}

# TO BE DELETED - ADAPTED FROM M4- READS THE SMALL DATA FILE AND KEEPS COMPLETE ROWS
# Read the small data file and keep public and private nonprofit bachelor's colleges
# with complete data.
required <- c("UNITID", "PREDDEG", "PCTPELL", "MD_EARN_WNE_P10", "CONTROL", fields)
d <- read.csv(data_file, stringsAsFactors = FALSE,
              na.strings = c("", "NA", "NULL", "PrivacySuppressed"))
d <- d[which(d$PREDDEG == 3 & d$CONTROL %in% c(1, 2)), , drop = FALSE]
d <- d[complete.cases(d[required]), , drop = FALSE]

# TO BE DELETED - COPIED FROM M4 ; UNCHANGED
# Safety checks - stop with an error if the data look wrong
stopifnot(nrow(d) > 1, !anyDuplicated(d$UNITID),
          all(d$PCTPELL >= 0 & d$PCTPELL <= 1))
nrow(d)                      # 1660


# -----HELPER FUNCTIONS-----

# TO BE DELETED - ADAPTED FROM M4 - PLAIN HYPHENS IN band_labels SO THEY DISPLAY ON EVERY COMPUTER
# Percentile rank function (0 = lowest, 100 = highest), group labels and the model formula
rank_pct <- function(x) 100 * (rank(x, ties.method = "average") - 1)/(length(x)-1)
pell_labels <- c("Low", "Middle", "High")
band_labels <- c("0-25", ">25-50", ">50-75", ">75-100")
model_formula <- reformulate(c("factor(CONTROL)", fields), "MD_EARN_WNE_P10")

# TO BE DELETED - ADAPTED FROM M4 - SAME STEPS, BUT THE MODEL AND THE PELL CUT-OFFS CAN NOW BE CHANGED SO THE EXTRA CHECKS REUSE THEM
# Pipeline that fits the model, builds raw and adjusted ranks, the rank shift,
# the Pell group and the starting-rank band for every college
pipeline <- function(dat, formula = model_formula, cuts = NULL) {
  model <- lm(formula, data = dat, na.action = na.fail)
  raw <- rank_pct(dat$MD_EARN_WNE_P10)
  adj <- rank_pct(residuals(model))
  if (is.null(cuts)) cuts <- quantile(dat$PCTPELL, c(1/3, 2/3), names = FALSE)
  data.frame(raw = raw, adjusted = adj, shift = adj - raw,
             pell = cut(dat$PCTPELL, c(-Inf, cuts, Inf), labels = pell_labels),
             band = cut(raw, c(0,25,50,75,100), labels = band_labels,
                        include.lowest = TRUE))
}


# -----DESCRIBING THE DATA-----

# TO BE DELETED - COPIED FROM M4 ; UNCHANGED
# Pell share cut-offs that split the colleges into three equal-sized groups
cuts <- quantile(d$PCTPELL, c(1/3, 2/3), names = FALSE)
cuts

# TO BE DELETED - NEW 
# Add the Pell group, the sector and an SAT indicator; then describe each group
d <- d |>
  mutate(pell = cut(PCTPELL, c(-Inf, cuts, Inf), labels = pell_labels),
         sector = if_else(CONTROL == 1, "Public", "Private nonprofit"),
         reports_sat = !is.na(SAT_AVG))

group_description <- d |>
  group_by(pell) |>
  summarize(n = n(),
            mean_pell = 100 * mean(PCTPELL),
            median_earnings = median(MD_EARN_WNE_P10),
            pct_public = 100 * mean(CONTROL == 1),
            pct_reports_sat = 100 * mean(reports_sat),
            median_sat = median(SAT_AVG, na.rm = TRUE),
            across(all_of(fields), \(x) 100 * mean(x)))
print(group_description, width = Inf)
write_csv(group_description, file.path(out_dir, "table1_pell_groups.csv"))

# TO BE DELETED - NEW 
# Compare colleges with and without an SAT score
d |>
  group_by(reports_sat) |>
  summarize(n = n(), mean_pell = 100 * mean(PCTPELL),
            median_earnings = median(MD_EARN_WNE_P10))

# TO BE DELETED - ADAPTED FROM M3 FIGURE 1: MEDIAN EARNINGS INSTEAD OF MEAN EARNINGS
# CAUSE WE USE MEDIAN EVERYWHERE ELSE 
# Figure 1: Pell share against median earnings, one dot per college
figure1 <- ggplot(d, aes(x = PCTPELL * 100, y = MD_EARN_WNE_P10)) +
  geom_point(alpha = 0.35, color = "#477EA8", size = 1.35) +
  geom_smooth(method = "lm", se = FALSE, color = "#B64B44", linewidth = 0.85) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  scale_y_continuous(labels = scales::label_dollar()) +
  labs(title = "Pell Grant share vs. median earnings",
       subtitle = "Public and private nonprofit bachelor's institutions",
       x = "Students receiving Pell Grants (%)",
       y = "Median earnings 10 years after entry (USD)",
       caption = paste0("Source: College Scorecard (2026 file) | n = ", nrow(d))) +
  plot_theme
figure1
ggsave(file.path(fig_dir, "fig1_pell_vs_earnings.png"), figure1,
       width = 8.3, height = 5.2, dpi = 300)

# TO BE DELETED - ADAPTED FROM M3 - CHANGED THE NAME AND PATH 
# Figure 2: Pell share against average SAT score, for colleges that report SAT
sat_sample <- subset(d, is.finite(SAT_AVG) & SAT_AVG > 0)
figure2 <- ggplot(sat_sample, aes(x = PCTPELL * 100, y = SAT_AVG)) +
  geom_point(alpha = 0.35, color = "#477EA8", size = 1.35) +
  geom_smooth(method = "lm", se = FALSE, color = "#B64B44", linewidth = 0.85) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(title = "Pell Grant share vs. average SAT score",
       subtitle = "Institutions with available SAT data",
       x = "Students receiving Pell Grants (%)",
       y = "Average SAT score",
       caption = paste0("Source: College Scorecard (2026 file) | n = ", nrow(sat_sample))) +
  plot_theme
figure2
ggsave(file.path(fig_dir, "fig2_pell_vs_sat.png"), figure2,
       width = 8.3, height = 5.2, dpi = 300)

# TO BE DELETED - NEW 
# Correlations of Pell share with earnings and with SAT
cor(d$PCTPELL, d$MD_EARN_WNE_P10)
cor(sat_sample$PCTPELL, sat_sample$SAT_AVG)


# -----MAIN MODEL AND RANKINGS-----

# TO BE DELETED - NEW 
# Fit the main earnings model (Pell share is deliberately not in it) and save its
# coefficients and fit
main_model <- lm(model_formula, data = d)
# field shares are proportions (0-1), so "per 10 points" = estimate * 0.1
coefficients_table <- tidy(main_model) |>
  mutate(per_10_points = if_else(grepl("^PCIP", term), estimate * 0.1, estimate))
coefficients_table
glance(main_model) |> select(r.squared, adj.r.squared, nobs)
write_csv(coefficients_table, file.path(out_dir, "table2_main_model.csv"))

# TO BE DELETED - COPIED FROM M4 ; UNCHANGED.
# Raw and adjusted ranks and rank shifts for every college in the main model
a <- pipeline(d)


# -----COMPARING THE PELL GROUPS-----

# TO BE DELETED - COPIED FROM M4 - UNCHANGED.
# Summary table of the rank shifts by Pell group, overall and within each starting-rank band
interval <- function(x) sprintf("%.2f [%.2f, %.2f]", median(x),
                                quantile(x,.25), quantile(x,.75))
summary_row <- function(x, band, pell) {
  data.frame(Band = band, Pell = pell, N = nrow(x),
             Signed = interval(x$shift), Absolute = interval(abs(x$shift)),
             Up = sprintf("%.1f", 100*mean(x$shift >= 10)),
             Down = sprintf("%.1f", 100*mean(x$shift <= -10)))
}
main_table <- do.call(rbind, lapply(c("All ranks", band_labels), function(b) {
  do.call(rbind, lapply(pell_labels, function(p) {
    x <- a[a$pell == p & (b == "All ranks" | a$band == b), ]
    summary_row(x, b, p)
  }))
}))
main_table
write_csv(main_table, file.path(out_dir, "table3_shifts.csv"))

# TO BE DELETED - NEW
# Rank correlation (Spearman) between raw and adjusted ranks, overall and by Pell group
cor(a$raw, a$adjusted, method = "spearman")
a |>
  group_by(pell) |>
  summarize(spearman = cor(raw, adjusted, method = "spearman"))


# -----CHARTS OF THE RANK SHIFTS-----

# TO BE DELETED - ALL NEW CODE IN THIS SECTION 

pell_colors <- c(Low = "#477EA8", Middle = "#9A9A9A", High = "#B64B44")

# Figure 3: raw rank against adjusted rank, one panel per Pell group
figure3 <- ggplot(a, aes(x = raw, y = adjusted)) +
  geom_point(alpha = 0.35, color = "#477EA8", size = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  facet_wrap(~ pell) +
  labs(title = "Raw rank vs. adjusted rank", subtitle = "On the dashed line = no change",
       x = "Raw percentile rank", y = "Adjusted percentile rank") +
  plot_theme

# Figure 4: rank shift against starting (raw) rank, one panel per Pell group
figure4 <- ggplot(a, aes(x = raw, y = shift, color = pell)) +
  geom_point(alpha = 0.35, size = 1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE, color = "black") +
  facet_wrap(~ pell) +
  scale_color_manual(values = pell_colors, guide = "none") +
  labs(title = "Rank shift by starting position",
       x = "Raw percentile rank", y = "Shift (percentile points)") +
  plot_theme

# Figure 5: signed rank shift by Pell group (direction of the shifts)
figure5 <- ggplot(a, aes(x = pell, y = shift, fill = pell)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(values = pell_colors, guide = "none") +
  labs(title = "Signed rank shift by Pell group",
       x = "Pell group", y = "Shift (percentile points)") +
  plot_theme

# Figure 6: size of the rank shift within each starting-rank band
figure6 <- ggplot(a, aes(x = band, y = abs(shift), fill = pell)) +
  geom_boxplot(outlier.size = 0.6) +
  scale_fill_manual(values = pell_colors) +
  labs(title = "Size of rank shift within similar starting ranks",
       x = "Starting (raw) rank band", y = "Absolute shift (percentile points)",
       fill = "Pell group") +
  plot_theme

# Figure 7: share of colleges in each group that move up or down by 10 points or more
movers <- a |>
  group_by(pell) |>
  summarize(Up = 100 * mean(shift >= 10), Down = 100 * mean(shift <= -10))
movers_long <- bind_rows(
  movers |> transmute(pell, direction = "Up 10+", percent = Up),
  movers |> transmute(pell, direction = "Down 10+", percent = Down))

figure7 <- ggplot(movers_long, aes(x = pell, y = percent, fill = direction)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Up 10+" = "#3C7D5A", "Down 10+" = "#C98A2E")) +
  labs(title = "Colleges moving at least 10 percentile points",
       x = "Pell group", y = "Percent of colleges in the group", fill = NULL) +
  plot_theme

figure3; figure4; figure5; figure6; figure7
ggsave(file.path(fig_dir, "fig3_raw_vs_adjusted.png"), figure3, width = 9, height = 4, dpi = 300)
ggsave(file.path(fig_dir, "fig4_shift_vs_start.png"), figure4, width = 9, height = 4, dpi = 300)
ggsave(file.path(fig_dir, "fig5_signed_shift.png"), figure5, width = 7, height = 4.5, dpi = 300)
ggsave(file.path(fig_dir, "fig6_shift_by_band.png"), figure6, width = 8.3, height = 4.8, dpi = 300)
ggsave(file.path(fig_dir, "fig7_movers.png"), figure7, width = 7, height = 4.5, dpi = 300)


# -----BOOTSTRAP CONFIDENCE INTERVALS-----

# TO BE DELETED - ADAPTED FROM M4 - SIZE FROM M4, DIRECTION IS NEW
# Function that computes the six differences between Pell groups that we want
# intervals for (three about size of shifts, three about direction)
contrast <- function(z) {
  med <- function(p) median(abs(z$shift[z$pell == p]))
  bottom <- function(p) median(abs(z$shift[z$pell == p & z$band == band_labels[1]]))
  signed <- function(p) median(z$shift[z$pell == p])
  up <- function(p) 100 * mean(z$shift[z$pell == p] >= 10)
  down <- function(p) 100 * mean(z$shift[z$pell == p] <= -10)
  c("Size: Middle - Low"              = med("Middle") - med("Low"),
    "Size: High - Low"                = med("High") - med("Low"),
    "Size, bottom quarter: Low - High" = bottom("Low") - bottom("High"),
    "Signed shift: High - Low"        = signed("High") - signed("Low"),
    "% up 10+: High - Low"            = up("High") - up("Low"),
    "% down 10+: High - Low"          = down("High") - down("Low"))
}

# TO BE DELETED - NEW - REPLACES THE WRITTEN RANDOM NUMBER GENERATOR IN M4 WITH A FOR LOOP AND slice_sample AS IN PROF SLIDES
# Bootstrap function: re-sample the colleges with replacement, repeat the whole
# analysis in every sample and take 95% intervals from the results
bootstrap <- function(dat, formula = model_formula, cuts = NULL, B = 1000) {
  set.seed(2026)
  results <- vector("list", B)
  for (i in 1:B) {
    resample <- slice_sample(dat, prop = 1, replace = TRUE)
    results[[i]] <- contrast(pipeline(resample, formula, cuts))
  }
  boot <- do.call(rbind, results)
  estimate <- contrast(pipeline(dat, formula, cuts))
  list(draws = boot,
       table = data.frame(comparison = names(estimate),
                          estimate = unname(estimate),
                          lower_95 = apply(boot, 2, quantile, 0.025),
                          upper_95 = apply(boot, 2, quantile, 0.975),
                          row.names = NULL))
}

# TO BE DELETED - NEW 
# Run the bootstrap for the main model and save the table of intervals
main_boot <- bootstrap(d)          # takes a little while
main_boot$table
write_csv(main_boot$table, file.path(out_dir, "table4_bootstrap.csv"))

# TO BE DELETED - NEW
# Figure 8: distribution of each bootstrap difference
draws <- as.data.frame(main_boot$draws)
draws_long <- bind_rows(lapply(names(draws), function(v)
  data.frame(comparison = v, value = draws[[v]])))
figure8 <- ggplot(draws_long, aes(x = value)) +
  geom_histogram(bins = 30, fill = "#477EA8", color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ comparison, scales = "free") +
  labs(title = "Bootstrap distributions of the group differences",
       x = "Difference", y = "Bootstrap samples") +
  plot_theme
figure8
ggsave(file.path(fig_dir, "fig8_bootstrap.png"), figure8, width = 10, height = 5.5, dpi = 300)


# -----SENSITIVITY CHECKS WITH OTHER MODELS AND SAMPLES-----

#TO BE DELETED - ALL NEW IN THIS SECTION 

# Define the four setups: the main model, the main model on the SAT sample, the SAT
# sample with SAT added, and all colleges with Pell share added. The Pell cut-offs
# stay the same as in the main analysis, so "Low", "Middle" and "High" always mean
# the same colleges.
sat_formula  <- update(model_formula, . ~ . + SAT_AVG)
pell_formula <- update(model_formula, . ~ . + PCTPELL)

checks <- list(
  "1 Main model"            = list(data = d,          formula = model_formula),
  "2 SAT sample, main"      = list(data = sat_sample, formula = model_formula),
  "3 SAT sample, plus SAT"  = list(data = sat_sample, formula = sat_formula),
  "4 All colleges, plus Pell" = list(data = d,        formula = pell_formula))

# Rank shifts by Pell group in every setup
check_groups <- bind_rows(lapply(names(checks), function(nm) {
  s <- checks[[nm]]
  pipeline(s$data, s$formula, cuts) |>
    group_by(pell) |>
    summarize(n = n(),
              median_signed = median(shift),
              median_abs = median(abs(shift)),
              up_10 = 100 * mean(shift >= 10),
              down_10 = 100 * mean(shift <= -10)) |>
    mutate(check = nm, .before = 1)
}))
print(check_groups, n = Inf)
write_csv(check_groups, file.path(out_dir, "table5_checks_groups.csv"))

# How much each setup's model explains and how similar its adjusted ranking is to the raw one
check_models <- bind_rows(lapply(names(checks), function(nm) {
  s <- checks[[nm]]
  fit <- lm(s$formula, data = s$data)
  r <- pipeline(s$data, s$formula, cuts)
  data.frame(check = nm, n = nrow(s$data),
             r_squared = summary(fit)$r.squared,
             adj_r_squared = summary(fit)$adj.r.squared,
             spearman = cor(r$raw, r$adjusted, method = "spearman"))
}))
check_models
write_csv(check_models, file.path(out_dir, "table6_checks_models.csv"))

# Bootstrap intervals for the group differences in every setup (takes a while)
check_intervals <- bind_rows(lapply(names(checks), function(nm) {
  s <- checks[[nm]]
  bootstrap(s$data, s$formula, cuts)$table |> mutate(check = nm, .before = 1)
}))
check_intervals
write_csv(check_intervals, file.path(out_dir, "table7_checks_intervals.csv"))

# Figure 9: group differences with 95% intervals in every setup
figure9 <- ggplot(check_intervals, aes(x = estimate, y = check)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = lower_95, xmax = upper_95), height = 0.2) +
  geom_point(size = 2, color = "#B64B44") +
  scale_y_discrete(limits = rev) +
  facet_wrap(~ comparison, scales = "free_x") +
  labs(title = "Do the group differences hold under other setups?",
       subtitle = "Point = estimate, line = 95% bootstrap interval",
       x = "Difference between Pell groups", y = NULL) +
  plot_theme
figure9
ggsave(file.path(fig_dir, "fig9_checks.png"), figure9, width = 12, height = 6, dpi = 300)


# -----ADJUSTED RANKINGS BY PELL GROUP-----

#TO BE DELETED = ENTIRE SECTION NEW

# Raw and adjusted ranks of the three Pell groups in the main model
main_ranks <- pipeline(d, model_formula, cuts)

ranks_long <- bind_rows(
  data.frame(pell = main_ranks$pell, rank = main_ranks$raw,      type = "Raw ranking"),
  data.frame(pell = main_ranks$pell, rank = main_ranks$adjusted, type = "Adjusted ranking"))
ranks_long$type <- factor(ranks_long$type, levels = c("Raw ranking", "Adjusted ranking"))

rank_summary <- ranks_long |>
  group_by(type, pell) |>
  summarize(n = n(), mean_rank = mean(rank), median_rank = median(rank),
            q25 = quantile(rank, 0.25), q75 = quantile(rank, 0.75), .groups = "drop")
rank_summary
write_csv(rank_summary, file.path(out_dir, "table8_rank_summary.csv"))

# Figure 10: raw and adjusted rank distributions by Pell group
figure10 <- ggplot(ranks_long, aes(x = pell, y = rank, fill = type)) +
  geom_boxplot(outlier.alpha = 0.3, width = 0.65) +
  scale_fill_manual(values = c("Raw ranking" = "#9A9A9A", "Adjusted ranking" = "#477EA8")) +
  labs(title = "Where each Pell group sits: raw and adjusted ranking",
       subtitle = "Percentile rank (100 = highest earnings or highest residual), main model",
       x = "Pell group", y = "Percentile rank", fill = NULL) +
  plot_theme
figure10
ggsave(file.path(fig_dir, "fig10_rank_distributions.png"), figure10, width = 8, height = 5, dpi = 300)

# Median raw and median adjusted rank of each Pell group in all four setups
setup_ranks <- bind_rows(lapply(names(checks), function(nm) {
  s <- checks[[nm]]
  pipeline(s$data, s$formula, cuts) |>
    group_by(pell) |>
    summarize(median_raw = median(raw), median_adjusted = median(adjusted),
              .groups = "drop") |>
    mutate(check = nm, .before = 1)
}))
setup_ranks
write_csv(setup_ranks, file.path(out_dir, "table9_setup_median_ranks.csv"))

# Figure 11: the move from raw to adjusted median rank for each group and setup
figure11 <- ggplot(setup_ranks, aes(x = pell)) +
  geom_segment(aes(xend = pell, y = median_raw, yend = median_adjusted),
               arrow = arrow(length = unit(0.15, "cm")), color = "#444444") +
  geom_point(aes(y = median_raw), color = "#9A9A9A", size = 3) +
  geom_point(aes(y = median_adjusted, fill = pell), shape = 21, color = "black", size = 3.2) +
  scale_fill_manual(values = pell_colors, guide = "none") +
  facet_wrap(~ check, nrow = 1) +
  labs(title = "Median rank of each Pell group before and after adjusting",
       subtitle = "Grey dot = raw ranking, coloured dot = adjusted ranking, arrow shows the move",
       x = "Pell group", y = "Median percentile rank") +
  plot_theme
figure11
ggsave(file.path(fig_dir, "fig11_median_ranks_setups.png"), figure11, width = 12, height = 5, dpi = 300)

# Make-up of each quarter of the ranking by Pell group, before and after adjusting
composition <- bind_rows(
  data.frame(pell = main_ranks$pell, type = "Raw ranking",
             quarter = cut(main_ranks$raw,      c(0,25,50,75,100), labels = band_labels, include.lowest = TRUE)),
  data.frame(pell = main_ranks$pell, type = "Adjusted ranking",
             quarter = cut(main_ranks$adjusted, c(0,25,50,75,100), labels = band_labels, include.lowest = TRUE))) |>
  count(type, quarter, pell) |>
  group_by(type, quarter) |>
  mutate(share = 100 * n / sum(n)) |>
  ungroup()
composition$type <- factor(composition$type, levels = c("Raw ranking", "Adjusted ranking"))
composition
write_csv(composition, file.path(out_dir, "table10_composition.csv"))

# Figure 12: the same quarter make-up as stacked bars
figure12 <- ggplot(composition, aes(x = quarter, y = share, fill = pell)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = pell_colors) +
  facet_wrap(~ type) +
  labs(title = "Who is in each quarter of the ranking?",
       subtitle = "Share of the colleges in that quarter that belong to each Pell group, main model",
       x = "Quarter of the ranking (percentile band, 0 = lowest)", y = "Percent of colleges in the quarter",
       fill = "Pell group") +
  plot_theme
figure12
ggsave(file.path(fig_dir, "fig12_composition.png"), figure12, width = 10, height = 5, dpi = 300)
