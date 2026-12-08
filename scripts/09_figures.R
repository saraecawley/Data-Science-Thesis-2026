# 09_figures.R
# SUMMARY ... figures + tables for Results section
# input: 04_model_setup.R, data/results/shap_results.rds -> output: output/(figures and tables)

library(here)
library(ggplot2)
source(here("scripts", "04_model_setup.R"))
shap_results <- readRDS(here("data", "results", "shap_results.rds"))
stability <- shap_results$stab
dir.create(here("output"), showWarnings = FALSE)

# Easily-readable variable labels for figures/tables
var_labels <- c(school_type = "School Type", total_enrollment = "Total Enrollment",
                pct_eng_learn = "% English Learners", pct_spec_ed = "% Students w/ Disabilities",
                pct_econ_disadv = "% Econ. Disadvantaged", simpson_index = "Modified Simpson Index")

# Helper function: round numeric cols (3 decimals) & save outputs to output/
save_tbl <- function(d, file) {
  d |> mutate(across(where(is.numeric), \(x) round(x, 3))) |>
    write.csv(here("output", file), row.names = FALSE)
}

# SAMPLE_BY_YEAR TABLE: schools and on-track rates per SY
sample_by_year <- model_data |>
  group_by(school_year) |>
  summarise(n_schools = n(), mean_rate = mean(on_track_rate), sd_rate = sd(on_track_rate))
save_tbl(sample_by_year, "sample_by_year.csv")

# SHAP IMPORTANCE: main model importance + seed range + bootstrap 95% CI
shap_imp_plot <- data.frame(
  variable = var_labels[names(shap_results$main_imp)],
  main = shap_results$main_imp,
  seed_low = apply(shap_results$seed_imp, 2, min),
  seed_high = apply(shap_results$seed_imp, 2, max),
  boot_low = apply(shap_results$boot_imp, 2, quantile, 0.025),
  boot_high = apply(shap_results$boot_imp, 2, quantile, 0.975),
  row.names = NULL)
shap_imp_plot$variable <- factor(shap_imp_plot$variable, levels = shap_imp_plot$variable[order(shap_imp_plot$main)])

# SHAP IMPORTANCE GGPLOT: thin line = bootstrap CI; thick line = range across seeds; dot = main model
ggplot(shap_imp_plot, aes(x = main, y = variable)) +
  geom_linerange(aes(xmin = boot_low, xmax = boot_high), color = "grey60", linewidth = 0.6) +
  geom_linerange(aes(xmin = seed_low, xmax = seed_high), color = "#2a6ebb", linewidth = 2.5) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Mean |SHAP| (percentage points of FOT rate)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
ggsave(here("output", "importance.png"), width = 6.5, height = 3.5, dpi = 300)

# Importance within each test SY
save_tbl(cbind(school_year = rownames(shap_results$year_imp), as.data.frame(shap_results$year_imp)), "importance_by_year.csv")
save_tbl(data.frame(pair = "Econ. Disadv. + Simpson Index", mean_abs_shap = shap_results$main_pair_imp), "importance_pair.csv")

# STABILITY OF CORE PREDICTORS
core_labels <- var_labels[core_vars]

# Share of importance (mean, sd) & rank-1 frequency; seeds vs. bootstrap
stability_tbl <- data.frame(
  variable = core_labels,
  seed_share_mean = stability$seed$share["mean", core_vars],
  seed_rank1 = as.numeric(stability$seed$rank1[core_vars]),
  boot_share_mean = stability$boot$share["mean", core_vars],
  boot_rank1 = as.numeric(stability$boot$rank1[core_vars]),
  row.names = NULL)
save_tbl(stability_tbl, "stability_share_rank1.csv")

# Share of runs where each pair's order differs from main model
flips_tbl <- data.frame(pair = names(stability$seed$flips), seed = stability$seed$flips, boot = stability$boot$flips,
                        row.names = NULL)
save_tbl(flips_tbl, "stability_flips.csv")

# PREDICTOR CORRELATIONS (training rows)
corrs <- cor(train_final[, c("on_track_rate", "total_enrollment", core_vars)])
save_tbl(cbind(variable = rownames(corrs), as.data.frame(corrs)), "correlations.csv")
