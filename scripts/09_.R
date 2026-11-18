# EDA: generate correlation matrix (info for design of SHAP stability analysis)
merged_targPred |>
  select(on_track_rate, total_enrollment, pct_eng_learn, pct_spec_ed, pct_econ_disadv, simpson_index) |>
  cor(use = "complete.obs") |>
  round(3)