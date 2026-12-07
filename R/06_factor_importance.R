electrical_vars <- c("Global_reactive_power", "Voltage", "Global_intensity",
                     "Sub_metering_1", "Sub_metering_2", "Sub_metering_3")

anova_importance <- as_tibble(anova_type2, rownames = "Variable") %>%
  filter(Variable != "Residuals") %>%
  mutate(Partial_Eta2 = `Sum Sq` / (`Sum Sq` + anova_type2["Residuals", "Sum Sq"])) %>%
  select(Variable, F_value = `F value`, ANOVA_p = `Pr(>F)`, Partial_Eta2)

regression_importance <- regression_results %>%
  filter(Term %in% electrical_vars) %>%
  transmute(Variable = Term, Std_Beta, Abs_Std_Beta = abs(Std_Beta), Regression_p = p_value)

ml_wide <- ml_importance %>%
  filter(Variable %in% electrical_vars) %>%
  select(Variable, Model, Scaled_Importance) %>%
  pivot_wider(names_from = Model, values_from = Scaled_Importance)

factor_comparison <- regression_importance %>%
  left_join(anova_importance, by = "Variable") %>%
  left_join(ml_wide, by = "Variable") %>%
  mutate(
    Rank_Regression = rank(-Abs_Std_Beta),
    Rank_ANOVA = rank(-Partial_Eta2),
    Rank_LR = rank(-`Linear Regression`),
    Rank_RF = rank(-`Random Forest`),
    Rank_XGB = rank(-`Gradient Boosting`),
    Mean_Rank = (Rank_Regression + Rank_ANOVA + Rank_LR + Rank_RF + Rank_XGB) / 5,
    Significant_in_Regression = Regression_p < 0.05,
    Consistently_Important = Significant_in_Regression & Mean_Rank <= 2.5
  ) %>%
  arrange(Mean_Rank) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 4)))
print(factor_comparison, width = Inf)
save_table(factor_comparison, "06_factor_importance_comparison.csv")

time_period_effects <- anova_results %>%
  transmute(Factor = Test, F_value, p_value, Eta_squared, Significant = p_value < 0.05)
print(time_period_effects)
save_table(time_period_effects, "06_time_period_effects.csv")

rank_plot <- factor_comparison %>%
  select(Variable, Rank_Regression, Rank_ANOVA, Rank_LR, Rank_RF, Rank_XGB) %>%
  pivot_longer(-Variable, names_to = "Method", values_to = "Rank") %>%
  mutate(Method = dplyr::recode(
    Method,
    Rank_Regression = "Regression |beta|",
    Rank_ANOVA = "ANOVA partial eta2",
    Rank_LR = "Linear Regression",
    Rank_RF = "Random Forest",
    Rank_XGB = "Gradient Boosting"
  )) %>%
  ggplot(aes(x = Method, y = reorder(Variable, -Rank), fill = Rank)) +
  geom_tile(colour = pal[["cream"]]) +
  geom_text(aes(label = Rank), size = 4) +
  scale_fill_gradient(low = pal[["olive"]], high = pal[["cream"]]) +
  labs(title = "Importance rank of each variable across methods (1 = most important)", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
save_plot(rank_plot, "06_factor_rank_comparison.png", width = 9, height = 5)

consistent_vars <- factor_comparison$Variable[factor_comparison$Consistently_Important]
cat("\nConsistently important drivers of Global Active Power:",
    if (length(consistent_vars) > 0) paste(consistent_vars, collapse = ", ") else "none", "\n")
cat("Significant time-period effects:",
    paste(time_period_effects$Factor[time_period_effects$Significant], collapse = ", "), "\n")
cat("Best ML model:", best_model_name, "\n")

writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
