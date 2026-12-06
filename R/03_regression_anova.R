simple_voltage <- lm(Global_active_power ~ Voltage, data = hourly)
simple_intensity <- lm(Global_active_power ~ Global_intensity, data = hourly)
print(summary(simple_voltage))
print(summary(simple_intensity))

regression_formula <- Global_active_power ~ Global_reactive_power + Voltage + Global_intensity +
  Sub_metering_1 + Sub_metering_2 + Sub_metering_3

multiple_model <- lm(regression_formula, data = hourly)
print(summary(multiple_model))

vif_values <- vif(multiple_model)
print(vif_values)
save_table(tibble(Variable = names(vif_values), VIF = round(vif_values, 3)), "03_vif.csv")

anova_type2 <- Anova(multiple_model, type = 2)
print(anova_type2)

coef_table <- summary(multiple_model)$coefficients %>%
  as_tibble(rownames = "Term") %>%
  rename(Std_Error = "Std. Error", t_value = "t value", p_value = "Pr(>|t|)")

scaled_hourly <- hourly %>%
  mutate(across(all_of(numeric_cols), ~ as.numeric(scale(.x))))
standardised_model <- lm(regression_formula, data = scaled_hourly)
standardised_coefs <- tibble(
  Term = names(coef(standardised_model))[-1],
  Std_Beta = coef(standardised_model)[-1]
)

regression_results <- coef_table %>%
  left_join(standardised_coefs, by = "Term") %>%
  mutate(Significant = p_value < 0.05) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 4)))
print(regression_results, width = Inf)
save_table(regression_results, "03_multiple_regression_coefficients.csv")

model_fit <- tibble(
  Model = c("GAP ~ Voltage", "GAP ~ Global_intensity", "GAP ~ All predictors"),
  R2 = c(summary(simple_voltage)$r.squared, summary(simple_intensity)$r.squared, summary(multiple_model)$r.squared),
  Adj_R2 = c(summary(simple_voltage)$adj.r.squared, summary(simple_intensity)$adj.r.squared,
             summary(multiple_model)$adj.r.squared),
  AIC = c(AIC(simple_voltage), AIC(simple_intensity), AIC(multiple_model))
) %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
print(model_fit)
save_table(model_fit, "03_regression_model_fit.csv")

png("outputs/figures/03_regression_diagnostics.png", width = 3000, height = 3000, res = 300)
par(mfrow = c(2, 2))
plot(multiple_model)
par(mfrow = c(1, 1))
dev.off()

run_anova <- function(formula, data, label) {
  model <- aov(formula, data = data)
  table <- summary(model)[[1]]
  levene <- leveneTest(formula, data = data)
  kruskal <- kruskal.test(formula, data = data)
  ss <- table[["Sum Sq"]]
  cat("\n=====", label, "=====\n")
  print(table)
  print(levene)
  print(kruskal)
  tibble(
    Test = label,
    F_value = table[["F value"]][1],
    p_value = table[["Pr(>F)"]][1],
    Eta_squared = ss[1] / sum(ss),
    Levene_p = levene[["Pr(>F)"]][1],
    Kruskal_p = kruskal$p.value
  )
}

anova_results <- bind_rows(
  run_anova(Global_active_power ~ DayType, daily, "Weekday vs Weekend (daily)"),
  run_anova(Global_active_power ~ Weekday, daily, "Day of week (daily)"),
  run_anova(Global_active_power ~ Season, daily, "Season (daily)"),
  run_anova(Global_active_power ~ Month, daily, "Month (daily)"),
  run_anova(Global_active_power ~ TimeOfDay, hourly, "Time of day (hourly)")
) %>% mutate(across(where(is.numeric), ~ signif(.x, 4)))
print(anova_results, width = Inf)
save_table(anova_results, "03_anova_time_periods.csv")

two_way_anova <- aov(Global_active_power ~ Season * DayType, data = daily)
print(Anova(two_way_anova, type = 2))
save_table(as_tibble(Anova(two_way_anova, type = 2), rownames = "Term"), "03_two_way_anova.csv")

tukey_season <- TukeyHSD(aov(Global_active_power ~ Season, data = daily))
tukey_time <- TukeyHSD(aov(Global_active_power ~ TimeOfDay, data = hourly))
print(tukey_season)
print(tukey_time)
save_table(as_tibble(tukey_season$Season, rownames = "Comparison"), "03_tukey_season.csv")
save_table(as_tibble(tukey_time$TimeOfDay, rownames = "Comparison"), "03_tukey_time_of_day.csv")

season_plot <- ggplot(daily, aes(x = Season, y = Global_active_power, fill = Season)) +
  geom_boxplot(show.legend = FALSE, alpha = 0.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, show.legend = FALSE) +
  labs(title = "Daily Global Active Power by season", x = NULL, y = "Global Active Power (kW)")
save_plot(season_plot, "03_boxplot_by_season.png")

time_of_day_plot <- ggplot(hourly, aes(x = TimeOfDay, y = Global_active_power, fill = TimeOfDay)) +
  geom_boxplot(show.legend = FALSE, alpha = 0.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, show.legend = FALSE) +
  labs(title = "Hourly Global Active Power by time of day", x = NULL, y = "Global Active Power (kW)")
save_plot(time_of_day_plot, "03_boxplot_by_time_of_day.png")
