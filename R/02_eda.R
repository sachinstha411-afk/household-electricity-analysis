skewness <- function(x) mean((x - mean(x))^3) / sd(x)^3
kurtosis <- function(x) mean((x - mean(x))^4) / sd(x)^4 - 3

descriptive_stats <- hourly %>%
  select(all_of(numeric_cols)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = n(),
    Mean = mean(Value),
    SD = sd(Value),
    Min = min(Value),
    Q1 = quantile(Value, 0.25),
    Median = median(Value),
    Q3 = quantile(Value, 0.75),
    Max = max(Value),
    Skewness = skewness(Value),
    Kurtosis = kurtosis(Value),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(descriptive_stats, width = Inf)
save_table(descriptive_stats, "02_descriptive_statistics.csv")

period_stats <- hourly %>%
  group_by(Month, DayType) %>%
  summarise(Mean_GAP = mean(Global_active_power), SD_GAP = sd(Global_active_power), .groups = "drop")
print(period_stats)
save_table(period_stats, "02_gap_by_month_daytype.csv")

png("outputs/figures/02_pairwise_scatter.png", width = 3000, height = 3000, res = 300)
scatterplotMatrix(
  ~ Global_active_power + Global_reactive_power + Voltage + Global_intensity +
    Sub_metering_1 + Sub_metering_2 + Sub_metering_3,
  data = daily,
  smooth = FALSE,
  regLine = list(col = pal[["red"]]),
  col = pal[["navy"]],
  diagonal = list(method = "histogram"),
  main = "Pairwise scatter plots (daily aggregated data)"
)
dev.off()

hist_gap <- ggplot(hourly, aes(x = Global_active_power)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40, fill = pal[["cyan"]], colour = pal[["cream"]]) +
  geom_density(colour = pal[["maroon"]], linewidth = 1) +
  geom_vline(xintercept = mean(hourly$Global_active_power), linetype = "dashed") +
  labs(title = "Distribution of Global Active Power", x = "Global Active Power (kW)", y = "Density")
save_plot(hist_gap, "02_histogram_global_active_power.png")

scatter_voltage <- ggplot(hourly, aes(x = Voltage, y = Global_active_power)) +
  geom_point(alpha = 0.25, colour = pal[["navy"]]) +
  geom_smooth(method = "lm", formula = y ~ x, colour = pal[["red"]], se = TRUE) +
  labs(title = "Global Active Power vs Voltage",
       subtitle = paste("Pearson r =", round(cor(hourly$Voltage, hourly$Global_active_power), 3)),
       x = "Voltage (V)", y = "Global Active Power (kW)")
save_plot(scatter_voltage, "02_scatter_gap_vs_voltage.png")

scatter_intensity <- ggplot(hourly, aes(x = Global_intensity, y = Global_active_power)) +
  geom_point(alpha = 0.25, colour = pal[["olive"]]) +
  geom_smooth(method = "lm", formula = y ~ x, colour = pal[["red"]], se = TRUE) +
  labs(title = "Global Active Power vs Global Intensity",
       subtitle = paste("Pearson r =", round(cor(hourly$Global_intensity, hourly$Global_active_power), 3)),
       x = "Global Intensity (A)", y = "Global Active Power (kW)")
save_plot(scatter_intensity, "02_scatter_gap_vs_intensity.png")

box_daytype <- ggplot(hourly, aes(x = DayType, y = Global_active_power, fill = DayType)) +
  geom_boxplot(show.legend = FALSE, alpha = 0.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, show.legend = FALSE, colour = pal[["black"]]) +
  scale_fill_manual(values = c(Weekday = pal[["blue"]], Weekend = pal[["yellow"]])) +
  labs(title = "Global Active Power: Weekday vs Weekend", x = NULL, y = "Global Active Power (kW)")
save_plot(box_daytype, "02_boxplot_weekday_vs_weekend.png")

daily_trend <- ggplot(daily, aes(x = Date, y = Global_active_power)) +
  geom_line(colour = pal[["navy"]]) +
  geom_smooth(method = "loess", formula = y ~ x, colour = pal[["pink"]], linewidth = 1.2, se = FALSE) +
  labs(title = "Daily mean Global Active Power", x = NULL, y = "Global Active Power (kW)")
save_plot(daily_trend, "02_daily_trend.png", width = 10)

hourly_profile <- hourly %>%
  group_by(Hour, DayType) %>%
  summarise(Mean_GAP = mean(Global_active_power), .groups = "drop") %>%
  ggplot(aes(x = Hour, y = Mean_GAP, colour = DayType)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(title = "Average daily load profile", x = "Hour of day", y = "Mean Global Active Power (kW)", colour = NULL)
save_plot(hourly_profile, "02_hourly_profile.png")

monthly_box <- ggplot(hourly, aes(x = Month, y = Global_active_power, fill = Season)) +
  geom_boxplot(alpha = 0.8) +
  labs(title = "Global Active Power by month", x = NULL, y = "Global Active Power (kW)")
save_plot(monthly_box, "02_boxplot_by_month.png")

correlation_matrix <- cor(hourly %>% select(all_of(numeric_cols)))
print(round(correlation_matrix, 3))
save_table(as_tibble(round(correlation_matrix, 3), rownames = "Variable"), "02_correlation_matrix.csv")

correlation_heatmap <- as_tibble(correlation_matrix, rownames = "Var1") %>%
  pivot_longer(-Var1, names_to = "Var2", values_to = "r") %>%
  ggplot(aes(x = Var1, y = Var2, fill = r)) +
  geom_tile(colour = pal[["cream"]]) +
  geom_text(aes(label = round(r, 2)), size = 3) +
  scale_fill_gradient2(low = pal[["navy"]], mid = pal[["cream"]], high = pal[["maroon"]], limits = c(-1, 1)) +
  labs(title = "Correlation matrix", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(correlation_heatmap, "02_correlation_heatmap.png", width = 8, height = 7)
