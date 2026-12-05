raw <- read_csv("data/household_electricity_consumption.csv", show_col_types = FALSE)

cat("\nRaw data dimensions:", dim(raw), "\n")
glimpse(raw)

numeric_cols <- c("Global_active_power", "Global_reactive_power", "Voltage",
                  "Global_intensity", "Sub_metering_1", "Sub_metering_2", "Sub_metering_3")
continuous_cols <- c("Global_active_power", "Global_reactive_power", "Voltage", "Global_intensity")

clean <- raw %>%
  mutate(Timestamp = dmy_hm(Timestamp)) %>%
  filter(!is.na(Timestamp)) %>%
  mutate(across(all_of(numeric_cols), ~ suppressWarnings(as.numeric(.x)))) %>%
  mutate(across(all_of(numeric_cols), ~ if_else(.x < 0, NA_real_, .x))) %>%
  arrange(Timestamp) %>%
  distinct(Timestamp, .keep_all = TRUE)

hourly_grid <- tibble(Timestamp = seq(min(clean$Timestamp), max(clean$Timestamp), by = "hour"))
clean <- hourly_grid %>% left_join(clean, by = "Timestamp")

missing_summary <- clean %>%
  summarise(across(all_of(numeric_cols), ~ sum(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Missing")
print(missing_summary)
save_table(missing_summary, "01_missing_values.csv")

clean <- clean %>%
  mutate(across(all_of(numeric_cols), ~ na_interpolation(.x, option = "linear")))

iqr_bounds <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  c(q[1] - 1.5 * IQR(x, na.rm = TRUE), q[2] + 1.5 * IQR(x, na.rm = TRUE))
}

outlier_summary <- clean %>%
  summarise(across(all_of(continuous_cols), ~ {
    b <- iqr_bounds(.x)
    sum(.x < b[1] | .x > b[2])
  })) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Outliers")
print(outlier_summary)
save_table(outlier_summary, "01_outliers_iqr.csv")

outlier_box <- clean %>%
  pivot_longer(all_of(continuous_cols), names_to = "Variable", values_to = "Value") %>%
  ggplot(aes(x = Variable, y = Value, fill = Variable)) +
  geom_boxplot(show.legend = FALSE, outlier.colour = pal[["red"]]) +
  facet_wrap(~ Variable, scales = "free") +
  labs(title = "Outlier check before capping", x = NULL, y = NULL)
save_plot(outlier_box, "01_outliers_before_capping.png")

cap_outliers <- function(x) {
  b <- iqr_bounds(x)
  pmin(pmax(x, b[1]), b[2])
}

get_season <- function(month) {
  factor(case_when(
    month %in% c(12, 1, 2) ~ "Winter",
    month %in% 3:5 ~ "Spring",
    month %in% 6:8 ~ "Summer",
    TRUE ~ "Autumn"
  ), levels = c("Winter", "Spring", "Summer", "Autumn"))
}

hourly <- clean %>%
  mutate(across(all_of(continuous_cols), cap_outliers)) %>%
  mutate(
    Date = as_date(Timestamp),
    Hour = hour(Timestamp),
    Weekday = wday(Timestamp, label = TRUE, week_start = 1),
    DayType = factor(if_else(wday(Timestamp, week_start = 1) >= 6, "Weekend", "Weekday"),
                     levels = c("Weekday", "Weekend")),
    Month = month(Timestamp, label = TRUE),
    Season = droplevels(get_season(month(Timestamp))),
    TimeOfDay = factor(case_when(
      Hour < 6 ~ "Night",
      Hour < 12 ~ "Morning",
      Hour < 18 ~ "Afternoon",
      TRUE ~ "Evening"
    ), levels = c("Night", "Morning", "Afternoon", "Evening"))
  )

daily <- hourly %>%
  group_by(Date) %>%
  summarise(
    Hours = n(),
    across(all_of(continuous_cols), mean),
    across(starts_with("Sub_metering"), sum),
    .groups = "drop"
  ) %>%
  filter(Hours == 24) %>%
  select(-Hours) %>%
  mutate(
    Weekday = wday(Date, label = TRUE, week_start = 1),
    DayType = factor(if_else(wday(Date, week_start = 1) >= 6, "Weekend", "Weekday"),
                     levels = c("Weekday", "Weekend")),
    Month = month(Date, label = TRUE),
    Season = droplevels(get_season(month(Date)))
  )

hourly_ts <- ts(hourly$Global_active_power, frequency = 24)
daily_ts <- ts(daily$Global_active_power, frequency = 7)

cat("\nHourly records:", nrow(hourly), " Daily records:", nrow(daily), "\n")
cat("Period:", format(min(hourly$Timestamp)), "to", format(max(hourly$Timestamp)), "\n")

save_table(hourly, "01_clean_hourly.csv")
save_table(daily, "01_clean_daily.csv")
