decomposition <- stl(daily_ts, s.window = "periodic")
save_plot(autoplot(decomposition) + labs(title = "STL decomposition of daily Global Active Power"),
          "04_daily_decomposition.png", width = 9, height = 7)

png("outputs/figures/04_acf_pacf.png", width = 3000, height = 1500, res = 300)
par(mfrow = c(1, 2))
Acf(daily_ts, main = "ACF - daily GAP")
Pacf(daily_ts, main = "PACF - daily GAP")
par(mfrow = c(1, 1))
dev.off()

daily_test_size <- 28
daily_train <- head(daily_ts, length(daily_ts) - daily_test_size)
daily_test <- tail(daily_ts, daily_test_size)

daily_arima <- auto.arima(daily_train, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)
print(summary(daily_arima))

png("outputs/figures/04_daily_arima_residuals.png", width = 3000, height = 2000, res = 300)
daily_residual_test <- checkresiduals(daily_arima)
dev.off()

daily_forecast <- forecast(daily_arima, h = daily_test_size)
daily_benchmarks <- list(
  "ARIMA (daily)" = daily_forecast,
  "Mean benchmark (daily)" = meanf(daily_train, h = daily_test_size),
  "Naive benchmark (daily)" = naive(daily_train, h = daily_test_size),
  "Seasonal naive benchmark (daily)" = snaive(daily_train, h = daily_test_size)
)

daily_metrics <- imap_dfr(daily_benchmarks, function(fc, name) {
  regression_metrics(as.numeric(daily_test), as.numeric(fc$mean)) %>%
    mutate(Model = name, .before = 1)
})

daily_forecast_plot <- autoplot(daily_forecast) +
  autolayer(daily_test, series = "Actual") +
  labs(title = paste("Daily forecast:", daily_forecast$method),
       x = "Week", y = "Global Active Power (kW)", colour = NULL)
save_plot(daily_forecast_plot, "04_daily_arima_forecast.png", width = 10)

hourly_test_size <- 7 * 24
hourly_window <- tail(hourly_ts, 8 * 7 * 24)
hourly_train <- head(hourly_window, length(hourly_window) - hourly_test_size)
hourly_test <- tail(hourly_window, hourly_test_size)

hourly_arima <- auto.arima(hourly_train, seasonal = TRUE)
print(summary(hourly_arima))
hourly_forecast <- forecast(hourly_arima, h = hourly_test_size)

hourly_metrics <- bind_rows(
  regression_metrics(as.numeric(hourly_test), as.numeric(hourly_forecast$mean)) %>%
    mutate(Model = "ARIMA (hourly)", .before = 1),
  regression_metrics(as.numeric(hourly_test), as.numeric(snaive(hourly_train, h = hourly_test_size)$mean)) %>%
    mutate(Model = "Seasonal naive benchmark (hourly)", .before = 1)
)

hourly_forecast_plot <- autoplot(hourly_forecast, include = 7 * 24) +
  autolayer(hourly_test, series = "Actual") +
  labs(title = paste("Hourly forecast (7 days):", hourly_forecast$method),
       x = "Day", y = "Global Active Power (kW)", colour = NULL)
save_plot(hourly_forecast_plot, "04_hourly_arima_forecast.png", width = 10)

arima_metrics <- bind_rows(daily_metrics, hourly_metrics) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))
print(arima_metrics)
save_table(arima_metrics, "04_arima_performance.csv")

save_table(tibble(
  Series = c("Daily", "Hourly"),
  Model = c(daily_forecast$method, hourly_forecast$method),
  AIC = c(daily_arima$aic, hourly_arima$aic),
  Ljung_Box_p = c(daily_residual_test$p.value, Box.test(residuals(hourly_arima), lag = 48, type = "Ljung-Box")$p.value)
), "04_arima_models.csv")

future_forecast <- forecast(auto.arima(daily_ts, seasonal = TRUE), h = 30)
future_plot <- autoplot(future_forecast) +
  labs(title = "30-day ahead forecast of daily Global Active Power", x = "Week", y = "Global Active Power (kW)")
save_plot(future_plot, "04_future_30_day_forecast.png", width = 10)
save_table(as_tibble(future_forecast) %>%
             mutate(Date = max(daily$Date) + 1:30, .before = 1), "04_future_30_day_forecast.csv")
