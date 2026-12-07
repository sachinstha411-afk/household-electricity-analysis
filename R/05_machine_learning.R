predictors <- c("Global_reactive_power", "Voltage", "Global_intensity",
                "Sub_metering_1", "Sub_metering_2", "Sub_metering_3",
                "Hour", "Weekday_num", "Weekend", "Month_num")

ml_data <- hourly %>%
  transmute(
    Timestamp,
    Global_active_power,
    Global_reactive_power, Voltage, Global_intensity,
    Sub_metering_1, Sub_metering_2, Sub_metering_3,
    Hour,
    Weekday_num = as.numeric(Weekday),
    Weekend = as.numeric(DayType == "Weekend"),
    Month_num = month(Timestamp)
  )

split_index <- floor(0.8 * nrow(ml_data))
train_data <- ml_data[1:split_index, ]
test_data <- ml_data[(split_index + 1):nrow(ml_data), ]
cat("\nTraining period:", format(min(train_data$Timestamp)), "to", format(max(train_data$Timestamp)), "\n")
cat("Testing period:", format(min(test_data$Timestamp)), "to", format(max(test_data$Timestamp)), "\n")

x_train <- train_data %>% select(all_of(predictors)) %>% as.data.frame()
y_train <- train_data$Global_active_power
x_test <- test_data %>% select(all_of(predictors)) %>% as.data.frame()
y_test <- test_data$Global_active_power

time_cv <- trainControl(
  method = "timeslice",
  initialWindow = floor(nrow(train_data) * 0.6),
  horizon = 24 * 14,
  fixedWindow = FALSE,
  skip = 24 * 14,
  savePredictions = "final"
)

lr_model <- train(
  x = x_train, y = y_train,
  method = "lm",
  preProcess = c("center", "scale"),
  trControl = time_cv,
  metric = "RMSE"
)

rf_model <- train(
  x = x_train, y = y_train,
  method = "rf",
  trControl = time_cv,
  tuneGrid = expand.grid(mtry = c(2, 4, 6, 8)),
  ntree = 300,
  importance = TRUE,
  metric = "RMSE"
)

xgb_grid <- expand.grid(
  nrounds = c(150, 300),
  max_depth = c(3, 5),
  eta = c(0.05, 0.1),
  gamma = 0,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  subsample = 0.8
)

xgb_model <- train(
  x = x_train, y = y_train,
  method = "xgbTree",
  trControl = time_cv,
  tuneGrid = xgb_grid,
  metric = "RMSE",
  verbosity = 0
)

models <- list(
  "Linear Regression" = lr_model,
  "Random Forest" = rf_model,
  "Gradient Boosting" = xgb_model
)

print(rf_model$bestTune)
print(xgb_model$bestTune)

cv_results <- resamples(models)
print(summary(cv_results))
png("outputs/figures/05_cv_rmse_comparison.png", width = 2400, height = 1500, res = 300)
print(bwplot(cv_results, metric = "RMSE", main = "Time-slice cross-validation RMSE"))
dev.off()

predictions <- imap_dfr(models, ~ tibble(
  Model = .y,
  Timestamp = test_data$Timestamp,
  Actual = y_test,
  Predicted = predict(.x, newdata = x_test)
))

high_threshold <- median(y_train)
cat("\nHigh-consumption threshold (training median):", round(high_threshold, 3), "kW\n")

predictions <- predictions %>%
  mutate(
    Actual_class = factor(if_else(Actual > high_threshold, "High", "Low"), levels = c("High", "Low")),
    Predicted_class = factor(if_else(Predicted > high_threshold, "High", "Low"), levels = c("High", "Low"))
  )

roc_curve <- function(score, actual_positive) {
  ordered <- actual_positive[order(score, decreasing = TRUE)]
  tibble(
    FPR = c(0, cumsum(!ordered) / sum(!ordered)),
    TPR = c(0, cumsum(ordered) / sum(ordered))
  )
}

auc_value <- function(roc) {
  sum(diff(roc$FPR) * (head(roc$TPR, -1) + tail(roc$TPR, -1)) / 2)
}

roc_data <- predictions %>%
  group_by(Model) %>%
  group_modify(~ roc_curve(.x$Predicted, .x$Actual_class == "High")) %>%
  ungroup()

auc_table <- roc_data %>%
  group_by(Model) %>%
  summarise(AUC = auc_value(pick(FPR, TPR)), .groups = "drop")

confusion_matrices <- predictions %>%
  group_split(Model) %>%
  set_names(map_chr(., ~ unique(.x$Model))) %>%
  map(~ confusionMatrix(.x$Predicted_class, .x$Actual_class, positive = "High"))
iwalk(confusion_matrices, function(cm, name) {
  cat("\n=====", name, "=====\n")
  print(cm)
})

classification_metrics <- imap_dfr(confusion_matrices, ~ tibble(
  Model = .y,
  Accuracy = unname(.x$overall["Accuracy"]),
  Precision = unname(.x$byClass["Precision"]),
  Recall = unname(.x$byClass["Recall"]),
  F1 = unname(.x$byClass["F1"]),
  Specificity = unname(.x$byClass["Specificity"])
))

regression_performance <- predictions %>%
  group_by(Model) %>%
  group_modify(~ regression_metrics(.x$Actual, .x$Predicted)) %>%
  ungroup()

ml_performance <- regression_performance %>%
  left_join(classification_metrics, by = "Model") %>%
  left_join(auc_table, by = "Model") %>%
  mutate(
    Rank_RMSE = rank(RMSE),
    Rank_AUC = rank(-AUC),
    Rank_Accuracy = rank(-Accuracy),
    Overall_Rank = (Rank_RMSE + Rank_AUC + Rank_Accuracy) / 3
  ) %>%
  arrange(Overall_Rank) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))
print(ml_performance, width = Inf)
save_table(ml_performance, "05_ml_model_performance.csv")

best_model_name <- ml_performance$Model[1]
best_model <- models[[best_model_name]]
cat("\nBest-performing model:", best_model_name, "\n")

roc_plot <- ggplot(roc_data, aes(x = FPR, y = TPR, colour = Model)) +
  geom_line(linewidth = 1) +
  geom_abline(linetype = "dashed", colour = pal[["black"]]) +
  coord_equal() +
  labs(
    title = "ROC curves: high vs low consumption",
    subtitle = paste(auc_table$Model, "AUC =", round(auc_table$AUC, 3), collapse = " | "),
    x = "False positive rate (1 - specificity)", y = "True positive rate (recall)", colour = NULL
  ) +
  theme(legend.position = "bottom", plot.subtitle = element_text(size = 9))
save_plot(roc_plot, "05_roc_curves.png", width = 7, height = 7)

metrics_plot <- ml_performance %>%
  select(Model, RMSE, MAE, R2, Accuracy, Precision, Recall, AUC) %>%
  pivot_longer(-Model, names_to = "Metric", values_to = "Value") %>%
  ggplot(aes(x = Model, y = Value, fill = Model)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(Value, 3)), vjust = -0.3, size = 3) +
  facet_wrap(~ Metric, scales = "free_y", nrow = 2) +
  labs(title = "Model performance on the test set", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
save_plot(metrics_plot, "05_model_metrics_comparison.png", width = 11, height = 6)

actual_vs_predicted <- ggplot(predictions, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.3, colour = pal[["cyan"]]) +
  geom_abline(colour = pal[["red"]], linetype = "dashed") +
  facet_wrap(~ Model) +
  labs(title = "Actual vs predicted Global Active Power (test set)", x = "Actual (kW)", y = "Predicted (kW)")
save_plot(actual_vs_predicted, "05_actual_vs_predicted.png", width = 11, height = 4.5)

test_timeline <- predictions %>%
  filter(Timestamp >= max(Timestamp) - days(7)) %>%
  ggplot(aes(x = Timestamp)) +
  geom_line(aes(y = Actual), colour = pal[["black"]]) +
  geom_line(aes(y = Predicted), colour = pal[["red"]], alpha = 0.8) +
  facet_wrap(~ Model, ncol = 1) +
  labs(title = "Last 7 days of the test set: actual (black) vs predicted (red)",
       x = NULL, y = "Global Active Power (kW)")
save_plot(test_timeline, "05_test_timeline.png", width = 10, height = 8)

scale_importance <- function(x) 100 * (x - min(x)) / (max(x) - min(x))

ml_importance <- bind_rows(
  varImp(lr_model, scale = FALSE)$importance %>%
    as_tibble(rownames = "Variable") %>%
    transmute(Variable, Importance = Overall, Model = "Linear Regression"),
  importance(rf_model$finalModel) %>%
    as_tibble(rownames = "Variable") %>%
    transmute(Variable, Importance = `%IncMSE`, Model = "Random Forest"),
  varImp(xgb_model, scale = FALSE)$importance %>%
    as_tibble(rownames = "Variable") %>%
    transmute(Variable, Importance = Overall, Model = "Gradient Boosting")
) %>%
  complete(Variable = predictors, Model, fill = list(Importance = 0)) %>%
  group_by(Model) %>%
  mutate(Scaled_Importance = scale_importance(Importance)) %>%
  ungroup()
save_table(ml_importance, "05_ml_feature_importance.csv")

importance_plot <- ggplot(ml_importance,
                          aes(x = reorder(Variable, Scaled_Importance), y = Scaled_Importance, fill = Model)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  facet_wrap(~ Model) +
  labs(title = "Feature importance by model (scaled 0-100)", x = NULL, y = "Scaled importance")
save_plot(importance_plot, "05_feature_importance.png", width = 11, height = 5)

saveRDS(best_model, "outputs/best_model.rds")
