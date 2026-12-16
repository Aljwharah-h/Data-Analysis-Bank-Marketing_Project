library(tidyverse)
library(ranger)   # fast Random Forest

# Install once if needed: install.packages(c("tidyverse", "ranger"))

df_clean <- readRDS("data/df_clean.rds")

set.seed(2026)   # makes the split, folds and forests reproducible


# ---- 1. Prepare the modeling data ----

# Same original predictors for every model (no _z columns, no derived duplicates).
# month is made unordered so logistic regression treats it as normal categories.
predictors <- c("age", "job", "marital", "education", "default", "balance",
                "housing", "loan", "contact", "day", "month", "campaign",
                "pdays", "previous", "poutcome")

df_ml <- df_clean %>%
  mutate(month = factor(month, ordered = FALSE)) %>%
  select(all_of(predictors), duration, y)

# Two feature sets:
# A = realistic model, without duration (duration is only known after the call)
# B = same + duration (to show the effect of data leakage)
features_A <- predictors
features_B <- c(predictors, "duration")


# ---- 2. Train/test split (80/20, stratified by y) ----

df_ml <- df_ml %>% mutate(row_id = row_number())

train <- df_ml %>%
  group_by(y) %>%
  slice_sample(prop = 0.8) %>%   # 80% of "yes" and 80% of "no"
  ungroup()

test <- df_ml %>% filter(!row_id %in% train$row_id)

nrow(train); nrow(test)
round(prop.table(table(train$y)) * 100, 1)   # same imbalance as the full data
round(prop.table(table(test$y)) * 100, 1)


# ---- 3. Helper functions for the metrics ----

# AUC = probability that a random subscriber gets a higher score than a random non-subscriber
auc_score <- function(prob, actual) {
  pos <- prob[actual == "yes"]
  neg <- prob[actual == "no"]
  r <- rank(c(pos, neg))
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) /
    (length(pos) * length(neg))
}

# Precision, recall and F1 for a given probability threshold
class_metrics <- function(prob, actual, threshold) {
  pred <- if_else(prob >= threshold, "yes", "no")
  tp <- sum(pred == "yes" & actual == "yes")
  fp <- sum(pred == "yes" & actual == "no")
  fn <- sum(pred == "no"  & actual == "yes")
  tn <- sum(pred == "no"  & actual == "no")
  precision <- tp / (tp + fp)
  recall    <- tp / (tp + fn)
  tibble(threshold = threshold,
         accuracy  = (tp + tn) / length(actual),
         precision = precision,
         recall    = recall,
         f1        = 2 * precision * recall / (precision + recall),
         auc       = auc_score(prob, actual),
         TP = tp, FP = fp, FN = fn, TN = tn)
}

# Threshold that gives the best F1 (searched on training data only)
best_threshold <- function(prob, actual) {
  grid <- seq(0.05, 0.80, by = 0.01)
  f1s <- map_dbl(grid, ~ class_metrics(prob, actual, .x)$f1)
  grid[which.max(f1s)]
}


# ---- 4. 5-fold cross-validation folds (stratified) ----

k <- 5
train <- train %>%
  group_by(y) %>%
  mutate(fold = sample(rep(1:k, length.out = n()))) %>%   # each class spread evenly over folds
  ungroup()


# ---- 5. Hyperparameter tuning for Random Forest (with cross-validation) ----

# mtry = number of variables tried at each split; min.node.size = smallest leaf size
rf_grid <- expand_grid(mtry = c(2, 4, 6), min.node.size = c(5, 20))

cv_random_forest <- function(features, mtry, min_node) {
  oof <- numeric(nrow(train))                     # out-of-fold predictions
  for (f in 1:k) {
    fit <- ranger(y ~ ., data = train[train$fold != f, c(features, "y")],
                  num.trees = 300, mtry = mtry, min.node.size = min_node,
                  probability = TRUE, seed = 2026)
    oof[train$fold == f] <- predict(fit, train[train$fold == f, ])$predictions[, "yes"]
  }
  oof
}

tune_rf <- function(features) {
  rf_grid %>%
    mutate(cv_auc = map2_dbl(mtry, min.node.size,
                             ~ auc_score(cv_random_forest(features, .x, .y), train$y)))
}

tuning_A <- tune_rf(features_A)
tuning_B <- tune_rf(features_B)
tuning_A %>% arrange(desc(cv_auc))
tuning_B %>% arrange(desc(cv_auc))

best_A <- tuning_A %>% slice_max(cv_auc, n = 1, with_ties = FALSE)
best_B <- tuning_B %>% slice_max(cv_auc, n = 1, with_ties = FALSE)


# ---- 6. Logistic regression baseline (same folds) ----

cv_logistic <- function(features) {
  oof <- numeric(nrow(train))
  for (f in 1:k) {
    fit <- glm(y ~ ., data = train[train$fold != f, c(features, "y")], family = binomial)
    oof[train$fold == f] <- predict(fit, train[train$fold == f, ], type = "response")
  }
  oof
}


# ---- 7. Choose the decision threshold from cross-validation ----

# With only 11.7% "yes", the default 0.5 threshold misses most subscribers,
# so the threshold that maximizes F1 on the out-of-fold predictions is used.
oof_rf_A  <- cv_random_forest(features_A, best_A$mtry, best_A$min.node.size)
oof_rf_B  <- cv_random_forest(features_B, best_B$mtry, best_B$min.node.size)
oof_log_A <- cv_logistic(features_A)
oof_log_B <- cv_logistic(features_B)

thr <- c(rf_A  = best_threshold(oof_rf_A,  train$y),
         rf_B  = best_threshold(oof_rf_B,  train$y),
         log_A = best_threshold(oof_log_A, train$y),
         log_B = best_threshold(oof_log_B, train$y))
thr


# ---- 8. Train final models on the full training set ----

rf_A <- ranger(y ~ ., data = train[, c(features_A, "y")], num.trees = 300,
               mtry = best_A$mtry, min.node.size = best_A$min.node.size,
               probability = TRUE, importance = "impurity", seed = 2026)
rf_B <- ranger(y ~ ., data = train[, c(features_B, "y")], num.trees = 300,
               mtry = best_B$mtry, min.node.size = best_B$min.node.size,
               probability = TRUE, seed = 2026)
log_A <- glm(y ~ ., data = train[, c(features_A, "y")], family = binomial)
log_B <- glm(y ~ ., data = train[, c(features_B, "y")], family = binomial)


# ---- 9. Evaluate on the untouched test set ----

prob_test <- list(
  rf_A  = predict(rf_A, test)$predictions[, "yes"],
  rf_B  = predict(rf_B, test)$predictions[, "yes"],
  log_A = predict(log_A, test, type = "response"),
  log_B = predict(log_B, test, type = "response")
)

model_names <- c(rf_A  = "Random Forest (without duration)",
                 rf_B  = "Random Forest (with duration)",
                 log_A = "Logistic Regression (without duration)",
                 log_B = "Logistic Regression (with duration)")

results <- imap_dfr(prob_test, ~ class_metrics(.x, test$y, thr[.y]) %>%
                      mutate(model = model_names[.y], .before = 1)) %>%
  mutate(across(threshold:auc, ~ round(.x, 3)))

print(results, width = Inf)

# For reference: the "always no" model
round(mean(test$y == "no"), 3)   # its accuracy, with recall = 0


# ---- 10. Save results and figures for the report ----

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

write.csv(results, "results/ml_test_results.csv", row.names = FALSE)
write.csv(bind_rows(tuning_A %>% mutate(features = "without duration"),
                    tuning_B %>% mutate(features = "with duration")) %>%
            mutate(cv_auc = round(cv_auc, 4)),
          "results/ml_tuning_cv_auc.csv", row.names = FALSE)

# ROC curves on the test set
roc_points <- function(prob, actual) {
  thr_seq <- sort(unique(c(0, prob, 1)), decreasing = TRUE)
  tibble(fpr = map_dbl(thr_seq, ~ mean(prob[actual == "no"]  >= .x)),
         tpr = map_dbl(thr_seq, ~ mean(prob[actual == "yes"] >= .x)))
}
roc_df <- imap_dfr(prob_test, ~ roc_points(round(.x, 3), test$y) %>%
                     mutate(model = model_names[.y]))

p_roc <- ggplot(roc_df, aes(fpr, tpr, color = model)) +
  geom_line(linewidth = 0.8) +
  geom_abline(linetype = "dashed", color = "grey50") +
  labs(title = "ROC curves on the test set",
       x = "False positive rate", y = "True positive rate (recall)", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 2))
ggsave("figures/08_roc_curves.png", p_roc, width = 7, height = 5.5, dpi = 150)

# Variable importance for the realistic model (without duration)
importance_df <- tibble(variable = names(rf_A$variable.importance),
                        importance = rf_A$variable.importance) %>%
  arrange(desc(importance))
write.csv(importance_df, "results/ml_variable_importance.csv", row.names = FALSE)

p_imp <- ggplot(importance_df, aes(reorder(variable, importance), importance)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Random Forest variable importance (without duration)",
       x = NULL, y = "Importance (Gini impurity decrease)") +
  theme_minimal()
ggsave("figures/09_rf_variable_importance.png", p_imp, width = 7, height = 5, dpi = 150)
