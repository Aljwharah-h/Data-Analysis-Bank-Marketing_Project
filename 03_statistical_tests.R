# =====================================================
# 03_statistical_tests.R
# Chi-square tests of independence: categorical variables vs y
# =====================================================

library(tidyverse)

# ---- 1. Load the cleaned data ----
df_clean <- readRDS("data/df_clean.rds")

# ---- 2. A function that runs the test for one variable ----
# It builds the contingency table (variable x y), runs chisq.test(),
# and computes Cramer's V = sqrt( chi2 / (n * (min(rows, cols) - 1)) )
chi_test <- function(var) {
  tab  <- table(df_clean[[var]], df_clean$y)   # contingency table
  test <- chisq.test(tab)                      # chi-square test
  n    <- sum(tab)                             # total number of customers
  v    <- sqrt(as.numeric(test$statistic) / (n * (min(dim(tab)) - 1)))
  
  tibble(
    variable   = var,
    chi_square = round(as.numeric(test$statistic), 1),
    df         = as.numeric(test$parameter),
    p_value    = test$p.value,
    cramers_v  = round(v, 3)
  )
}

# ---- 3. Apply it to all categorical predictors ----
cat_vars <- c("poutcome", "month", "contact", "job", "housing",
              "education", "loan", "marital", "default", "age_group")

chi_results <- map_dfr(cat_vars, chi_test) %>%
  arrange(desc(cramers_v))        # strongest association first

print(chi_results, width = Inf)   # show all columns

# ---- 4. Save the table for the report ----
dir.create("results", showWarnings = FALSE)
write.csv(chi_results, "results/chi_square_results.csv", row.names = FALSE)

# =====================================================
# 5.2 Numeric variables vs y: Welch t-test and Wilcoxon test
# =====================================================

# ---- 5. Function that runs both tests for one numeric variable ----
num_test <- function(var) {
  x_yes <- df_clean[[var]][df_clean$y == "yes"]   # values for subscribers
  x_no  <- df_clean[[var]][df_clean$y == "no"]    # values for non-subscribers
  
  t_res <- t.test(x_yes, x_no)                    # Welch t-test (compares means)
  w_res <- wilcox.test(x_yes, x_no, exact = FALSE) # Wilcoxon rank-sum (compares ranks)
  
  tibble(
    variable    = var,
    mean_yes    = round(mean(x_yes), 1),
    mean_no     = round(mean(x_no), 1),
    median_yes  = median(x_yes),
    median_no   = median(x_no),
    t_p_value   = t_res$p.value,
    wilcox_p    = w_res$p.value
  )
}

# ---- 6. Apply it to the numeric variables ----
num_vars <- c("age", "balance", "campaign", "previous", "duration")

num_results <- map_dfr(num_vars, num_test)
print(num_results, width = Inf)

# ---- 7. Save the table for the report ----
write.csv(num_results, "results/numeric_tests_results.csv", row.names = FALSE)