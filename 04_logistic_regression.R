library(tidyverse)

df_clean <- readRDS("data/df_clean.rds")

# Model 1: without duration (month as an unordered factor)
model1 <- glm(y ~ age + balance + campaign + job + marital + education +
                housing + loan + contact + poutcome +
                factor(month, ordered = FALSE),
              data = df_clean, family = binomial)

summary(model1)

or_table1 <- exp(cbind(OR = coef(model1), confint(model1)))
round(or_table1, 2)

# Model 2: same model + duration (to show data leakage)
model2 <- glm(y ~ age + balance + campaign + I(duration / 60) + job + marital +
                education + housing + loan + contact + poutcome +
                factor(month, ordered = FALSE),
              data = df_clean, family = binomial)

or_table2 <- exp(cbind(OR = coef(model2), confint(model2)))
round(or_table2, 2)

# Compare model fit (lower AIC = better fit)
AIC(model1, model2)

# Save the odds ratio tables and AIC for the report
dir.create("results", showWarnings = FALSE)
write.csv(round(or_table1, 3), "results/logistic_or_model1.csv")
write.csv(round(or_table2, 3), "results/logistic_or_model2.csv")
write.csv(AIC(model1, model2), "results/logistic_aic.csv")