# Predicting Term Deposit Subscription in Bank Telemarketing Campaigns

**IS 6114 Data Analytics · Course Project · Academic Year 2026/2027, First Semester**
Imam Mohammad Ibn Saud Islamic University · College of Computer and Information Sciences

**Team:** Wijdan Saleh Alhwuaymil · Aljwharah Hamad Alkharji · Abeer Mohammed AlModbel

## Project overview

Telephone marketing campaigns are costly, and most customers who are called do not subscribe. Using data from the direct marketing campaigns of a Portuguese bank, this project:

1. Identifies the customer and campaign characteristics associated with subscribing to a term deposit.
2. Builds a model that predicts the probability of subscription before a customer is called.

The analysis covers data wrangling, exploratory data analysis, statistical testing (chi-square, Welch t-test, Wilcoxon, logistic regression), and machine learning (Random Forest compared with logistic regression). All work is done in R.

## Dataset

- **Source:** Bank Marketing dataset, UCI Machine Learning Repository (Moro, Rita, & Cortez, 2014). https://doi.org/10.24432/C5K306
- **License:** CC BY 4.0
- **File used:** `bank-full.csv` (semicolon-separated)
- **Size:** 45,211 rows × 17 columns (16 inputs and the target `y`)
- **Target:** `y` = has the customer subscribed to a term deposit? (yes 11.7%, no 88.3%)

## Repository structure

| File or folder | Purpose |
|:---|:---|
| `data/raw/bank-full.csv` | Original dataset from the UCI repository |
| `Bank_Marketing_Analysis_Project.R` | Data inspection, cleaning, type conversion, feature engineering, merging, reshaping, outliers and standardization; saves `data/df_clean.rds` |
| `02_eda.R` | Summary statistics and exploratory figures (Figures 1 to 13) |
| `03_statistical_tests.R` | Chi-square tests with Cramér's V, Welch t-test and Wilcoxon rank-sum test |
| `04_logistic_regression.R` | Logistic regression models with and without call duration (odds ratios, AIC) |
| `05_machine_learning.R` | Stratified train/test split, 5-fold cross-validation, Random Forest tuning, threshold selection and test-set evaluation |
| `results/` | Saved result tables (CSV) |
| `figures/` | Saved figures (PNG) |

## How to run

1. Install R (version 4.6 or later) and RStudio.
2. Install the required packages once:

   ```r
   install.packages(c("tidyverse", "ranger"))
   ```

3. Download or clone this repository and open it in RStudio.
4. Set the working directory to the repository folder: **Session → Set Working Directory → To Source File Location**.
5. Run the scripts in this order:

   | Order | Script | Note |
   |:---:|:---|:---|
   | 1 | `Bank_Marketing_Analysis_Project.R` | Run first: creates `data/df_clean.rds` |
   | 2 | `02_eda.R` | |
   | 3 | `03_statistical_tests.R` | |
   | 4 | `04_logistic_regression.R` | |
   | 5 | `05_machine_learning.R` | Takes about 5 minutes |

Scripts 02 to 05 each read `data/df_clean.rds` and do not depend on each other. A fixed seed (`set.seed(2026)`) makes the machine learning results reproducible.

## Key results

- **Cleaned data:** 44,922 customers × 26 columns; the subscription rate stays at 11.7%.
- **Strongest factors:** a successful previous campaign (64.6% subscribed; odds ratio 9.39), month of contact, age group (U-shaped), housing and personal loans, and the number of contacts (each extra contact lowers the odds by about 8%).
- **Data leakage:** call duration is strongly linked to subscription but is only known after the call, so every model was built with and without it.
- **Best model:** Random Forest without duration, ROC-AUC 0.797 and F1-score 0.483 on the test set, ahead of logistic regression (0.770 and 0.448).
- **Business value:** calling only the top 20% of customers ranked by the model would reach 61.8% of all subscribers, with a success rate about three times the overall rate.

## References

- Moro, S., Rita, P., & Cortez, P. (2014). *Bank Marketing* [Dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C5K306
- Moro, S., Cortez, P., & Rita, P. (2014). A data-driven approach to predict the success of bank telemarketing. *Decision Support Systems, 62*, 22–31.
- Wright, M. N., & Ziegler, A. (2017). ranger: A fast implementation of random forests for high dimensional data in C++ and R. *Journal of Statistical Software, 77*(1), 1–17.

The full analysis is described in the project report.
