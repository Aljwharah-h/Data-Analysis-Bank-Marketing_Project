

library(tidyverse)

# ---- 1. Load data ----

list.files()
df_raw <- read.csv("data/raw/bank-full.csv", sep = ";")
df_clean <- df_raw


# ---- 2. Inspect data ----

dim(df_raw)           # Num of rows & cols
names(df_raw)         # Cols names 
str(df_raw)           # Data type of each column
head(df_raw)          # Display the first 6 rows
summary(df_raw)       # Summary statistics of each column
sum(duplicated(df_raw)) # Number of duplicated rows
table(df_raw$y)         # Count of each category in the target variable
round(prop.table(table(df_raw$y)) * 100, 1)    # Percentage of each target category


colSums(is.na(df_raw))      # Number of missing values in each column
colSums(df_raw == "unknown")  # Number of unknown values in each column
unknown_percentage <- round(
  colSums(df_raw == "unknown", na.rm = TRUE) / nrow(df_raw) * 100,2
) # Calculate the percentage of unknown values in each column

sort(unknown_percentage, decreasing = TRUE) # Sort unknown percentages in descending order





# ---- 3. Cleaning ----

df_clean <- df_raw

nrow(df_clean)                      # rows before (45211)

# Remove rows where job is "unknown" (0.64% of data)
df_clean <- df_clean %>%
  filter(job != "unknown")

nrow(df_clean)                      # rows after
nrow(df_raw) - nrow(df_clean)       # rows removed (about 288)

round(prop.table(table(df_clean$y)) * 100, 1)   # target distribution check


# Convert character columns to factors 
df_clean <- df_clean %>%
  mutate(across(where(is.character), as.factor))

str(df_clean)                 # 10 factor columns + 7 integer columns
levels(df_clean$y)            # "no" "yes"
levels(df_clean$education)    # includes "unknown"
levels(df_clean$contact)      # includes "unknown"
levels(df_clean$poutcome)     # includes "unknown"



#  Order month (jan to dec) 
df_clean <- df_clean %>%
  mutate(month = factor(month,
                        levels = c("jan", "feb", "mar", "apr", "may", "jun",
                                   "jul", "aug", "sep", "oct", "nov", "dec"),
                        ordered = TRUE))

levels(df_clean$month)   # should start with "jan" and end with "dec"

# ---- Merging: add the quarter of the year to each record ----

# Step 1: Build a small lookup table that maps each month to its quarter
month_lookup <- tibble(
  month = factor(c("jan", "feb", "mar", "apr", "may", "jun",
                   "jul", "aug", "sep", "oct", "nov", "dec"),
                 levels = levels(df_clean$month), ordered = TRUE),   # same ordered levels as df_clean$month
  quarter = rep(c("Q1", "Q2", "Q3", "Q4"), each = 3)                 # 3 months per quarter
)
month_lookup                                                         # print the lookup table to check it

# Step 2: Merge the lookup table into the main data (adds one column: quarter)
n_before <- nrow(df_clean)                                           # remember the number of rows before merging
df_clean <- df_clean %>%
  left_join(month_lookup, by = "month") %>%                          # keep all rows of df_clean, add the matching quarter
  mutate(quarter = factor(quarter))                                  # store quarter as a factor

# Step 3: Check the merge
nrow(df_clean) == n_before         # should be TRUE (no rows added or lost)
sum(is.na(df_clean$quarter))       # should be 0 (every month found its quarter)
table(df_clean$quarter)            # number of customers per quarter


#  Create age groups 
df_clean <- df_clean %>%
  mutate(age_group = cut(age,
                         breaks = c(17, 29, 39, 49, 59, Inf),
                         labels = c("18-29", "30-39", "40-49", "50-59", "60+")))

table(df_clean$age_group)        # counts per group
sum(is.na(df_clean$age_group))   # should be 0
sum(table(df_clean$age_group))   # should be 44923



df_clean <- df_clean %>%
  mutate(was_contacted_before = factor(if_else(pdays == -1, "no", "yes")),
         pdays_clean = if_else(pdays == -1, NA_integer_, pdays))

# Evidence: poutcome "unknown" vs. not previously contacted
table(df_clean$was_contacted_before, df_clean$poutcome == "unknown")
# Expected: contacted before = no  -> 36,699 unknown, 0 known
#           contacted before = yes -> 5 unknown, 8,219 known

# ---- Reshaping: wide to long format ----

# Step 1: Subscription rate by quarter and contact type (wide table)
rate_wide <- df_clean %>%
  group_by(quarter, contact) %>%
  summarise(rate = round(mean(y == "yes") * 100, 1), .groups = "drop") %>%
  pivot_wider(names_from = contact, values_from = rate)   # one column per contact type
rate_wide

# Step 2: Convert it back to long format
rate_long <- rate_wide %>%
  pivot_longer(cols = -quarter, names_to = "contact", values_to = "rate")
rate_long

# ---- 4. Outlier detection (IQR rule) ----
num_vars <- c("balance", "duration", "campaign", "previous")
sapply(df_clean[num_vars], function(x) length(boxplot.stats(x)$out))

# Extreme values in previous (275 is far from the rest)
sort(df_clean$previous, decreasing = TRUE)[1:5]     # 275 58 55 51 41
df_clean %>% filter(previous > 50) %>% select(previous, pdays, poutcome, y)

df_clean <- df_clean %>% filter(previous < 100)    # Remove the single extreme outlier (previous = 275) before scaling

# ---- 5. Standardization (z-scores) ----
z_vars <- c("age", "balance", "duration", "campaign", "previous")
df_clean <- df_clean %>%
  mutate(across(all_of(z_vars), ~ as.numeric(scale(.x)), .names = "{.col}_z"))
round(colMeans(df_clean[paste0(z_vars, "_z")]), 3)   # all 0
sapply(df_clean[paste0(z_vars, "_z")], sd)            # all 1



table(df_clean$was_contacted_before)
table(df_clean$was_contacted_before, df_clean$previous == 0)  # should match
sum(is.na(df_clean$pdays_clean))   # should equal the "no" count

# ---- 6. Final checks (should match the report) ----
nrow(df_clean)                        # 44922
ncol(df_clean)                        # 26  (17 original + 4 derived + 5 standardized)
names(df_clean)                       # check that quarter is in the list
table(df_clean$quarter)               # Q1 4497, Q2 21911, Q3 13618, Q4 4896
table(df_clean$was_contacted_before)  # no 36699, yes 8223
table(df_clean$y)                     # no 39667, yes 5255
sum(is.na(df_clean$month))            # 0

# ---- 7. Save the cleaned data ----
dir.create("data", showWarnings = FALSE)
saveRDS(df_clean, "data/df_clean.rds")   # keeps factors and ordered month
check <- readRDS("data/df_clean.rds")
dim(check)      # expected: 44922 rows, 26 columns