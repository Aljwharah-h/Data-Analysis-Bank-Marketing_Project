

library(tidyverse)

# ---- 1. Load data ----

list.files()
df_raw <- read.csv("bank-full.csv", sep = ";")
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

table(df_clean$was_contacted_before)
table(df_clean$was_contacted_before, df_clean$previous == 0)  # should match
sum(is.na(df_clean$pdays_clean))   # should equal the "no" count



