library(tidyverse)   # loads ggplot2, dplyr, and the other tidyverse packages

# Load the cleaned dataset saved by the wrangling script
df_clean <- readRDS("data/df_clean.rds")

# Create a folder for saving the figures (does nothing if it already exists)
dir.create("figures", showWarnings = FALSE)


# ---- Plot 1: Target variable (y) ----

# Step 1: Build a small summary table with the count and percentage of each class
y_summary <- df_clean %>%
  count(y) %>%                               # count the rows in each category of y (no / yes)
  mutate(percent = n / sum(n) * 100)         # convert each count to a percentage of all rows
y_summary                                    # print the table to check: no 39,667 / yes 5,255

# Step 2: Draw the bar plot from the summary table
p1 <- ggplot(y_summary, aes(x = y, y = n, fill = y)) +   # x = category, bar height = count, color = category
  geom_col() +                                           # draw the bars (height taken from the n column)
  geom_text(aes(label = paste0(format(n, big.mark = ","), " (",
                               sprintf("%.2f", percent), "%)")),   # label like "39,667 (88.30%)"
            vjust = -0.5) +                              # place the label just above each bar
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +  # leave 10% empty space on top so the label is not cut off
  labs(title = "Distribution of the Target Variable (y)",     # plot title
       x = "Subscribed to a term deposit",                    # x-axis label
       y = "Number of customers") +                           # y-axis label
  theme_minimal() +                                           # clean white background
  theme(legend.position = "none")                             # hide the legend (the x-axis already shows the categories)

# Step 3: Display the plot and save it as an image for the report
p1
ggsave("figures/01_target_distribution.png", p1, width = 6, height = 4, dpi = 300)

# ---- Plot 2: Distribution of numeric variables ----

# Step 1: Reshape the data from wide to long format.
# Each row becomes one (variable, value) pair, so one plot can show all four variables.
numeric_long <- df_clean %>%
  select(age, balance, duration, campaign) %>%                    # keep only the four numeric variables
  pivot_longer(cols = everything(),                               # turn all selected columns into rows
               names_to = "variable", values_to = "value")        # new columns: variable name and its value

# Step 2: Draw one histogram per variable.
p2 <- ggplot(numeric_long, aes(x = value)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +  # 40 bars; white borders for readability
  facet_wrap(~ variable, scales = "free") +                         # separate panel per variable, each with its own axes
  labs(title = "Distribution of Numeric Variables",
       x = "Value", y = "Number of customers") +
  theme_minimal()

# Step 3: Display and save the plot.
p2
ggsave("figures/02_numeric_distributions.png", p2, width = 9, height = 6, dpi = 300)

# Step 4: Summary statistics to support the interpretation
# (minimum, quartiles, median, mean, maximum of each variable)
summary(df_clean[c("age", "balance", "duration", "campaign")])

# ---- Plot 2b: balance and duration on a log-like scale ----

p2b <- numeric_long %>%
  filter(variable %in% c("balance", "duration")) %>%                 # campaign is discrete, so it gets its own bar plot below
  ggplot(aes(x = value)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  scale_x_continuous(trans = "pseudo_log",                           # log-like scale that also works for zero and negative values
                     breaks = c(-1000, 0, 1000, 100000),             # fewer tick marks so the labels do not overlap
                     labels = scales::comma) +                       # thousand separators
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Distribution of Balance and Duration (log-like scale)",
       x = "Value (pseudo-log scale)", y = "Number of customers") +
  theme_minimal()

p2b
ggsave("figures/02b_skewed_distributions.png", p2b, width = 8, height = 4, dpi = 300)


# ---- Plot 2c: campaign (number of contacts) as a bar plot ----

# campaign is a discrete count, so we show the number of customers for each value.
# Values above 10 are grouped into "10+" to keep the plot readable.
p2c <- df_clean %>%
  mutate(campaign_capped = pmin(campaign, 10)) %>%                   # replace any value above 10 with 10
  ggplot(aes(x = campaign_capped)) +
  geom_bar(fill = "steelblue") +                                     # count the customers for each value
  scale_x_continuous(breaks = 1:10,
                     labels = c(1:9, "10+")) +                       # label the last bar "10+"
  labs(title = "Number of Contacts in the Current Campaign",
       x = "Number of contacts (campaign)", y = "Number of customers") +
  theme_minimal()

p2c
ggsave("figures/02c_campaign_bar.png", p2c, width = 6, height = 4, dpi = 300)

# Exact numbers to cite in the report
mean(df_clean$campaign <= 3) * 100      # % of customers contacted 3 times or fewer
mean(df_clean$campaign > 10) * 100      # % contacted more than 10 times

# ---- Plot 3: Distribution of categorical variables ----

# Step 1: Keep the categorical variables and reshape them to long format
cat_long <- df_clean %>%
  select(job, marital, education, default, housing, loan, contact, poutcome) %>%
  mutate(across(everything(), as.character)) %>%        # convert factors to text so they can be stacked in one column
  pivot_longer(cols = everything(),
               names_to = "variable", values_to = "category")   # one row per (variable, category) pair

# Step 2: Count each category and convert to a percentage within its variable
cat_summary <- cat_long %>%
  count(variable, category) %>%                         # number of customers in each category
  group_by(variable) %>%
  mutate(percent = n / sum(n) * 100) %>%                # percentage inside each variable
  ungroup() %>%
  mutate(is_unknown = category == "unknown")            # flag the "unknown" level to highlight it
cat_summary %>% arrange(variable, desc(percent)) %>% print(n = Inf)

# Step 3: Draw horizontal bars, one panel per variable
p3 <- ggplot(cat_summary, aes(x = percent, y = category, fill = is_unknown)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.1f%%", percent)), hjust = -0.1, size = 3) +  # percentage next to each bar
  scale_fill_manual(values = c("FALSE" = "steelblue", "TRUE" = "firebrick")) +   # "unknown" in red
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +                     # room for the labels
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +                          # one panel per variable
  labs(title = "Distribution of Categorical Variables",
       x = "Percentage of customers", y = NULL) +
  theme_minimal() +
  theme(legend.position = "none")

p3
ggsave("figures/03_categorical_distributions.png", p3, width = 9, height = 10, dpi = 300)

# ---- Plot 3b: Contacts by month ----
p3b <- ggplot(df_clean, aes(x = month)) +
  geom_bar(fill = "steelblue") +                         # month is an ordered factor, so bars follow jan to dec
  labs(title = "Number of Customers Contacted by Month",
       x = "Month of last contact", y = "Number of customers") +
  theme_minimal()

p3b
ggsave("figures/03b_month_distribution.png", p3b, width = 7, height = 4, dpi = 300)

# ---- Plot 4: Call duration by subscription outcome ----

# Step 1: Summary statistics of duration for each group (to cite in the report)
df_clean %>%
  group_by(y) %>%
  summarise(n = n(),
            median_duration = median(duration),                # typical call length
            mean_duration   = round(mean(duration), 1),        # average call length
            q1 = quantile(duration, 0.25),                     # lower quartile
            q3 = quantile(duration, 0.75))                     # upper quartile

# Step 2: Boxplot of duration for each group.
# The axis uses a pseudo-log scale because duration is strongly right-skewed.
p4 <- ggplot(df_clean, aes(x = y, y = duration, fill = y)) +
  geom_boxplot(outlier.alpha = 0.3) +                          # box = middle 50%, line = median, dots = outliers
  scale_y_continuous(trans = "pseudo_log",
                     breaks = c(0, 10, 100, 1000, 5000),       # tick marks on the y-axis
                     labels = scales::comma) +
  labs(title = "Call Duration by Subscription Outcome",
       x = "Subscribed to a term deposit",
       y = "Call duration in seconds (pseudo-log scale)") +
  theme_minimal() +
  theme(legend.position = "none")

p4
ggsave("figures/04_duration_by_y.png", p4, width = 6, height = 4, dpi = 300)


# ---- Plot 5: Subscription rate by category ----

# Step 1: Overall subscription rate (reference line)
overall_rate <- mean(df_clean$y == "yes") * 100        # expected: 11.70

# Step 2: Compute the subscription rate in every category of every variable
rate_summary <- df_clean %>%
  select(job, marital, education, default, housing, loan, contact, poutcome, age_group, y) %>%
  mutate(across(-y, as.character)) %>%                  # convert factors to text so they can be stacked
  pivot_longer(cols = -y, names_to = "variable", values_to = "category") %>%   # one row per (customer, variable)
  group_by(variable, category) %>%
  summarise(n = n(),                                    # customers in this category
            rate = mean(y == "yes") * 100,              # % who subscribed in this category
            .groups = "drop")
rate_summary %>% arrange(variable, desc(rate)) %>% print(n = Inf)

# Step 3: Horizontal bars, one panel per variable, with the overall rate as a dashed line
p5 <- ggplot(rate_summary, aes(x = rate, y = category)) +
  geom_col(fill = "steelblue") +
  geom_vline(xintercept = overall_rate, linetype = "dashed", color = "firebrick") +  # overall rate
  geom_text(aes(label = sprintf("%.1f%%", rate)), hjust = -0.1, size = 3) +          # rate next to each bar
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  facet_wrap(~ variable, scales = "free_y", ncol = 3) +
  labs(title = "Subscription Rate by Category",
       subtitle = "Dashed line = overall subscription rate (11.70%)",
       x = "Subscription rate (% of customers who subscribed)", y = NULL) +
  theme_minimal()

p5
ggsave("figures/05_subscription_rate_by_category.png", p5, width = 12, height = 10, dpi = 300)

# ---- Plot 5b: Subscription rate by month ----
month_rate <- df_clean %>%
  group_by(month) %>%
  summarise(n = n(), rate = mean(y == "yes") * 100)    # rate per month (month keeps jan-to-dec order)
month_rate

p5b <- ggplot(month_rate, aes(x = month, y = rate)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "firebrick") +
  geom_text(aes(label = sprintf("%.1f%%", rate)), vjust = -0.5, size = 3) +
  labs(title = "Subscription Rate by Month of Last Contact",
       x = "Month", y = "Subscription rate (%)") +
  theme_minimal()

p5b
ggsave("figures/05b_subscription_rate_by_month.png", p5b, width = 8, height = 4, dpi = 300)

# ---- Plot 6: Age, balance and campaign by subscription outcome ----

# Step 1: Reshape the three numeric variables to long format, keeping y
numeric_by_y <- df_clean %>%
  select(age, balance, campaign, y) %>%
  pivot_longer(cols = -y, names_to = "variable", values_to = "value")

# Step 2: One boxplot panel per variable, split by y
p6 <- ggplot(numeric_by_y, aes(x = y, y = value, fill = y)) +
  geom_boxplot(outlier.alpha = 0.3) +
  facet_wrap(~ variable, scales = "free_y") +      # each variable has its own y-axis
  labs(title = "Age, Balance and Number of Contacts by Subscription Outcome",
       x = "Subscribed to a term deposit", y = "Value") +
  theme_minimal() +
  theme(legend.position = "none")

p6
ggsave("figures/06_numeric_by_y.png", p6, width = 9, height = 5, dpi = 300)

# Step 3: Summary statistics to cite in the report
numeric_by_y %>%
  group_by(variable, y) %>%
  summarise(median = median(value), mean = round(mean(value), 1), .groups = "drop")

# Step 4: Subscription rate by previous contact
df_clean %>%
  group_by(was_contacted_before) %>%
  summarise(n = n(), rate = round(mean(y == "yes") * 100, 2))   # expected: 9.17 and 22.97

# ---- Plot 6d: Subscription rate by number of contacts (campaign) ----

campaign_rate <- df_clean %>%
  mutate(campaign_group = cut(campaign,
                              breaks = c(0, 1, 2, 3, 5, Inf),             # group the number of contacts
                              labels = c("1", "2", "3", "4-5", "6+"))) %>%
  group_by(campaign_group) %>%
  summarise(n = n(),                                                     # customers in each group
            rate = mean(y == "yes") * 100)                               # % who subscribed
campaign_rate

p6d <- ggplot(campaign_rate, aes(x = campaign_group, y = rate)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "firebrick") +
  geom_text(aes(label = sprintf("%.1f%%", rate)), vjust = 1.5, color = "white") +   # label inside the bar
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +                         # extra space on top
  labs(title = "Subscription Rate by Number of Contacts in the Current Campaign",
       subtitle = "Dashed line = overall subscription rate (11.70%)",
       x = "Number of contacts (campaign)", y = "Subscription rate (%)") +
  theme_minimal()

p6d
ggsave("figures/06d_campaign_rate.png", p6d, width = 7, height = 4, dpi = 300)
# ---- Plot 6c: balance by outcome on a log-like scale (self-contained version) ----
p6c <- ggplot(df_clean, aes(x = y, y = balance, fill = y)) +   # uses df_clean directly, no reshaping needed
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_continuous(trans = "pseudo_log",                     # log-like scale that also handles zero and negative values
                     breaks = c(-1000, 0, 10, 100, 1000, 10000, 100000),
                     labels = scales::comma) +
  labs(title = "Balance by Subscription Outcome (log-like scale)",
       x = "Subscribed to a term deposit",
       y = "Balance in euros (pseudo-log scale)") +
  theme_minimal() +
  theme(legend.position = "none")

p6c
ggsave("figures/06c_balance_by_y.png", p6c, width = 5, height = 4.5, dpi = 300)




# ---- Plot 7: Correlation matrix of numeric variables ----

# Step 1: Compute the correlation between every pair of numeric variables
num_cols <- c("age", "balance", "duration", "campaign", "previous")
cor_matrix <- cor(df_clean[num_cols])           # Pearson correlation matrix
round(cor_matrix, 2)                            # print rounded values

# Step 2: Reshape the matrix to long format for plotting
cor_long <- as.data.frame(as.table(cor_matrix)) %>%   # turn the matrix into rows: Var1, Var2, Freq
  rename(var1 = Var1, var2 = Var2, correlation = Freq)

# Step 3: Draw a heatmap with the correlation value in each cell
p7 <- ggplot(cor_long, aes(x = var1, y = var2, fill = correlation)) +
  geom_tile(color = "white") +                                         # colored squares
  geom_text(aes(label = sprintf("%.2f", correlation))) +               # correlation value inside each square
  scale_fill_gradient2(low = "firebrick", mid = "white", high = "steelblue",
                       midpoint = 0, limits = c(-1, 1)) +              # red = negative, blue = positive, white = zero
  labs(title = "Correlation Between Numeric Variables", x = NULL, y = NULL, fill = "Correlation") +
  theme_minimal()

p7
ggsave("figures/07_correlation_matrix.png", p7, width = 6, height = 5, dpi = 300)