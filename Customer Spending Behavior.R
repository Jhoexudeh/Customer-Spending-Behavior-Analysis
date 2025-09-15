library(readxl)        # read Excel
library(dplyr)         # data manipulation
library(janitor)       # clean column names
library(ggplot2)       # visualization (for quick checks)
library(stringr)       # string handling
library(tidyr)         # reshaping
library(scales)        # scaling

#---------------------------------------------------------------
# 1. Load Data
#---------------------------------------------------------------
file_path <- "Mall_Customers_cleaned.xlsx"
df <- read_excel(file_path, sheet = 1)

# Inspect structure
glimpse(df)

#---------------------------------------------------------------
# 2. Clean Column Names
#---------------------------------------------------------------
df <- df %>% 
  clean_names()   # convert to snake_case

#---------------------------------------------------------------
# 3. Convert Data Types
#---------------------------------------------------------------
df <- df %>%
  mutate(
    customer_id = as.integer(customer_id),
    age = as.integer(age),
    annual_income_k = as.numeric(annual_income_k),
    spending_score_1_100 = as.numeric(spending_score_1_100),
    gender = as.factor(gender),
    age_bin = as.factor(age_bin),
    spending_category = as.factor(spending_category)
  )

#---------------------------------------------------------------
# 4. Check for Missing & Duplicates
#---------------------------------------------------------------
cat("Missing values per column:\n")
print(colSums(is.na(df)))

df <- df %>% distinct()   # remove duplicate rows

#---------------------------------------------------------------
# 5. Feature Engineering
#---------------------------------------------------------------

# Normalize/scale continuous variables for clustering or modeling
df <- df %>%
  mutate(
    income_scaled = scale(annual_income_k),
    spending_scaled = scale(spending_score_1_100),
    age_scaled = scale(age)
  )

# Create age group labels if not consistent
df <- df %>%
  mutate(age_group = case_when(
    age < 20 ~ "Teen",
    age >= 20 & age < 30 ~ "Young Adult",
    age >= 30 & age < 50 ~ "Adult",
    age >= 50 ~ "Senior",
    TRUE ~ "Unknown"
  ))

#---------------------------------------------------------------
# 6. Quick Summary Stats
#---------------------------------------------------------------
summary_stats <- df %>%
  group_by(gender, spending_category) %>%
  summarise(
    avg_income = mean(annual_income_k),
    avg_spending = mean(spending_score_1_100),
    count = n(),
    .groups = "drop"
  )

print(summary_stats)

#---------------------------------------------------------------
# 7. Save Cleaned Data
#---------------------------------------------------------------
write.csv(df, "Mall_Customers_clean_transformed.csv", row.names = FALSE)