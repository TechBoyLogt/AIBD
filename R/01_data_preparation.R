#Data preparation (Lab 1 and Lab 2)
#Input:  data/data.csv, Taiwanese Bankruptcy Prediction (UCI), 6,819 firms x 96 columns
#Output: data/data_clean.rds         cleaned ratios on their original 0-1 scale
#        data/data_clean_scaled.rds  the same ratios standardised (mean 0, sd 1) for modelling
library("dplyr")

#---- Lab 1: importing and inspecting the data ----

#This imports the code in csv
importingdata <- read.csv("data/data.csv", check.names = FALSE)

#Showing the head meaning the first few rows of data
head(importingdata)

#This shows all the columns which are used
colnames(importingdata)

#---- Lab 2: cleaning the data ----

#Datacleaning dropping the na and nan's without imputation
sum(is.na(importingdata))

#Dropping any missing rows with checks to see if every row is complete
cleaned_data <- importingdata[complete.cases(importingdata), ]
nrow(cleaned_data)   # 6,819, so no firm is removed

#Check the data types and inspect the Net Income Flag column
str(importingdata)
table(importingdata$`Net Income Flag`)   # 1 for every firm, so it carries no information

#Short snake_case names, the lookup table links them to the original names
lookup <- read.csv("data/column_name_lookup.csv")
stopifnot(identical(names(cleaned_data), lookup$original))
names(cleaned_data) <- lookup$new

#Columns that are removed
drop_constant  <- "net_income_flag"   # same value for every firm
drop_duplicate <- c(                  # |r| > 0.95 with a ratio that is kept
  "roa_b_before_interest_and_depreciation_after_tax", "realized_sales_gross_margin",
  "after_tax_net_interest_rate", "continuous_interest_rate_after_tax",
  "net_value_per_share_a", "net_value_per_share_c", "per_share_net_profit_before_tax",
  "regular_net_profit_growth_rate", "net_worth_to_assets",
  "operating_profit_to_paid_in_capital", "net_profit_before_tax_to_paid_in_capital",
  "current_liability_to_liability", "current_liability_to_equity",
  "net_income_to_total_assets", "gross_profit_to_sales", "liability_to_equity",
  "quick_assets_to_current_liability")   # same as quick_ratio once the errors are fixed
drop_broken    <- c(                  # thousands of values in the billions instead of 0-1
  "operating_expense_rate", "research_and_development_expense_rate",
  "total_asset_growth_rate", "inventory_turnover_rate_times",
  "fixed_assets_turnover_frequency", "current_asset_turnover_rate",
  "quick_asset_turnover_rate", "cash_turnover_rate")

#Check: how many values of each column are outside the 0-1 range
sort(sapply(cleaned_data, function(v) sum(v > 1)), decreasing = TRUE)[1:25]

data_clean <- cleaned_data %>%
  select(-all_of(c(drop_constant, drop_duplicate, drop_broken))) %>%
  mutate(bankrupt              = factor(bankrupt, levels = c(0, 1), labels = c("No", "Yes")),
         liability_assets_flag = factor(liability_assets_flag, levels = c(0, 1),
                                        labels = c("No", "Yes")))

#A few kept ratios still have some values in the billions (data entry errors),
#these are replaced by the median of the valid values of that ratio
ratio_cols <- names(data_clean)[sapply(data_clean, is.numeric)]
for (v in ratio_cols) {
  wrong <- data_clean[[v]] > 1
  data_clean[[v]][wrong] <- median(data_clean[[v]][!wrong])
}
summary(data_clean[ratio_cols])   # every ratio is now between 0 and 1

#Extra columns for the exploration: negative equity and Low / Medium / High groups
tertiles <- function(v) cut(v, quantile(v, c(0, 1/3, 2/3, 1)), include.lowest = TRUE,
                            labels = c("Low", "Medium", "High"))
data_clean <- data_clean %>%
  mutate(negative_equity     = liability_assets_flag == "Yes",
         debt_level          = tertiles(debt_ratio_pct),
         profitability_level = tertiles(roa_c_before_interest_and_depreciation_before_interest))

dim(data_clean)   # 6,819 firms, 73 columns
saveRDS(data_clean, "data/data_clean.rds")

#Standardise every ratio to mean 0 and sd 1, so no ratio dominates the distances in k-means
data_clean_scaled <- data_clean %>%
  select(-negative_equity, -debt_level, -profitability_level) %>%
  mutate(across(where(is.numeric), ~ as.numeric(scale(.x))))

saveRDS(data_clean_scaled, "data/data_clean_scaled.rds")
