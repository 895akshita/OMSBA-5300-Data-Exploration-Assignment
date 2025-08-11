#############################################
# 01_analysis.R
# Purpose: Import, clean, merge Google Trends + Scorecard data,
#          perform analysis including difference-in-differences,
#          and generate visualizations.
# Author: Akshita Bhalla
#############################################

# === Libraries ===
library(tidyverse)
library(rio)
library(lubridate)
library(fixest)

# === 1. Import Google Trends Data ===
trend_files <- list.files(
  path = "../data",
  pattern = "^trends_up_to_.*\\.csv$",
  full.names = TRUE
)

trend_data <- import_list(trend_files, rbind = TRUE)

# Create date variable safely (handle possible missing or malformed strings)
trend_data <- trend_data %>%
  mutate(date = ymd(str_sub(monthorweek, 1, 10), quiet = TRUE)) %>%
  filter(!is.na(date))  # Remove rows where date conversion failed

# Standardize index by schname + keynum (handle groups with zero or one observation)
trend_data <- trend_data %>%
  group_by(schname, keynum) %>%
  mutate(index_std = {
    idx_sd <- sd(index, na.rm = TRUE)
    if (is.na(idx_sd) || idx_sd == 0) {
      0
    } else {
      (index - mean(index, na.rm = TRUE)) / idx_sd
    }
  }) %>%
  ungroup()

# === 2. Import ID name link ===
id_link <- import("../data/id_name_link.csv") %>%
  mutate(unitid = as.numeric(unitid)) %>%
  filter(!is.na(unitid))

# === 3. Join trend_data with id_link by schname (keep all rows to preserve data) ===
trend_joined <- inner_join(trend_data, id_link, by = "schname", relationship = "many-to-many")

# Check for duplicates in schname (optional)
dup_sch <- trend_joined %>% count(schname) %>% filter(n > 1)
cat("Number of duplicate school names after join:", nrow(dup_sch), "\n")

# === 4. Import Scorecard Data ===
scorecard <- import("../data/Most+Recent+Cohorts+(Scorecard+Elements).csv") %>%
  mutate(UNITID = as.numeric(UNITID)) %>%
  filter(!is.na(UNITID))

# === 5. Merge with Scorecard by unitid (keep only matching units) ===
final_data <- inner_join(trend_joined, scorecard, by = c("unitid" = "UNITID"))

cat("Rows after merging with Scorecard:", nrow(final_data), "\n")

# === 6. Filter to Bachelor's predominant colleges (PREDDEG == 3) ===
final_data <- final_data %>%
  filter(PREDDEG == 3)

# === 7. Prepare earnings variable ===
# Fix any problematic column names for earnings
earn_col_name <- grep("^md_earn_wne_p10", colnames(final_data), value = TRUE)
if(length(earn_col_name) == 0) {
  stop("Earnings column md_earn_wne_p10 not found in final_data.")
}

final_data <- final_data %>%
  rename(md_earn_wne_p10 = all_of(earn_col_name)) %>%
  mutate(md_earn_wne_p10 = as.numeric(md_earn_wne_p10))

# Remove rows with missing earnings or index_std
final_data <- final_data %>%
  filter(!is.na(md_earn_wne_p10), !is.na(index_std))

# === 8. Create high_earn indicator ===
median_earn <- median(final_data$md_earn_wne_p10, na.rm = TRUE)

final_data <- final_data %>%
  mutate(high_earn = if_else(md_earn_wne_p10 > median_earn, 1, 0))

# === 9. Create post policy indicator ===
release_date <- ymd("2015-09-01")

final_data <- final_data %>%
  mutate(post = if_else(date >= release_date, 1, 0))

# === 10. Aggregate data to college-week level ===
college_week <- final_data %>%
  group_by(schname, date, high_earn, post) %>%
  summarise(mean_index_std = mean(index_std, na.rm = TRUE), .groups = "drop")

# === 11. Difference-in-Differences regression ===
did_model <- feols(mean_index_std ~ post * high_earn,
                   cluster = ~schname,
                   data = college_week)

print(summary(did_model))

# Save regression summary to file
capture.output(summary(did_model), file = "../data/did_model_summary.txt")

# === 12. Visualization ===
# Plot 1: Time Trend of Search Interest by Earnings Group
plot1 <- college_week %>%
  group_by(date, high_earn) %>%
  summarise(mean_std = mean(mean_index_std, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = date, y = mean_std, color = factor(high_earn))) +
  geom_line(size = 1) +
  geom_vline(xintercept = as.numeric(release_date), linetype = "dashed", color = "black") +
  labs(
    title = "Google Search Interest for High vs Low Earnings Colleges",
    subtitle = "Dashed line = College Scorecard Release (Sep 2015)",
    x = "Date", y = "Mean Std. Search Index",
    color = "High Earnings (1=Yes)"
  ) +
  theme_minimal()

print(plot1)
ggsave("../Plot/did_plot.png", plot = plot1, width = 8, height = 5)


# Similarly, fix the other two plots by storing in variables and calling ggsave separately:

# Plot 2: Distribution of Median Earnings
plot2 <- ggplot(final_data, aes(x = md_earn_wne_p10, fill = factor(high_earn))) +
  geom_histogram(bins = 30, color = "black", alpha = 0.7) +
  geom_vline(xintercept = median_earn, linetype = "dashed", color = "red", size = 1) +
  labs(
    title = "Distribution of Median Earnings (10 years after graduation)",
    subtitle = paste("Dashed red line = Median =", round(median_earn, 0)),
    x = "Median Earnings ($)", y = "Count", fill = "High Earnings"
  ) +
  theme_minimal()

print(plot2)
ggsave("../Plot/earnings_hist.png", plot = plot2, width = 8, height = 5)


# Plot 3: Boxplot Before vs After Release
plot3 <- ggplot(college_week, aes(x = factor(post), y = mean_index_std, fill = factor(high_earn))) +
  geom_boxplot(outlier.size = 0.5) +
  labs(
    title = "Search Interest Before vs After College Scorecard Release",
    x = "Post-Release (0 = Before, 1 = After)",
    y = "Mean Std. Search Index",
    fill = "High Earnings"
  ) +
  theme_minimal()

print(plot3)
ggsave("../Plot/boxplot_before_after.png", plot = plot3, width = 8, height = 5)


# === 13. Export cleaned and merged data for reproducibility ===
export(final_data, "../data/cleaned_trends_scorecard.csv")

