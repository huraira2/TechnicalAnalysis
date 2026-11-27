# ------------------------------------------------------------------------------
# sales_analysis.R
# Author : Paramjeet Singh (ID 664430351)
# Course : BDA400 - Data Science Tools and Techniques, Assignment 1
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for drafting
# comments and layout suggestions. Prompts used: see Appendix.md. I verified
# outputs by running the script in R 4.6.1 and cross-checking totals with
# base R. All final calculations are done by myself. I am responsible for the
# accuracy and originality of this work.
#
# Purpose: Summarise synthetic retail sales by region and category, and plot
#          monthly revenue.
# Input  : data/synthetic_sales.csv  (created by R/generate_data.R)
# Output : output/summary_by_region_category.csv
#          output/monthly_revenue.png
# ------------------------------------------------------------------------------

library(dplyr)
library(ggplot2)

# 1. Load data -----------------------------------------------------------------
sales <- read.csv("data/synthetic_sales.csv", stringsAsFactors = FALSE)
sales$order_date <- as.Date(sales$order_date)

# 2. Clean and derive columns ---------------------------------------------------
sales <- sales %>%
  filter(!is.na(units), !is.na(unit_price), units > 0) %>%
  mutate(
    revenue = units * unit_price,
    month   = format(order_date, "%Y-%m")
  )

# 3. Summarise by region and category ------------------------------------------
summary_tbl <- sales %>%
  group_by(region, category) %>%
  summarise(
    orders        = n(),
    units_sold    = sum(units),
    total_revenue = round(sum(revenue), 2),
    avg_order     = round(mean(revenue), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(total_revenue))

# 4. Monthly revenue trend -----------------------------------------------------
monthly <- sales %>%
  group_by(month) %>%
  summarise(total_revenue = sum(revenue), .groups = "drop")

p <- ggplot(monthly, aes(x = month, y = total_revenue, group = 1)) +
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_point(colour = "steelblue") +
  labs(title = "Monthly Revenue (Synthetic Data)",
       x = "Month", y = "Revenue ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 5. Save outputs --------------------------------------------------------------
dir.create("output", showWarnings = FALSE)
write.csv(summary_tbl, "output/summary_by_region_category.csv", row.names = FALSE)
ggsave("output/monthly_revenue.png", p, width = 8, height = 4.5, dpi = 120)

message("Analysis complete. Files written to output/")
