# ------------------------------------------------------------------------------
# generate_data.R
# Author : Paramjeet Singh (ID 664430351)
# Course : BDA400 - Data Science Tools and Techniques, Assignment 1
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for drafting
# comments and layout suggestions. Prompts used: see Appendix.md. I verified
# outputs by running the script in R 4.6.1 and inspecting the CSV. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
#
# Purpose: Create a SYNTHETIC retail sales dataset (no real or personal data).
# Output : data/synthetic_sales.csv
# ------------------------------------------------------------------------------

set.seed(400)  # fixed seed so the dataset is reproducible

n <- 360

regions    <- c("North", "South", "East", "West")
categories <- c("Electronics", "Clothing", "Grocery", "Home")
base_price <- c(Electronics = 250, Clothing = 45, Grocery = 12, Home = 80)

dates    <- seq(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day")
category <- sample(categories, n, replace = TRUE)

sales <- data.frame(
  order_id   = sprintf("ORD-%04d", seq_len(n)),
  order_date = sort(sample(dates, n, replace = TRUE)),
  region     = sample(regions, n, replace = TRUE),
  category   = category,
  units      = sample(1:10, n, replace = TRUE),
  unit_price = round(base_price[category] * runif(n, 0.8, 1.2), 2),
  stringsAsFactors = FALSE
)

dir.create("data", showWarnings = FALSE)
write.csv(sales, "data/synthetic_sales.csv", row.names = FALSE)

message("Wrote ", nrow(sales), " rows to data/synthetic_sales.csv")
