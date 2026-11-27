# ==============================================================================
# singh_paramjeet_clean_sales_data.R   (clean_sales_data.R)
# BDA400 - Data Science Tools and Techniques
# Assignment 4: Ask AI - Clean This Dataset with R and dplyr
# Author : Paramjeet Singh (Student ID: 664430351)
# Date   : 2026-11-28
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for suggesting
# data cleaning steps and drafting dplyr code. Prompts used: listed in the
# PROMPT LOG below and in singh_paramjeet_appendix_prompts.md. I verified
# outputs using before/after summary(), nrow() and sum(is.na()) checks,
# stopifnot() sanity checks in Part 5 of this script, and an independent row
# count in Excel (singh_paramjeet_verification.xlsx). All final calculations
# are done by myself. I am responsible for the accuracy and originality of
# this work.
#
# ------------------------------------------------------------------------------
# PROMPT LOG
# ------------------------------------------------------------------------------
# Step 1
#   P1 (seed)     : "I have a sales dataset in R with missing customer IDs,
#                    inconsistent region names, and outliers in revenue. What
#                    are common data cleaning steps I should perform using
#                    dplyr?"
#   P2 (refine)   : "Here is a sample of my data (first 10 rows). Suggest R
#                    code using dplyr to fix these issues."  [pasted head(raw, 10)]
#   P3 (validate) : "Please explain what each line of your suggested R code
#                    does, and how I can confirm it worked correctly."
# Step 2
#   P4 (debug)    : "This AI-generated code gives an error: 'object not found'.
#                    How can I debug or rewrite it in R?"  [pasted the error]
#   P5 (refine)   : "Simplify this mutate() chain for readability."
#   P6 (validate) : "Does this cleaning pipeline follow tidyverse best
#                    practices? Suggest improvements."
#
# HOW TO RUN: open in RStudio, set the working directory to this folder
# (Session > Set Working Directory > To Source File Location) and click Source.
# To save the before/after log:
#   sink("singh_paramjeet_before_after_log.txt", split = TRUE)
#   source("singh_paramjeet_clean_sales_data.R"); sink()
# ==============================================================================

suppressPackageStartupMessages(library(dplyr))

line <- function(t) cat("\n", strrep("=", 72), "\n ", t, "\n", strrep("=", 72), "\n", sep = "")
cat("BDA400 Assignment 4 - Before / After Log | Paramjeet Singh (664430351)\n")
cat("Run at", format(Sys.time(), "%Y-%m-%d %H:%M"), "|", R.version.string,
    "| dplyr", as.character(packageVersion("dplyr")), "\n")


# ==============================================================================
# PART 1 - LOAD AND EXPLORE (Step 1)
# ==============================================================================
raw <- read.csv("sales_data_dirty.csv", stringsAsFactors = FALSE)

line("BEFORE CLEANING - structure and summary")
glimpse(raw)                                   # column types and first values
print(summary(raw))                            # min/max reveal -5 and 1000

line("BEFORE CLEANING - data quality checks")
cat("Rows                         :", nrow(raw), "\n")
cat("Missing values per column    :\n"); print(colSums(is.na(raw)))
cat("Blank text values per column :\n"); print(colSums(raw == "", na.rm = TRUE))
cat("Exact duplicate rows         :", sum(duplicated(raw)), "\n")
cat("Duplicate OrderIDs           :", sum(duplicated(raw$OrderID)), "\n")
cat("\nProduct labels:\n");   print(table(raw$Product, useNA = "ifany"))
cat("\nCustomer labels:\n");  print(table(raw$Customer, useNA = "ifany"))
cat("\nQuantity values:\n");  print(table(raw$Quantity, useNA = "ifany"))
cat("\nPrices above 200:\n"); print(table(raw$Price[raw$Price > 200]))
cat("\nOrderIDs that appear twice with DIFFERENT values:\n")
conflicts <- raw %>% distinct() %>% group_by(OrderID) %>% filter(n() > 1) %>% ungroup()
print(as.data.frame(conflicts))

# DATA QUALITY ISSUES FOUND (details in singh_paramjeet_data_quality_issues.docx)
#  1. Duplicates      : 9 exact duplicate rows + OrderID 265 entered twice with
#                       Quantity 25 and 1000 (conflicting duplicate).
#  2. Missing values  : 95 NA in Quantity, 49 blank Product names.
#  3. Invalid values  : Quantity -5 (37 rows) and 0 (44 rows) - an order cannot
#                       have zero or negative units.
#  4. Outliers        : Quantity 100 (55) and 1000 (20) vs normal 2-30;
#                       Price exactly 300.00 (10 rows) vs normal 5.90-199.60.
#  5. Formatting      : Customer names all lower case ("eve") while Product is
#                       Title Case - inconsistent for reporting.
#  6. Column mismatch : no CustomerID, Region or Revenue columns, although the
#                       course prompt assumes them (affects the AI code below).


# ==============================================================================
# PART 2 - AI-GENERATED CODE, FIRST VERSION (response to P2), UNCHANGED
#   The AI wrote this from the seed prompt, which mentions CustomerID, Region
#   and Revenue. Running it shows the "object not found" error.
# ==============================================================================
ai_v1 <- function(sales) {
  sales %>%
    filter(!is.na(CustomerID)) %>%                       # drop missing IDs
    mutate(Region = tolower(trimws(Region))) %>%         # standardise regions
    mutate(Region = recode(Region, "n" = "north", "s" = "south")) %>%
    filter(Revenue > quantile(Revenue, 0.01) &           # drop outliers
           Revenue < quantile(Revenue, 0.99)) %>%
    distinct()                                           # drop duplicates
}
line("AI v1 code run on the real data")
ai_err <- tryCatch({ ai_v1(raw); "no error" }, error = function(e) conditionMessage(e))
cat("ERROR:", ai_err, "\n")
cat("Cause: the dataset has no CustomerID / Region / Revenue columns. The AI\n",
    "followed the wording of the prompt instead of the real column names.\n")

# AI v2 (response to P4, after I pasted names(raw) and the error):
#   - mapped CustomerID -> Customer, removed the Region step, created
#     Revenue = Quantity * Price, then filtered between the 1st and 99th
#     percentile of Revenue, and replaced NA Quantity with the median.
# Why I did NOT keep v2 as-is (my manual review):
#   a) Revenue is NA when Quantity is NA, so quantile(Revenue) stops with
#      "missing values and NaN's not allowed" (tested below).
#   b) a 1%/99% cut always removes 2% of rows even if they are valid, and it
#      does not remove Quantity = -5 or 0.
#   c) median imputation of Quantity invents sales that never happened, which
#      would inflate reported revenue - not acceptable for a sales report.
#   d) distinct() at the END keeps the conflicting OrderID 265 twice.
v2_err <- tryCatch({
  raw %>% mutate(Revenue = Quantity * Price) %>%
    filter(Revenue > quantile(Revenue, 0.01) & Revenue < quantile(Revenue, 0.99))
  "no error"
}, error = function(e) conditionMessage(e))
cat("\nAI v2 percentile filter on raw data -> ERROR:", gsub("\n", " ", v2_err), "\n")
v2_fixed <- raw %>% mutate(Revenue = Quantity * Price) %>%
  filter(Revenue > quantile(Revenue, 0.01, na.rm = TRUE) &
         Revenue < quantile(Revenue, 0.99, na.rm = TRUE))
cat("Even with na.rm = TRUE it keeps", nrow(v2_fixed), "rows, still including",
    sum(v2_fixed$Quantity <= 0), "rows with Quantity <= 0 and",
    sum(v2_fixed$Price >= 200), "rows with Price 300 -> rejected.\n")


# ==============================================================================
# PART 3 - FINAL CLEANING PIPELINE (AI v3 structure from P5/P6 + my changes)
#   [HUMAN] marks decisions I made myself after testing.
# ==============================================================================

# Outlier fences for Quantity, calculated ONLY on valid, positive quantities
valid_qty <- raw$Quantity[!is.na(raw$Quantity) & raw$Quantity > 0]
q_qty     <- quantile(valid_qty, c(0.25, 0.75))
qty_upper <- unname(q_qty[2] + 1.5 * diff(q_qty))       # Q3 + 1.5*IQR = 67.5
PRICE_MAX <- 200                                         # [HUMAN] price list
# The IQR fence for Price is 312, so it would NOT catch the 300.00 values.
# All real prices are 5.90-199.60; 300.00 appears exactly 10 times, which
# looks like a cap / placeholder, so I used a business rule instead. [HUMAN]

clean <- raw %>%
  # 1. Remove exact duplicate rows first, so counts below are not inflated
  distinct() %>%
  # 2. Standardise text: trim spaces, blank -> NA, consistent casing
  mutate(
    Product  = na_if(trimws(Product), ""),
    Product  = coalesce(Product, "Unknown"),            # [HUMAN] keep the sale,
                                                        # label product Unknown
    Customer = tools::toTitleCase(trimws(Customer))     # "eve" -> "Eve"
  ) %>%
  # 3. Remove rows that cannot be used for revenue
  filter(
    !is.na(Quantity),                                   # [HUMAN] no imputation
    Quantity > 0,                                       # [HUMAN] -5 and 0
    Quantity <= qty_upper,                              # 100 and 1000
    Price > 0, Price < PRICE_MAX                        # [HUMAN] 300.00 cap
  ) %>%
  # 4. Resolve conflicting duplicate OrderIDs (keep one row per order) [HUMAN]
  #    After step 3 the 1000-unit copy of OrderID 265 is gone; this guarantees
  #    uniqueness even if new data has other conflicts.
  group_by(OrderID) %>% slice_min(Quantity, n = 1, with_ties = FALSE) %>% ungroup() %>%
  # 5. Derive the reporting column and sort
  mutate(Revenue = round(Quantity * Price, 2)) %>%
  arrange(OrderID)

write.csv(clean, "sales_data_clean.csv", row.names = FALSE)


# ==============================================================================
# PART 4 - AFTER CLEANING: summaries and comparison
# ==============================================================================
line("AFTER CLEANING - structure and summary")
glimpse(clean)
print(summary(clean))

line("BEFORE vs AFTER comparison")
removed <- c(
  exact_duplicates = sum(duplicated(raw)),
  missing_quantity = sum(is.na(distinct(raw)$Quantity)),
  zero_or_negative = sum(distinct(raw)$Quantity <= 0, na.rm = TRUE),
  quantity_outlier = sum(distinct(raw)$Quantity > qty_upper, na.rm = TRUE),
  price_300        = sum(distinct(raw)$Price >= PRICE_MAX)
)
cmp <- data.frame(
  Check  = c("Rows", "NA values (all columns)", "Blank Product", "Duplicate OrderIDs",
             "Quantity min", "Quantity max", "Price max", "Distinct Product labels",
             "Customer casing"),
  Before = c(nrow(raw), sum(is.na(raw)), sum(raw$Product == ""), sum(duplicated(raw$OrderID)),
             min(raw$Quantity, na.rm = TRUE), max(raw$Quantity, na.rm = TRUE), max(raw$Price),
             paste(sort(unique(raw$Product)), collapse = "/"), "lower case"),
  After  = c(nrow(clean), sum(is.na(clean)), sum(clean$Product == ""), sum(duplicated(clean$OrderID)),
             min(clean$Quantity), max(clean$Quantity), max(clean$Price),
             paste(sort(unique(clean$Product)), collapse = "/"), "Title Case")
)
print(cmp, row.names = FALSE)
cat("\nQuantity fence (Q3 + 1.5*IQR on valid quantities):", qty_upper, "\n")
cat("Rows flagged by each rule (a row can fail more than one rule):\n"); print(removed)
cat("\nProduct labels after:\n");  print(table(clean$Product))
cat("\nCustomer labels after:\n"); print(table(clean$Customer))
cat("\nTotal revenue (clean):", format(sum(clean$Revenue), big.mark = ","), "\n")
cat("Revenue by product:\n")
print(clean %>% group_by(Product) %>%
        summarise(orders = n(), units = sum(Quantity), revenue = sum(Revenue)) %>%
        as.data.frame())


# ==============================================================================
# PART 5 - VERIFICATION (sanity checks; script stops if any fail)
# ==============================================================================
line("VERIFICATION CHECKS")
checks <- c(
  "No missing values in any column"          = sum(is.na(clean)) == 0,
  "No blank Product names"                   = !any(clean$Product == ""),
  "Every OrderID appears once"               = !any(duplicated(clean$OrderID)),
  "No exact duplicate rows"                  = !any(duplicated(clean)),
  "Quantity between 1 and 67.5"              = all(clean$Quantity > 0 & clean$Quantity <= qty_upper),
  "Price between 0 and 200"                  = all(clean$Price > 0 & clean$Price < PRICE_MAX),
  "Customer names in Title Case"             = all(clean$Customer == tools::toTitleCase(clean$Customer)),
  "Revenue = Quantity * Price"               = isTRUE(all.equal(clean$Revenue, round(clean$Quantity * clean$Price, 2))),
  "OrderID 265 kept with Quantity 25"        = identical(clean$Quantity[clean$OrderID == 265], 25L),
  "Clean rows are a subset of raw OrderIDs"  = all(clean$OrderID %in% raw$OrderID)
)
for (i in seq_along(checks)) cat(sprintf("  [%s] %s\n", ifelse(checks[i], "PASS", "FAIL"), names(checks)[i]))
stopifnot(all(checks))
cat("\nAll", length(checks), "checks passed. Clean file: sales_data_clean.csv (",
    nrow(clean), "rows )\n")
