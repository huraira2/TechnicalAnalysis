# Assignment 4 - Ask AI: Clean This Dataset with R and dplyr

**Author:** Paramjeet Singh · **Student ID:** 664430351

Cleans the course file `sales_data_dirty.csv` (610 rows) into `sales_data_clean.csv` (351 rows) with dplyr.

| File | Description |
|------|-------------|
| `singh_paramjeet_clean_sales_data.R` | Final cleaning script: exploration, AI v1 code and its error, final pipeline, before/after comparison, 10 checks |
| `singh_paramjeet_before_after_log.txt` | Console log with before and after summaries |
| `singh_paramjeet_data_quality_issues.docx` | Six data quality issues with evidence and fixes |
| `singh_paramjeet_reflection.txt` | Reflection (135 words) |
| `singh_paramjeet_appendix_prompts.md` | All AI prompts, key responses and my changes |
| `singh_paramjeet_verification.xlsx` | Independent recount in Excel (351 rows, $526,162.63) |
| `sales_data_dirty.csv` / `sales_data_clean.csv` | Raw and cleaned data |
| `singh_paramjeet_dataset_cleaning.zip` | All of the above for the LMS |

| Check | Before | After |
|-------|--------|-------|
| Rows | 610 | 351 |
| NA values | 95 | 0 |
| Blank Product | 49 | 0 |
| Duplicate OrderIDs | 10 | 0 |
| Quantity range | -5 to 1000 | 2 to 30 |
| Price max | 300.00 | 199.60 |
