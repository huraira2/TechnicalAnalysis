# Appendix - AI Prompts and Key Responses

**Assignment 4: Ask AI - Clean This Dataset with R and dplyr** · Paramjeet Singh (664430351) · BDA400

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> suggesting data cleaning steps and drafting dplyr code. Prompts used: listed
> below. I verified outputs using before/after `summary()`, `nrow()` and
> `sum(is.na())` checks, 10 `stopifnot()` sanity checks and an independent
> recount in Excel (`singh_paramjeet_verification.xlsx`). All final
> calculations are done by myself. I am responsible for the accuracy and
> originality of this work.

| Item | Detail |
|------|--------|
| AI tool | Claude (Anthropic), model Opus 5.5 |
| Date | 2026-11-28 |
| Data shared with AI | Only `head(raw, 10)` and `names(raw)` of the synthetic course file |

## Step 1 - Explore

**P1 (seed):**
```text
I have a sales dataset in R with missing customer IDs, inconsistent region names, and outliers in revenue. What are common data cleaning steps I should perform using dplyr?
```
*Key response:* general steps: `filter(!is.na(CustomerID))`, standardise text with
`tolower()`/`trimws()`/`recode()`, remove outliers with percentiles or IQR,
`distinct()` for duplicates, check with `summary()`.

**P2 (refine)** - pasted `head(raw, 10)`:
```text
Here is a sample of my data (first 10 rows). Suggest R code using dplyr to fix these issues.
```
*Key response:* the `ai_v1()` pipeline in Part 2 of the script. It still used
`CustomerID`, `Region` and `Revenue`, which are **not** in my data.

**P3 (validate):**
```text
Please explain what each line of your suggested R code does, and how I can confirm it worked correctly.
```
*Key response:* line-by-line explanation; suggested `nrow()`, `sum(is.na())`
and `table()` before and after.

## Step 2 - Implement and debug

Running `ai_v1(raw)` gave:
```text
Error in `filter()`: In argument: `!is.na(CustomerID)`.
Caused by error: object 'CustomerID' not found
```

**P4 (debug)** - pasted the error and `names(raw)`:
```text
This AI-generated code gives an error: 'object not found'. How can I debug or rewrite it in R?
```
*Key response:* check `names()`, map `CustomerID` to `Customer`, drop the Region
step, create `Revenue = Quantity * Price`, filter Revenue between the 1st and 99th
percentile, replace NA Quantity with the median.

Running that code gave a new error:
```text
Caused by error in `quantile.default()`: missing values and NaN's not allowed if 'na.rm' is FALSE
```
With `na.rm = TRUE` it ran but still kept 75 rows with Quantity <= 0 and 4 rows with
Price = 300, so I rejected the percentile approach.

**P5 (refine):**
```text
Simplify this mutate() chain for readability.
```
*Key response:* combine the text fixes into one `mutate()` with `na_if()`,
`coalesce()` and `trimws()`.

**P6 (validate):**
```text
Does this cleaning pipeline follow tidyverse best practices? Suggest improvements.
```
*Key response:* run `distinct()` first, keep filter conditions in one
`filter()`, avoid magic numbers (store thresholds in variables), add checks at the end.

## What I changed myself

| Change | Reason |
|--------|--------|
| Used the real columns (`Product`, `Quantity`, `Price`, `Customer`) | AI code assumed columns that do not exist |
| No median imputation of Quantity | Would invent sales and inflate revenue |
| `Quantity > 0` filter | AI percentile filter kept -5 and 0 |
| IQR fence on **valid** quantities only (67.5) | Including -5/0/1000 distorts the quartiles |
| `Price < 200` business rule | IQR fence for Price is 312 and misses the ten 300.00 values |
| Blank Product -> "Unknown" instead of dropping | `is.na()` does not see `""`; keeps valid sales |
| Keep the valid copy of conflicting OrderID 265 | `distinct()` alone keeps both copies |
| 10 `stopifnot()` checks + Excel recount | Verification pattern |
