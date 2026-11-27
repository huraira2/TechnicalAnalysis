# Appendix - AI Prompts and Key Responses

**Assignment 3: Prompting R Functions with AI** · Paramjeet Singh (664430351) · BDA400

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> drafting the first version of an outlier-removal R function, suggesting
> refinements and suggesting edge-case tests. Prompts used: listed below. I
> verified outputs using manual quartile calculations in Excel
> (`Singh_Manual_Check.xlsx`), comparison with `quantile()` and
> `boxplot.stats()`, and 24 automated tests (`Singh_Test_Output_Log.txt`). All
> final calculations are done by myself. I am responsible for the accuracy and
> originality of this work.

| Item | Detail |
|------|--------|
| AI tool | Claude (Anthropic), model Opus 5.5 |
| Date | 2026-11-28 |
| Data | Synthetic vectors and R's built-in `iris` dataset only |

## Original task description

> Remove outliers from a numeric vector using the 1.5 x IQR rule and report which values were removed.

---

## Step 1 - Generate the function

**P1 (seed):**
```text
Write an R function that removes outliers from a numeric vector using the 1.5 x IQR rule and reports which values were removed.
```
*Key response:* a function `remove_outliers(x, k = 1.5)` that calls
`quantile(x, 0.25)` and `quantile(x, 0.75)`, computes the fences and returns
`list(clean, outliers)`.

**P2 (refine):**
```text
Revise the function to include comments, argument validation, and return a clean result.
```
*Key response:* added a comment above each step and `if (!is.numeric(x)) stop(...)`.
This is **Version 1** in the script (`remove_outliers_v1`).

**P3 (explain):**
```text
Explain what each line of the R code does and how you might test if it works correctly.
```
*Key response:* line-by-line explanation; suggested testing with
`c(10, 15, 999, 20, 25)` and comparing with `boxplot.stats()`. The AI said the
results "will match `boxplot.stats()`". I tested this claim (see Test 4) and it is
**not always true**.

---

## Step 2 - Test and debug

**Error found:** running v1 on `c(10, NA, 15, 999, 20, NA, 25)` gave

```text
Error in quantile.default(x, 0.25) :
  missing values and NaN's not allowed if 'na.rm' is FALSE
```

**P4 (debug):**
```text
Fix this error in the R function: "Error in quantile.default(x, 0.25): missing values and NaN's not allowed if 'na.rm' is FALSE"
```
*Key response:* add `na.rm = TRUE` to both `quantile()` calls.

**P5 (debug):**
```text
Update the function to handle NA values and report how many NAs were dropped.
```
*Key response:* drop NAs first with `x[!is.na(x)]`, return `n_na`. (**Version 2**)

**P6 (optimise):**
```text
Optimize the function for efficiency and readability.
```
*Key response:* one `quantile(..., c(0.25, 0.75), names = FALSE)` call instead
of two, a logical vector `is_out` reused for both outputs, `call. = FALSE` in
error messages, a one-line `summary` string.

**P7 (tests):**
```text
How could you test this function with edge cases?
```
*Key response:* constant vector, all NA, empty vector, negative values,
non-numeric input, different `k`, a built-in dataset.

---

## Step 3 - Reflection prompts

**P8:**
```text
Summarize how this R function changed across revisions.
```
*Key response (summary):* v1 basic IQR filter -> v2 NA handling -> v3
single quantile call, structured return value with fences and summary.

**P9:**
```text
Highlight what improvements were human-driven vs. AI-generated.
```
*Key response (summary):* the AI listed the NA fix and optimisation as its own,
and the test ideas as suggestions. My own changes are listed below.

---

## Version history

| Version | Change | Source |
|---------|--------|--------|
| v1 | Basic IQR function with comments and numeric check | AI (P1, P2) |
| v2 | `na.rm` / drop NAs before quantiles, count NAs | AI (P4, P5) after I found the error |
| v3 | Single `quantile()` call, `is_out` vector, summary string | AI (P6) |
| v3 | Validate `k` (v1 flagged **every** value when `k = -1`) | **Human** |
| v3 | `method = "tukey"` option using `fivenum()` so results match `boxplot.stats()` | **Human** |
| v3 | `index` of outliers in the **original** vector (correct even with NAs) | **Human** |
| v3 | Fewer than 2 values -> warning instead of error | **Human** |
| v3 | `c(NA, NA, NA)` is logical in R -> convert to numeric instead of rejecting | **Human** (found by Test 5) |
| v3 | 24 automated tests + Excel manual check | **Human** |
