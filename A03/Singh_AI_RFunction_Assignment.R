# ==============================================================================
# Singh_AI_RFunction_Assignment.R
# BDA400 - Data Science Tools and Techniques
# Assignment 3: Prompting R Functions with AI
# Author : Paramjeet Singh (Student ID: 664430351)
# Date   : 2026-11-28
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for drafting
# the first version of the R function, suggesting refinements and suggesting
# edge-case tests. Prompts used: listed in the PROMPT LOG below and in
# Singh_Appendix_Prompts.md. I verified outputs using manual quartile
# calculations (Excel QUARTILE.INC in Singh_Manual_Check.xlsx), comparison with
# base R's quantile() and boxplot.stats(), and the automated tests in Part 4 of
# this script. All final calculations are done by myself. I am responsible for
# the accuracy and originality of this work.
#
# ------------------------------------------------------------------------------
# ORIGINAL TASK DESCRIPTION (one sentence)
# ------------------------------------------------------------------------------
#   "Remove outliers from a numeric vector using the 1.5 x IQR rule and report
#    which values were removed."
#
# ------------------------------------------------------------------------------
# PROMPT LOG (full prompts + key responses are in Singh_Appendix_Prompts.md)
# ------------------------------------------------------------------------------
#   P1 (seed)   : Write an R function that removes outliers from a numeric
#                 vector using the 1.5 x IQR rule and reports which values were
#                 removed.
#   P2 (refine) : Revise the function to include comments, argument validation,
#                 and return a clean result.
#   P3 (explain): Explain what each line of the R code does and how you might
#                 test if it works correctly.
#   P4 (debug)  : Fix this error in the R function: "Error in quantile.default
#                 (x, 0.25): missing values and NaN's not allowed if 'na.rm' is
#                 FALSE"
#   P5 (debug)  : Update the function to handle NA values and report how many
#                 NAs were dropped.
#   P6 (optim.) : Optimize the function for efficiency and readability.
#   P7 (tests)  : How could you test this function with edge cases?
#   P8 (review) : Summarize how this R function changed across revisions.
#   P9 (review) : Highlight what improvements were human-driven vs.
#                 AI-generated.
#
# HOW TO RUN
#   Open this file in RStudio and click "Source" (or Ctrl+Shift+S).
#   The test results are printed to the console. To save them as a log:
#     sink("Singh_Test_Output_Log.txt", split = TRUE)
#     source("Singh_AI_RFunction_Assignment.R", echo = FALSE)
#     sink()
#   Only synthetic data and R's built-in 'iris' dataset are used.
# ==============================================================================


# ==============================================================================
# PART 1 - VERSION 1: AI-GENERATED FUNCTION (response to P1 + P2), UNCHANGED
#          My line-by-line explanation is in the comments starting with "##".
# ==============================================================================

remove_outliers_v1 <- function(x, k = 1.5) {
  # Check that the input is numeric                        (AI comment)
  if (!is.numeric(x)) stop("x must be a numeric vector")
  ## Validation: stops with a clear message if x is text, a factor, etc.

  # Calculate the first and third quartiles               (AI comment)
  q1 <- quantile(x, 0.25)
  ## q1 = 25th percentile of x. BUG: no na.rm = TRUE, so ANY NA in x makes
  ## quantile() throw an error (found in Test 2).
  q3 <- quantile(x, 0.75)
  ## q3 = 75th percentile of x. Same NA problem as q1.

  # Interquartile range                                    (AI comment)
  iqr <- q3 - q1
  ## IQR = Q3 - Q1, the spread of the middle 50% of the data.
  ## Note: the result keeps the name "75%" from quantile(), which leaks into
  ## the output later - a small readability issue.

  # Lower and upper fences                                 (AI comment)
  lower <- q1 - k * iqr
  ## Lower fence: anything below Q1 - 1.5*IQR is an outlier.
  upper <- q3 + k * iqr
  ## Upper fence: anything above Q3 + 1.5*IQR is an outlier.

  # Identify outliers                                      (AI comment)
  outliers <- x[x < lower | x > upper]
  ## Logical subsetting keeps the values outside the fences.

  # Return the cleaned data and the removed values         (AI comment)
  list(clean = x[x >= lower & x <= upper], outliers = outliers)
  ## Returns a list: $clean (kept values) and $outliers (removed values).
  ## Missing: no check that k is positive, no info on the fences used,
  ## no handling of empty / all-NA / constant vectors.
}


# ==============================================================================
# PART 2 - VERSION 3: FINAL, DEBUGGED AND IMPROVED FUNCTION
#   v2 = AI fix for NA error (P4/P5).  v3 = AI optimisation (P6) + my manual
#   changes, marked [HUMAN] below.
# ==============================================================================

#' Remove outliers from a numeric vector using the IQR (Tukey fence) rule.
#'
#' @param x        A numeric vector. NA values are dropped before the
#'                 calculation and counted in the result.
#' @param k        Fence multiplier (default 1.5; 3 = "extreme" outliers).
#' @param method   "quantile" (default, same as quantile() type 7 and Excel
#'                 QUARTILE.INC) or "tukey" (hinges from fivenum(), identical
#'                 to boxplot.stats()).                              [HUMAN]
#' @return A list with:
#'   clean     - x without outliers and without NAs (original order kept)
#'   outliers  - the removed values (original order kept)
#'   index     - positions of the outliers in the ORIGINAL x       [HUMAN]
#'   bounds    - named vector: q1, q3, iqr, lower, upper
#'   n_na      - number of NA values dropped
#'   summary   - one-line text summary
remove_outliers <- function(x, k = 1.5, method = c("quantile", "tukey")) {

  # ---- 1. Argument validation ------------------------------------------------
  if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)  # [HUMAN] c(NA, NA) is
                                                          # logical in R, treat
                                                          # it as numeric NAs
  if (!is.numeric(x)) {                                   # reject text/factors
    stop("`x` must be a numeric vector, not ", class(x)[1], ".", call. = FALSE)
  }
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 0) {   # [HUMAN]
    stop("`k` must be a single non-negative number.", call. = FALSE)
  }
  method <- match.arg(method)                             # "quantile"/"tukey"

  # ---- 2. Handle missing values ----------------------------------------------
  is_na <- is.na(x)                                       # TRUE where NA/NaN
  n_na  <- sum(is_na)                                     # how many dropped
  vals  <- x[!is_na]                                      # values to analyse

  # ---- 3. Edge case: fewer than 2 usable values -------------------- [HUMAN]
  if (length(vals) < 2) {
    warning("Fewer than 2 non-missing values: nothing removed.", call. = FALSE)
    return(list(clean = vals, outliers = numeric(0), index = integer(0),
                bounds = c(q1 = NA, q3 = NA, iqr = NA, lower = NA, upper = NA),
                n_na = n_na,
                summary = sprintf("0 outliers removed, %d NA dropped", n_na)))
  }

  # ---- 4. Quartiles -----------------------------------------------------------
  if (method == "tukey") {
    h  <- stats::fivenum(vals)                            # Tukey hinges
    q1 <- h[2]; q3 <- h[4]                                # lower/upper hinge
  } else {
    q  <- stats::quantile(vals, c(0.25, 0.75), names = FALSE)  # one call (P6)
    q1 <- q[1]; q3 <- q[2]                                # unnamed numbers
  }

  # ---- 5. Fences --------------------------------------------------------------
  iqr   <- q3 - q1                                        # interquartile range
  lower <- q1 - k * iqr                                   # lower fence
  upper <- q3 + k * iqr                                   # upper fence

  # ---- 6. Flag outliers (positions refer to the original x) ------------------
  is_out <- !is_na & (x < lower | x > upper)              # NA never an outlier
  is_out[is.na(is_out)] <- FALSE                          # safety for NA rows

  # ---- 7. Build a clean result ------------------------------------------------
  list(
    clean    = x[!is_na & !is_out],                       # kept values
    outliers = x[is_out],                                 # removed values
    index    = which(is_out),                             # [HUMAN] positions
    bounds   = c(q1 = q1, q3 = q3, iqr = iqr, lower = lower, upper = upper),
    n_na     = n_na,
    summary  = sprintf("%d outlier(s) removed, %d NA dropped (fences %.2f to %.2f, %s method)",
                       sum(is_out), n_na, lower, upper, method)
  )
}


# ==============================================================================
# PART 3 - SMALL TEST HELPER
# ==============================================================================
n_pass <- 0; n_fail <- 0
check <- function(label, ok) {
  if (isTRUE(ok)) { n_pass <<- n_pass + 1; cat(sprintf("  [PASS] %s\n", label)) }
  else            { n_fail <<- n_fail + 1; cat(sprintf("  [FAIL] %s\n", label)) }
}
header <- function(t) cat("\n", strrep("-", 72), "\n ", t, "\n", strrep("-", 72), "\n", sep = "")

cat("BDA400 Assignment 3 - Test Output Log\n")
cat("Author: Paramjeet Singh (664430351)\n")
cat("Run at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", R.version.string, "\n")


# ==============================================================================
# PART 4 - TESTS
# ==============================================================================

# ---- Test 1: assignment sample vector, v1 vs v3 ------------------------------
header("Test 1: sample vector c(10, 15, 999, 20, 25)")
x1 <- c(10, 15, 999, 20, 25)
cat("Manual calculation (type 7 / Excel QUARTILE.INC):\n")
cat("  sorted = 10 15 20 25 999 ; Q1 = 15 ; Q3 = 25 ; IQR = 10\n")
cat("  lower = 15 - 15 = 0 ; upper = 25 + 15 = 40  ->  999 is the only outlier\n\n")
r1_v1 <- remove_outliers_v1(x1)
cat("v1 output:\n"); print(r1_v1)
r1 <- remove_outliers(x1)
cat("v3 output:\n"); print(r1)
check("v1 removes 999",                identical(r1_v1$outliers, 999))
check("v3 removes 999",                identical(r1$outliers, 999))
check("v3 fences match manual 0 / 40", all.equal(unname(r1$bounds[c("lower", "upper")]), c(0, 40)))
check("v3 index of outlier is 3",      identical(r1$index, 3L))

# ---- Test 2: NA values (bug found in v1) -------------------------------------
header("Test 2: vector with NA values c(10, NA, 15, 999, 20, NA, 25)")
x2 <- c(10, NA, 15, 999, 20, NA, 25)
v1_err <- tryCatch({ remove_outliers_v1(x2); "no error" },
                   error = function(e) conditionMessage(e))
cat("v1 result: ERROR ->", v1_err, "\n")
r2 <- remove_outliers(x2)
cat("v3 result:", r2$summary, "\n")
print(r2[c("clean", "outliers", "index")])
check("v1 fails on NA (bug reproduced)", grepl("missing values", v1_err))
check("v3 handles NA, removes 999",      identical(r2$outliers, 999))
check("v3 counts 2 NAs",                 r2$n_na == 2)
check("v3 index points to original position 4", identical(r2$index, 4L))

# ---- Test 3: comparison with quantile() and boxplot.stats() ------------------
header("Test 3: comparison with base R on synthetic data")
set.seed(664)
x3 <- c(round(rnorm(40, mean = 50, sd = 8), 1), 95, 3, 110)   # 3 planted outliers
r3q <- remove_outliers(x3, method = "quantile")
r3t <- remove_outliers(x3, method = "tukey")
bs  <- boxplot.stats(x3)$out
q   <- quantile(x3, c(.25, .75))
man <- x3[x3 < q[1] - 1.5 * diff(q) | x3 > q[2] + 1.5 * diff(q)]
cat("quantile method :", r3q$summary, "\n   outliers:", r3q$outliers, "\n")
cat("tukey method    :", r3t$summary, "\n   outliers:", r3t$outliers, "\n")
cat("boxplot.stats() : outliers:", bs, "\n")
check("quantile method == manual quantile() calculation", identical(sort(r3q$outliers), sort(man)))
check("tukey method == boxplot.stats()$out",              identical(sort(r3t$outliers), sort(bs)))
check("planted outliers 95, 3, 110 all detected",          all(c(95, 3, 110) %in% r3q$outliers))

# ---- Test 4: where quantile() and boxplot.stats() DISAGREE -------------------
header("Test 4: limitation found - quantile type 7 vs Tukey hinges")
x4 <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 20)
cat("x4 =", x4, "\n")
cat("quantile() Q1/Q3 :", quantile(x4, c(.25, .75)), "-> upper fence",
    quantile(x4, .75) + 1.5 * IQR(x4), "\n")
cat("fivenum() hinges :", fivenum(x4)[c(2, 4)], "-> upper fence",
    fivenum(x4)[4] + 1.5 * (fivenum(x4)[4] - fivenum(x4)[2]), "\n")
r4_v1 <- remove_outliers_v1(x4)
r4q   <- remove_outliers(x4, method = "quantile")
r4t   <- remove_outliers(x4, method = "tukey")
cat("v1 outliers                 :", r4_v1$outliers, "\n")
cat("v3 quantile outliers        :", r4q$outliers, "\n")
cat("v3 tukey outliers           :", r4t$outliers, "\n")
cat("boxplot.stats(x4)$out       :", boxplot.stats(x4)$out, "\n")
check("v1 and boxplot.stats() give the same here", identical(r4_v1$outliers, boxplot.stats(x4)$out))
check("v3 tukey method == boxplot.stats()",       identical(r4t$outliers, boxplot.stats(x4)$out))

x4b <- c(3, 9, 20, 22, 23, 25, 26, 29)
# Manual: type-7 Q1 = 17.25, Q3 = 25.25, IQR = 8  -> lower fence 5.25  -> 3 is an outlier
#         Tukey hinges 14.5 / 25.5, IQR = 11     -> lower fence -2.00 -> no outlier
cat("\nx4b =", x4b, "\n")
cat("quantile() Q1/Q3 :", quantile(x4b, c(.25, .75)),
    " | fivenum() hinges:", fivenum(x4b)[c(2, 4)], "\n")
cat("v1 outliers           :", remove_outliers_v1(x4b)$outliers, "\n")
cat("boxplot.stats()$out   :", boxplot.stats(x4b)$out, "\n")
cat("v3 tukey outliers     :", remove_outliers(x4b, method = "tukey")$outliers, "\n")
check("v1 DISAGREES with boxplot.stats() on x4b (limitation shown)",
      !identical(remove_outliers_v1(x4b)$outliers, boxplot.stats(x4b)$out))
check("v3 tukey method still matches boxplot.stats() on x4b",
      identical(remove_outliers(x4b, method = "tukey")$outliers, boxplot.stats(x4b)$out))

# ---- Test 5: edge cases ------------------------------------------------------
header("Test 5: edge cases")
r5a <- remove_outliers(c(5, 5, 5, 5))                       # constant -> IQR 0
cat("constant vector       :", r5a$summary, "\n")
check("constant vector: nothing removed", length(r5a$outliers) == 0)

r5b <- suppressWarnings(remove_outliers(c(NA, NA, NA)))     # all NA
cat("all-NA vector         :", r5b$summary, "\n")
check("all-NA vector: returns empty clean, n_na = 3", length(r5b$clean) == 0 && r5b$n_na == 3)

r5c <- suppressWarnings(remove_outliers(numeric(0)))        # empty
cat("empty vector          :", r5c$summary, "\n")
check("empty vector: no error", length(r5c$clean) == 0)

r5d <- remove_outliers(c(-100, 1, 2, 3, 4, 5))              # negative outlier
cat("negative outlier      :", r5d$summary, "-> removed", r5d$outliers, "\n")
check("negative outlier -100 removed", identical(r5d$outliers, -100))

r5e <- remove_outliers(x1, k = 3)                           # extreme rule
cat("k = 3 on sample       :", r5e$summary, "\n")
check("k = 3 still removes 999 (fence 55)", identical(r5e$outliers, 999))

e1 <- tryCatch(remove_outliers(c("a", "b")), error = conditionMessage)
e2 <- tryCatch(remove_outliers(x1, k = -1),  error = conditionMessage)
e3 <- tryCatch(remove_outliers_v1(x1, k = -1)$outliers, error = conditionMessage)
cat("text input            : ERROR ->", e1, "\n")
cat("k = -1 (v3)           : ERROR ->", e2, "\n")
cat("k = -1 (v1)           : silently returns outliers =", e3,
    "(every value flagged - v1 has no k check)\n")
check("text input rejected",  grepl("numeric", e1))
check("negative k rejected",  grepl("non-negative", e2))

# ---- Test 6: built-in iris dataset -------------------------------------------
header("Test 6: iris$Sepal.Width (built-in dataset)")
r6 <- remove_outliers(iris$Sepal.Width, method = "tukey")
cat(r6$summary, "\n")
cat("outliers:", r6$outliers, " at rows", r6$index, "\n")
check("iris Sepal.Width outliers == boxplot.stats()",
      identical(r6$outliers, boxplot.stats(iris$Sepal.Width)$out))
check("clean + outliers = 150 rows", length(r6$clean) + length(r6$outliers) == 150)

# ---- Summary -----------------------------------------------------------------
header(sprintf("RESULT: %d passed, %d failed", n_pass, n_fail))
