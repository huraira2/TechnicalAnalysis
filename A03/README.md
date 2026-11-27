# Assignment 3 - Prompting R Functions with AI

**Author:** Paramjeet Singh · **Student ID:** 664430351

**Task:** Remove outliers from a numeric vector using the 1.5 x IQR rule and report which values were removed.

| File | Description |
|------|-------------|
| `Singh_AI_RFunction_Assignment.R` | Task description, prompt log, AI-generated v1 (line-by-line comments), final v3 and 24 tests |
| `Singh_Test_Output_Log.txt` | Console log of the tests (24 passed, 0 failed) |
| `Singh_Reflection.docx` | Short reflection (Step 2) and 150-200 word final reflection (Step 3) |
| `Singh_Appendix_Prompts.md` | All prompts, key AI responses and version history |
| `Singh_Manual_Check.xlsx` | Manual quartile / fence calculation in Excel (QUARTILE.INC) |

## Run

```r
setwd("path/to/TechnicalAnalysis/A03")
source("Singh_AI_RFunction_Assignment.R")
remove_outliers(c(10, 15, 999, 20, 25))
remove_outliers(iris$Sepal.Width, method = "tukey")
```
