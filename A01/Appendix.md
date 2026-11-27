# Appendix - AI Prompts, Key Responses and Verification Log

**Author:** Paramjeet Singh · **Student ID:** 664430351

**Course:** BDA400 - Data Science Tools and Techniques · **Assignment 1:** Markdown Buddy

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> README structure, Markdown/R Markdown formatting and wording suggestions.
> Prompts used: listed in full below. I verified outputs using GitHub's
> Markdown preview, knitting in R 4.6.1, comparison with the tidyverse/dplyr
> README, and an independent base-R cross-check of all totals. All final
> calculations are done by myself. I am responsible for the accuracy and
> originality of this work.

| Item        | Detail                            |
|-------------|-----------------------------------|
| AI tool     | Claude (Anthropic)                |
| Model       | Opus 5.5                          |
| Date used   | 2026-11-27                        |
| Data shared | Synthetic dataset description only - no real or personal data |

---

## Step 1 - Understanding README Structure

### Prompt 1.1 (Seed)

```text
Explain what sections a good GitHub README for an R data analysis project should include.
```

**Key response (summary):** Title and short description, Overview/Purpose,
Installation, Requirements/Dependencies, Usage, Example Code, Data
description, Outputs/Results, Project Structure, Contributing, License,
Contact, Acknowledgements, Badges.

### Prompt 1.2 (Refinement)

```text
Revise the sections list so it's concise and uses Markdown headers and bullet formatting.
```

**Key response (summary):** A shorter outline using `#`/`##` headers with one
bullet per section describing its purpose.

### Prompt 1.3 (Critique / Validation)

```text
Check the Markdown syntax for correctness and readability.
```

**Key response (summary):** Syntax valid; recommended one blank line before
and after every header and list, and consistent use of `-` for bullets.

### Verification check

I compared the AI outline with the README of
[tidyverse/dplyr](https://github.com/tidyverse/dplyr), which uses: Overview,
Installation, Usage (with a code example), Backends, Getting help, and Code of
Conduct. Common ground: **Overview, Installation, Usage/Example**. dplyr does
not use badges-heavy or "Contact" sections, so I dropped those.

### Expected output - final README outline

```markdown
# Project Title
> AI Assistance Declaration

## Table of Contents
## Overview
- Purpose and questions answered
- Key features
## Project Structure
## Requirements
## Installation
## Usage
## Example Code
## Outputs
## Data
## License
## AI Assistance Disclosure
```

---

## Step 2 - AI-Assisted README.md

### Project summary I gave the AI

```text
R project analysing a synthetic retail sales dataset (360 orders, 2025).
Scripts: R/generate_data.R creates data/synthetic_sales.csv with set.seed(400);
R/sales_analysis.R uses dplyr and ggplot2 to summarise revenue by region and
category and plot monthly revenue, writing to output/. Documented in
sales_analysis.Rmd. Dependencies: dplyr, ggplot2, rmarkdown.
```

### Prompt 2.1 (Seed)

```text
Here's a summary of my R project: [summary above]. Generate a professional README.md file using Markdown.
```

**Key response (summary):** A README with title, badges, Overview, Features,
Dependencies (bullet list), Usage, Results (with example revenue figures),
Contributing, and Contact.

### Prompt 2.2 (Refinement)

```text
Add sections for Installation, Example Code, and License. Keep tone concise and professional.
```

**Key response (summary):** Added `git clone` + `install.packages()`
instructions, a `dplyr` example code block and an MIT License section.

### Prompt 2.3 (Critique / Validation)

```text
Review the Markdown for syntax errors and suggest 2 improvements for clarity.
```

**Key response (summary):** No syntax errors, but some code fences had no
language tag. Improvements: (1) add a Table of Contents and project-structure
tree; (2) turn the dependency list into a table with tested versions.

### My edits after review

| # | Change | Reason |
|---|--------|--------|
| 1 | Added Table of Contents and Project Structure tree | AI clarity suggestion 1 |
| 2 | Requirements table with versions checked via `packageVersion()` | AI clarity suggestion 2; versions verified on my machine |
| 3 | Added `r` / `bash` / `text` tags to all code fences | Syntax highlighting on GitHub |
| 4 | Removed badges, Contributing and Contact sections | Not relevant to a single-student course project |
| 5 | Reordered Usage: generate data **before** analysis | Draft order failed on a fresh clone |
| 6 | Deleted the example revenue figures | They were not produced by my code; AI must not compute |
| 7 | Added AI Assistance Declaration (top) and Disclosure (bottom) | Course requirement |

### Verification check

Previewed in GitHub's Markdown preview: headers, tables, nested lists, code
blocks, internal anchor links and the chart image all render correctly.

---

## Step 3 - R Markdown Documentation (`sales_analysis.Rmd`)

### Prompt 3.1 (Seed)

```text
Here's my R script description. Suggest Markdown formatting and code block examples.
```

**Key response (summary):** Use a YAML header with title/author/date, explain
the script in sections, and put each processing step in its own named code
chunk with `echo = TRUE`.

### Prompt 3.2 (Refinement)

```text
Add syntax highlighting and improve section organization (e.g., # Purpose, ## Inputs, ## Outputs).
```

**Key response (summary):** Sections Purpose -> Inputs (data file, columns,
packages) -> Processing Steps -> Outputs -> How to Run; YAML options
`toc: true`, `toc_float: true`, `number_sections: true`, `highlight: tango`;
tables for column descriptions; `knitr::kable()` for result tables.

### Prompt 3.3 (Critique / Validation)

```text
Is the Markdown consistent with RMarkdown best practices?
```

**Key response (summary):** Mostly yes. Recommended: name every chunk, keep a
`setup` chunk with `include=FALSE`, add `fig.cap` to plots, avoid hard-coding
results (use inline `` `r ` `` code), and include `sessionInfo()`.

### My edits after review

| # | Change | Reason |
|---|--------|--------|
| 1 | Removed `here::here()` from the setup chunk | Package not used in the project; `.Rmd` is in the root already |
| 2 | Added a **Verification** section with base-R cross-check and `stopifnot()` | Course verification pattern |
| 3 | Key results written with inline R code | No numbers typed by hand or computed by AI |
| 4 | Added `sessionInfo()` and a How to Run section | Reproducibility |

### Verification check

Knitted the `.Rmd` in R 4.6.1. All chunks ran without errors, headers and
tables rendered, the plot appeared with its caption, and the verification
table showed matching values:

| Check         | Base R     | dplyr      |
|---------------|------------|------------|
| Total orders  | 360        | 360        |
| Total revenue | 213,231.51 | 213,231.51 |

---

## Verification Pattern Summary

| Stage | What I did |
|-------|------------|
| a) Primary calculation | `dplyr` pipeline in `R/sales_analysis.R` |
| b) Independent cross-check | Base-R `sum(units * unit_price)` and `nrow()` in the `.Rmd` |
| c) Self spot-check | Opened `data/synthetic_sales.csv` and recalculated a few rows by hand; previewed every `.md` file and the knitted report |
