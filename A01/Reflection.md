# Reflection - Markdown Buddy (BDA400 Assignment 1)

**Author:** Paramjeet Singh · **Student ID:** 664430351

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> drafting help on structure and wording. Prompts used: see `Appendix.md`.
> I verified outputs by previewing every Markdown file, knitting the `.Rmd`
> and cross-checking results in base R. All final calculations are done by
> myself. I am responsible for the accuracy and originality of this work.

---

## Question 1 - How did the AI tool help you create and format your documentation?

The AI was most useful at the **start** of each step, when I was facing a
blank page. The seed prompt about README sections gave me a checklist
(Overview, Installation, Usage, Example Code, License) in seconds, and the
refinement prompts turned that checklist into clean Markdown headers and
bullet lists. For the `.Rmd` file, it suggested the `# Purpose`, `## Inputs`,
`## Outputs` layout, using tables to describe the input columns, and adding
`toc`, `number_sections` and a `highlight` theme to the YAML header. These are
small details I might have skipped, and they make the knitted report much
easier to navigate.

It also worked well as a **reviewer**. The critique prompts ("check the
Markdown syntax", "suggest 2 improvements for clarity") pointed out missing
language tags on code fences and suggested a table of contents and a
requirements table, which I then added.

## Question 2 - What limitations or errors did you find in the AI output, and how did you verify and fix them?

The AI draft was a good starting point but could not be used as-is:

- **Generic or unnecessary content.** It added a "Contributing" section and
  status badges that do not make sense for a single-student course project,
  so I removed them.
- **Wrong order of steps.** The first Usage section ran the analysis before
  the data-generation script, which would fail on a fresh clone. I only
  noticed this by actually running the scripts from an empty folder.
- **Made-up numbers.** The draft included example revenue figures that were
  not produced by my data. Following the rule that the AI must not compute, I
  deleted every hard-coded number. All results in the `.Rmd` are now
  calculated with inline R code.
- **Package assumptions.** One suggestion used `here::here()` for paths, but
  that package is not part of my project, so I simplified it to work from the
  project root.

**How I verified:**

1. *Primary calculation* - the `dplyr` pipeline in `sales_analysis.R`.
2. *Independent cross-check* - a separate base-R calculation
   (`sum(units * unit_price)` and `nrow()`) in the Verification section of
   the `.Rmd`; a `stopifnot()` makes knitting fail if the two disagree. Both
   gave 360 orders and the same total revenue.
3. *Self spot-check* - I opened the CSV and checked a few rows by hand, then
   previewed `README.md` on GitHub and knitted the `.Rmd` to confirm headers,
   tables, lists and code blocks render correctly.

## Question 3 - What did you learn about using AI ethically and responsibly in documentation work?

I learned that AI is a **design assistant, not an author**. It is fast at
structure and wording, but it does not know my data, my folder layout or my
course rules, and it will confidently write things that are wrong. If I had
copied the draft directly, my README would have had broken instructions and
numbers that did not come from my analysis.

Being responsible meant three things for me:

- **Transparency** - I disclosed the tool, model, date and every prompt (in
  the README disclosure section and the full log in `Appendix.md`), and I
  listed exactly what I changed.
- **Verification** - every claim in the documentation was checked against the
  real output of my code, and every number is produced by R, not by the AI.
- **Privacy** - I only used a synthetic dataset and did not paste any real or
  personal data into the AI tool.

In future projects I will keep this workflow: use AI to get a first draft
quickly, then treat that draft like a teammate's pull request that must be
reviewed, tested and corrected before it is accepted.
