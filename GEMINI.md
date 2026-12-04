# R Project Working Rules

## Priorities
- Use the Tidyverse ecosystem (dplyr, ggplot2, purrr) for data manipulation.
- Prefer functional programming over explicit loops (use `map` or `lapply`).
- Ensure all data transformations are piped (`%>%` or `|>`) for readability.
- Maintain strict separation between data cleaning, analysis, and visualization scripts.
- Keep the Git history clean: one logical change per commit.

## Pre-Flight Task Requirement
Before modifying any code or running analysis, you MUST define a numbered list of exactly 5 discrete tasks to be completed.
- Tasks must be sequential and specific (e.g., "Update `data_cleaning.R` to handle NA values in column X" rather than "Clean data").
- List the expected output for each task (e.g., "Output: Updated .rds file").
- Wait for confirmation or explicit "Go" before executing Task 1.

## While coding
- Avoid `attach()` or `setwd()`; use the `here` package for all relative paths.
- Use `stop()` or `warning()` for explicit error handling in custom functions.
- Ensure every script is idempotent (running it twice doesn't corrupt data).
- Avoid `library()` calls deep in scripts; consolidate them at the top.

## Verification & Git
- Verify results with `all.equal()` or `stopifnot()` for critical data transformations.
- Run `styler` or `formatR` to ensure consistent indentation.
- Check that no large data files (.csv, .rds) are accidentally staged for commit.
- If adding a new package, update the `renv.lock` file.

## Response
- No fluff. No "Sure, I can help with that."
- State the specific R version and primary packages used.
- Summarize changes in a bulleted list.
- List the specific tests/checks run (e.g., "Ran `testthat` suite: 12 passed").
