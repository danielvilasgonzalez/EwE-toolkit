# Contributing to EwE-toolkit

Thanks for helping. These rules keep the tools working for every user, on macOS, Windows and Linux, and keep the results traceable.

## Before you change code

- Work on a branch, not on `main`; open a pull request when it works.
- Read the folder's README and keep its conventions. Do not rewrite code that works; change what the task needs.
- Put a function used by more than one script or tool in a shared library (`WMed-EwEbuilder/lib_*.R`, `shared/`) instead of copying it.

## Code

- Paths: never write a user name or an absolute path. Folders are found by `WMed-EwEbuilder/wmed_paths.R`; settings that differ by computer go in `config.local.R` (git-ignored; template `config.R.example`).
- Credentials: never in code, logs or settings files. API keys come from the environment (`~/.Renviron`) or are typed in the app and kept in memory.
- Non-ASCII characters in R source as `\u` escapes (Windows reads source files in another encoding).
- CSV files written for users: separator `;`, decimal `,`.
- Each script starts with its header (`## Created by: Daniel Vilas`, what it does, what it reads and writes). Comments say what the code does and why; no names or dates of people in comments.
- Check inputs and stop with a message that says what is wrong and how to fix it. Every assumption or fallback is written to a `_REVIEW.csv` table, not only printed.
- Internal data (for example the group's diet database) never goes into the repository or any shareable output. Tests use invented data.

## Figures

- White background, text readable at the final size, maps without blank margins (`expand = FALSE`), colour scales that work in greyscale and for colour-blind readers.
- Observations, estimates and projections look different; say what any band or error bar is.
- Every figure is made by code from documented inputs; values are never edited by hand.

## Tests

Run them from the repository folder before every commit:

```r
testthat::test_dir("tests/testthat")
source("WMed-EwEbuilder/check_pipeline.R")   # from WMed-EwEbuilder/: every file parses, sourced scripts exist, no personal paths
```

Add a test with each new function, and one that fails before a bug fix and passes after it. A test checks a result against an independent calculation or a known value, not only that the code runs.

## Commits

One topic per commit, with a message that says what changed and why (for example "DietMiner: skip papers already in the diet database"). Never commit outputs, data, keys or `config.local.R`.
