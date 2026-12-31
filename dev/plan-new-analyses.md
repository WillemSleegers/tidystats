# Plan: nlme fix and new analyses

Written 2026-12-31. Do one session per step, in this order. Statuses below come from running the dev scripts with nlme 3.1-171, metafor 5.2.1 and marginaleffects 1.0.0. "Runs" means `tidy_stats()` returned statistics, not that the values are correct.

| Step | Branch (from `master`) | Release |
|---|---|---|
| 1. Fix nlme | `fix-nlme` | 0.7.2, before the CRAN submission (opens 7 January 2027) |
| 2. metafor | `add-metafor` | 0.8 |
| 3. MANOVA | `add-manova` | 0.8 |
| 4. marginaleffects | `add-marginaleffects` | 0.8 |

Don't merge steps 2-4 into `master` until 0.7.2 is on CRAN, tagged, and `master` is at `0.7.2.9000`.

## Rules for every step

- Agree on the output structure (group names, statistic names, symbols) with Willem before writing code. It is hard to change later, because the add-ins look statistics up by it.
- Base R only. Imports are `jsonlite` and `tools`; the analysis package goes in Suggests.
- Use the package's public functions where they exist, not the internals of the object.
- Save what the package prints, so users recognise it.
- Tests compare with the package's own values, not hard-coded numbers, and use `skip_if_not_installed()`. See `tests/testthat/test_lavaan.R`; its helpers may be reusable. Check that parameter tables aren't empty: that is how a silent bug was found in lavaan.
- All files share one namespace, so helper names must be unique. `add_group()` belongs to the lavaan code.
- For counts, use the symbol `n`, `N` or `k`; the add-ins then show them without decimals.
- Done means: `#' @export` and `devtools::document()`, tests, `NEWS.md`, `vignettes/supported-functions.json`, a JSON file in `dev/data/` to try in the Word add-in, and a clean `R CMD check --as-cran`.

## 1. Fix nlme (0.7.2)

`tidy_stats()` is exported for `lme`, `gls`, `nlme` and `anova.lme`, but 26 of the 27 objects in `dev/work-in-progress/dev_nlme.R` fail. `lme()`, `gls()` and `anova()` already failed in 0.6.3; `nlme()` broke in 0.7. There are no tests.

Causes, all in `R/tidy_stats.nlme.r`:

- **anova:** `x$p - value[i]` should be ``x$`p-value`[i]``.
- **lme:** unfinished code under "Random effects - Pairs" (`corr`, `t(combn(...))`, `m <- matrix(...)`), and `corrs` is used without being created. A model with only a random intercept fails at `combn()`.
- **gls:** the correlations are renamed halfway: some lines use `fixed_cors`, others `cors`.
- **nlme:** `colnames(corrs) <- ...` fails when there are no random-effect correlations.
- **To check:** in the loop over correlation pairs, the pair seems to be added after the loop ends, so only the last one would be saved.

`R/globals.r` lists `corrs`, `fixed_cors` and others as global variables, which hides these errors from `R CMD check`. Remove the names that are no longer needed, and check whether the rest hide anything.

Also for 0.7.2:

- `vignettes/supported-functions.json` doesn't list nlme, lavaan, psych or brms.
- Update `NEWS.md` and `cran-comments.md`, then go through the checklist in issue #49.

`nlsList` has no method. Leave it out unless Willem wants it.

## 2. metafor (issue #22)

- Draft: `R/in-progress/tidy_stats.metafor.r` (2,106 lines, 16 methods). Examples: `dev/work-in-progress/dev_metafor.R`.
- 44 of the 58 objects run.
- The 14 failures are all caused by two missing helpers, `df_to_group()` and `ci_df_to_group()`. They are not in this repo's git history, so they have to be written. They affect `rma.mv()`, `confint()`, likelihood ratio tests from `anova()`, and some `robust()` results.
- `rma.glmm(model = "CM.EL")` needs the BiasedUrn package, and the `selmodel_beta` example no longer converges. Neither got as far as tidystats.
- Most of the work is checking the values and names against metafor's printed output, and removing repetition from the draft. Consider doing it in parts: `rma.uni()` first, then the other models, then the tests and diagnostics.

## 3. MANOVA

- No draft. Examples: `dev/work-in-progress/dev_misc.R`.
- Add a method for `summary.manova`, covering the Pillai, Wilks, Hotelling-Lawley and Roy tests.
- A `manova()` object that hasn't been summarised is passed to the `aov` method and fails with an unclear error. Decide whether to summarise it automatically (Pillai is the default) or show a helpful message. The same goes for `manova()` with an `Error()` term.
- The same file has an example of `ppcor::pcor.test()`. I expect it returns a plain data frame, which `tidy_stats()` can't recognise, so `custom_stats()` may be the answer. Not checked: ppcor isn't installed.

## 4. marginaleffects (issue #23)

- Draft: `R/in-progress/tidy_stats.marginaleffects.R` (200 lines). Examples: `dev/work-in-progress/dev_marginaleffects.R`.
- All 19 `predictions()` and `comparisons()` objects tried fail, and there is no method for `slopes()` or `hypotheses()`. Treat the draft as a guide to the intended structure, and rewrite it.
- Known problems: it calls `add_group()`, which is now the lavaan function; it uses tidyr and dplyr; it has a typo (`x$conf.hig`); and the `byfun` argument no longer exists.
- Read the marginaleffects 1.0.0 documentation first, including which columns and attributes can be relied on.
- Large results: issue #23 leans towards also supporting `predictions()` on small data, not only averages. The draft stops when there is one row per observation. Decide this with Willem.

## After these

Issue #38 lists many more functions. Issues #6 (lavaan) and #9 (lme) can probably be closed after 0.7.2.
