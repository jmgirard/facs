# Profile

Zotero collection: facs

## Verify

- `Rscript -e 'devtools::document()'` produces no diff; `NAMESPACE`, `man/`, and `data/*.rda` are generated (from roxygen and `data-raw/`) and never hand-edited.
- `Rscript -e 'devtools::test()'` passes.
- `Rscript -e 'devtools::check()'` gives 0 errors and 0 warnings, with each NOTE justified.
- `README.md` is knitted from `README.Rmd` with `Rscript -e 'devtools::build_readme()'` when the two are out of sync.
- New top-level files have an `.Rbuildignore` entry.

## Changelog

`NEWS.md`: each user-visible change adds a bullet under the development-version heading at the top, and `usethis::use_news_md()` creates the file for the first entry.

## Release

- Choose the version bump from `NEWS.md` and retitle its development heading to that version.
- Run `devtools::document()`, `devtools::test()`, `devtools::check()`, `devtools::build_readme()`, and `urlchecker::url_check()` clean.
- Run `devtools::check_win_devel()` and record its result in `cran-comments.md` in its short conventional form.
- Bump `Version:` in `DESCRIPTION`.
- Hand off to the user, who runs `devtools::submit_cran()`, confirms the CRAN email, then runs `usethis::use_github_release()` and `usethis::use_dev_version()`.
