# AGENTS.md

Guidance for people and agents who work on airportr. It is a small utility package: keep it
minimal, and do not add features or dependencies without asking the maintainer.

## Constraints

- R >= 4.0.0, so no native pipe `|>` and no `\(x)`. Use `%>%` and `function(x)`.
- dplyr is the only import.
- Other packages call the functions as `airportr::fun()`, without attaching airportr. Use
  `airportr::airports` inside functions, never `data()`.

## Conventions

- Assignment with `<-`, names in snake_case, 2 spaces.
- Errors and warnings with `stop(..., call. = FALSE)` and `warning(..., call. = FALSE)`.
- One bullet in `NEWS.md` for each change that users notice, with the issue or PR number and
  the contributor.

## Commands

- Tests: `Rscript -e 'devtools::test()'`, one file: `devtools::test(filter = "distances")`
- Documentation: `Rscript -e 'devtools::document()'`
- Check: `Rscript -e 'devtools::check()'`
- Website: `Rscript -e 'pkgdown::build_site(preview = FALSE)'`

## Generated files

- `NAMESPACE` and `man/` come from the roxygen comments.
- `docs/` is the website. GitHub Pages serves it from master, so rebuild and commit it when the
  documentation changes. The pkgdown workflow deploys to `gh-pages`, which is not in use.
- `data/airports.rda` and `R/sysdata.rda` come from `data-raw/data_read.R`.

## Data

- To update the airports, run `data-raw/data_read.R` from the package folder and review the changes
  in `data-raw/airports.csv`. Then update the number of rows and the date in `R/data-airports.R`.
- To correct a city or country, edit `data-raw/airports.csv` and run the script. It overwrites names,
  codes, locations and altitudes with those of OurAirports.
- Do not run `data-raw/match_ourairports.R` again. It created `airports.csv` once and would overwrite
  later corrections.
- `airports_2019` is a fixed copy of the previous data. Do not update it.
- Functions get the data from `get_airports()`, which follows the option `airportr.data`.

## Pitfalls

- Locations change only if an airport moved by more than 1 km. himach compares coordinates exactly
  and fails its checks after smaller shifts.
- `"\\N"` marks a missing code. The alpha-2 code of Namibia is the string `"NA"`.
- Test helpers go in `tests/testthat/setup.R`. `devtools::test()` did not find functions in
  `helper.R` (testthat 3.2.3).
- The outputs in `README.md` are not generated. Check them after a data update.
- Before a release, check carbonr, footprint, himach and ssimparser against the new version.
