## Update - v.0.3.0

This is an update of the version on CRAN, 0.1.3. Versions 0.2.0 to 0.2.2 were not
released on CRAN; their changes are listed below and in NEWS.md.

* Functions work when the package is loaded but not attached. They no longer call
  `data()`. This is how the reverse dependencies call the package.
* `airports_near_airport()` and `airports_around()` return only the airports within
  the requested great circle radius
* Updated the `airports` data from OurAirports, the current source of the airports in
  OpenFlights. Former codes and names still work
* The previous data stays available as `airports_2019` and with an option. A startup
  message and messages from the functions tell users when results differ
* Corrected the `airports` data: missing ISO country codes, wrong countries and cities,
  and missing or outdated time zones and UTC offsets
* Fixed country matching in `city_airports()`
* `airport_lookup()` accepts a vector. The other lookup functions give an error for
  input with more than one value, where they silently returned incomplete results before
* Missing, empty or invalid input gives clearer errors
* `airport_lookup()` returns `NA` for airports without a code, instead of `"\\N"`
* Lookup and distance functions accept lowercase codes

## Test environments

* Local: macOS, R 4.5.0
* GitHub Actions: macOS, Windows and Ubuntu (R-release), Ubuntu (R-devel, R-oldrel-1)
* win-builder: Windows Server 2022, R-devel (2026-12-27 r91164)

## R CMD check results

0 errors | 0 warnings | 1 note

The note appears on win-builder only:

    Possibly misspelled words in DESCRIPTION:
      Haversine, IATA, ICAO, ODC, ODbL, OpenFlights, OurAirports

These words are spelled correctly. They are the name of a formula, airport code
standards, a data license and its publisher, and data sources.

## Reverse dependencies

There are four reverse dependencies: 'carbonr', 'footprint' and 'ssimparser' (Imports)
and 'himach' (Suggests).

We ran R CMD check on all four with airportr 0.1.3 (CRAN) and with this version. The
results are identical, with no new problems:

* carbonr 0.2.7: OK
* footprint 0.2: 1 NOTE about its own DESCRIPTION, also present with 0.1.3
* himach 1.0.1: OK
* ssimparser 0.1.2: OK

We told the maintainers of all four packages about the data change on 2026-12-28, in
their issue trackers:

* carbonr: https://github.com/IDEMSInternational/carbonr/issues/60
* footprint: https://github.com/acircleda/footprint/issues/13
* himach: https://github.com/david6marsh/himach/issues/39
* ssimparser: https://github.com/sthonnard/ssimparser/issues/2

carbonr checks airport codes against its own copy of the previous data, so one of its
functions rejects codes that are new in this version. Its checks do not cover this. We
offered a fix: https://github.com/IDEMSInternational/carbonr/pull/61

---

## Previous versions, not released on CRAN

### v.0.2.2

This is a critical bug fix release addressing a reverse dependency failure:

* Restored explicit `data()` calls in all exported functions
* Fixes "object 'airports' not found" error when functions are called via `::` from other packages
* Resolves CRAN check failures in the 'footprint' package

Previous fixes (0.2.1):
* Fixed ODbL license URL (changed from 1.0/ to 1-0/ to avoid 301 redirect)
* Fixed OpenFlights data URL (changed from data.html to data#airport to fix 404)

### v.0.2.0

This is a major modernization release with significant improvements:

* Modernized CI/CD infrastructure (replaced Travis CI with GitHub Actions)
* Significantly expanded test coverage (3 tests → 84 tests, 92.78% coverage)
* Updated airport data from OpenFlights (as of 2025-11-09)
* Refactored codebase with improved error handling and input validation
* Updated minimum R version requirement to R >= 4.0.0 (breaking change)
* Updated roxygen2 to 7.3.2 and modernized package documentation

---

## Previous releases

### Update - v.0.1.3

* Adds some minor new functionality requested by users
* Updates package data with newer information

