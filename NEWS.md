# airportr 0.3.0

Many thanks to Mark Colley ([@M-Colley](https://github.com/M-Colley)), who found
and fixed most of the issues in this release.

## Changes that can affect your results

* The `airports` data is now based on [OurAirports](https://ourairports.com/data/),
  which is updated every day. OpenFlights, the previous source, takes its airports from
  there as well, but last updated them in 2019. The data has 8136 airports
  (builds on work by @M-Colley, #26; #9):
    - All airports with scheduled flights and a code are included, such as Berlin
      Brandenburg (BER) and Western Sydney (WSI).
    - About a quarter of the airport names changed, and airports that moved have their
      new location, such as Qingdao (TAO).
    - Former codes and names still work: `airport_lookup("KIV")` finds Chisinau, now RMO.
      If another airport has the code today, you get that airport. For example, AAP was
      a field in Houston and is now in Samarinda, Indonesia.
    - Twenty cities have their current or corrected name, such as Chennai (was Madras)
      and Milan for Malpensa (was Milano).
* The previous data is still available. `options(airportr.data = "2019")` makes all
  functions use it, and code that uses the `airports` table directly can use
  `airports_2019` instead. Codes and names that changed are no longer in `airports`, so
  filters and joins on them can miss rows.
* A message appears when the package is attached, and when a result differs from the
  previous data. Set `options(airportr.data = "current")` to turn them off.
* `airports_near_airport()` and `airports_around()` now return only the airports
  within the requested radius. They used to search a latitude and longitude box,
  which included airports outside the radius and missed airports on the other side
  of the 180th meridian. The same call can now return fewer airports
  (@M-Colley, #16).
* `airport_detail()`, `airport_location()`, `city_airports()` and
  `airport_distance()` now give an error if an argument has more than one value. They
  used to recycle the values and silently return incomplete results.
* Lookup functions and `airport_distance()` no longer accept `"\\N"`, the marker for
  a missing code in the airports data, as a code. It used to match every airport
  without a code.
* `airport_lookup()` returns `NA` if an airport has no IATA or ICAO code. It used to
  return the text `"\\N"`. The code columns of the `airports` data still use `"\\N"`.
* The `UTC` and `DST` columns of `airports` follow the current rules of the time zone
  in `Timezone`. This changes the offset of almost 500 airports, for example from -8 to -7
  for Vancouver, which stays on UTC-7 all year since 2026. `UTC` is the offset without
  daylight saving time, as of this release. Use `Timezone` for the offset at a given
  time (@M-Colley, #25).
* `UTC` is numeric again, as in 0.1.3. It was text since the data update in 0.2.0
  (@M-Colley, #22).
* `airports_near_airport()` and `airports_around()` give an error for a negative or
  missing distance. They used to return no airports (@M-Colley, #28).
* Suggestions for misspelled names and cities are now part of the warning, limited to
  the five closest. They used to be printed separately, so `suppressWarnings()` did
  not hide them.

## Improvements

* `airport_lookup()` accepts a vector, such as a column of a data frame. Values
  without a match give `NA` and one warning that lists them. A single code without a
  match is still an error (@M-Colley, #24; #5).
* Lookup and distance functions accept codes in lowercase, such as
  `airport_lookup("yvr")`.
* `city_airports()` accepts `"UK"` for the United Kingdom, in addition to the ISO code
  `"GB"` (@M-Colley, #27; #1).
* Every airport now has a time zone, an offset and a daylight saving code. They were
  missing or unknown for many airports (@M-Colley, #25).
* Missing or empty input gives an error that names the argument. The input type is also
  detected for factors and for names in capitals (@M-Colley, #28).

## Bug fixes

* All functions work again when the package is not attached, for example as
  `airportr::airport_lookup("YVR")` or from another package. The fix in 0.2.2 did
  not solve this. Lookups are also faster because the data is no longer reloaded in
  every call (@M-Colley, #15; reported by @rempsyc, #12).
* Added the missing ISO country codes of 292 airports in Bolivia, Iran, Micronesia,
  Namibia, the Netherlands, North Korea, Turkey and Venezuela, so that calls such as
  `city_airports("Amsterdam", "NL")` work (@M-Colley, #17).
* `city_airports()` finds airports when a country code covers several country names
  in the data, such as `"MM"` for Burma and Myanmar (@M-Colley, #18).
* `city_airports()` accepts country names with parentheses, such as
  `"Congo (Kinshasa)"` (@M-Colley, #19).
* `airports_near_airport()` gives a clear error if several airports share the name
  (@M-Colley, #16).
* Corrected the country, and often the city, of 45 airports that had those of another
  airport, such as Oceanside in California (OCN), which was in Australia
  (@M-Colley, #25).
* Corrected the names of 40 cities that were in capitals or had stray characters, and
  the name, city and location of Cape Town Waterfront Heliport (@M-Colley, #22).
* Removed a duplicate entry for Illertissen, Germany, that was placed near the North
  Pole (@M-Colley, #25).
* Corrected the city of Patna airport (PAT), which was "Patina" (@M-Colley, #14).

## Documentation

* Corrected the descriptions of the country code columns in `?airports`.
* The documentation now explains how the search radius is measured, which country
  names and codes `city_airports()` accepts, and how to look up several codes.

# airportr 0.2.2

## Bug Fixes

* **Critical fix**: Restored explicit `data()` calls to fix reverse dependency compatibility
  - Functions called via `::` from other packages were failing with "object 'airports' not found"
  - Affected the 'footprint' package on CRAN
  - All exported functions now explicitly load the airports dataset

# airportr 0.2.1

## Bug Fixes

* Fixed invalid URLs for CRAN submission
  - Updated ODbL license URL (301 redirect fix)
  - Updated OpenFlights data URL (404 fix)

# airportr 0.2.0

## Major Improvements

* Modernized CI/CD infrastructure - replaced Travis CI with GitHub Actions
* Significantly expanded test coverage (3 tests → 59 tests)
* Updated airport data from OpenFlights (as of 2025-11-09)
* Increased minimum R version requirement to R >= 4.0.0
* Updated roxygen2 to 7.3.2

## Code Quality

* Refactored repetitive code patterns into helper functions
* Removed redundant `data()` calls throughout codebase
* Extracted magic numbers into named constants for clarity
* Improved error handling and input validation
* Added comprehensive input validation for coordinate functions

## Infrastructure

* Added GitHub Actions workflows for R-CMD-check, test coverage, and pkgdown deployment
* Moved data preparation script to standard `data-raw/` directory
* Updated package documentation to modern roxygen2 standards
* Fixed author role in DESCRIPTION (added "aut")
* Updated README with new CI badges

# airportr 0.1.4

* Added more new airports
* Added a `pkgdown` documentation website

# airportr 0.1.3

* Added a `NEWS.md` file to track changes to the package.
* Added 514 new airports including 78 in the United States, 61 in China, 37 in Australia, and 34 in Greenland of all places. 
* Added ability to limit airport lookups by any ISO country code in addition to country name. Thanks to @danim25 for the suggestion. 
