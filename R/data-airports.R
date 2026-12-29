#' Table of airport detail data
#'
#' A dataset containing names, codes, locations, altitude, and timezones for airports. It has most airports with an
#' ICAO code and all airports with scheduled flights, as of December 2026. Airports that closed stay in the data, so
#' that their codes still work.
#'
#' Lookup functions also accept former codes and names of the airports in the data. For example, \code{"KIV"} finds
#' Chisinau, whose code is now \code{"RMO"}. If another airport has the code today, they return that airport.
#'
#' The data changed in version 0.3.0. The previous data is available as \code{\link{airports_2019}}.
#'
#' @format A data frame with 8136 rows and 17 variables:
#' \describe{
#'   \item{OpenFlights ID}{OpenFlights database ID. \code{NA} for airports that are not in OpenFlights}
#'   \item{Name}{Airport name, sometimes contains name of the city}
#'   \item{City}{Name of city served by airport. \code{NA} if unknown}
#'   \item{IATA}{3-letter IATA code. \code{"\\\\N"} if the airport has none}
#'   \item{ICAO}{4-letter ICAO code. \code{"\\\\N"} if missing}
#'   \item{Country}{Country name as used by OpenFlights. Note that country names may not be ISO 3166-1 standard.}
#'   \item{Country Code}{ISO 3166-1 numeric country code}
#'   \item{Country Code (Alpha-2)}{ISO 3166-1 alpha-2 country code. Namibia is the string \code{"NA"}, not a missing value}
#'   \item{Country Code (Alpha-3)}{ISO 3166-1 alpha-3 country code}
#'   \item{Latitude}{Latitude in decimal degrees}
#'   \item{Longitude}{Longitude in decimal degrees}
#'   \item{Altitude}{Altitude in feet. \code{NA} if unknown}
#'   \item{UTC}{Hours offset from UTC without daylight saving time, as a number. Derived from \code{Timezone}
#'   with the tz database (version 2026f), so later rule changes are missing. For the offset at a given time, use
#'   \code{Timezone}}
#'   \item{DST}{Daylight savings time in the coming year. One of E (Europe), A (US/Canada), S (South America), O
#'   (Australia), Z (New Zealand) or N (None)}
#'   \item{Timezone}{Timezone in Olson format, as in \code{\link{OlsonNames}}}
#'   \item{Type}{Type of airport}
#'   \item{Source}{Source of the name and location, OurAirports for all but four airports}
#' }
#' @source Names, codes and locations are from OurAirports, \url{https://ourairports.com/data/} (public domain).
#'   Cities, countries and the airports without a record there are from OpenFlights,
#'   \url{https://openflights.org/data#airport}, with corrections. Missing and outdated time zones are from the
#'   Timezone Boundary Builder, \url{https://github.com/evansiroky/timezone-boundary-builder}
"airports"

#' Previous airports data
#'
#' The airports data that the package used before version 0.3.0, for workflows that rely on it. It is from OpenFlights,
#' which last updated its airports in 2019, with the corrections made up to airportr 0.3.0. It has the same columns as
#' \code{\link{airports}}.
#'
#' All functions use the current data, \code{\link{airports}}, by default. To use the previous data, set the option
#' \code{airportr.data} at the start of a script:
#'
#' \preformatted{options(airportr.data = "2019")}
#'
#' The option applies to the functions only. Code that uses \code{airports} directly has to use \code{airports_2019}
#' instead.
#'
#' Without the option, functions give a message when a result differs from the previous data, once per session for each
#' input. To use the current data without these messages, set \code{options(airportr.data = "current")}.
#'
#' @format A data frame with 7697 rows and the 17 variables described in \code{\link{airports}}
#' @source OpenFlights, \url{https://openflights.org/data#airport}, with corrections. Missing and outdated time zones
#'   are from the Timezone Boundary Builder, \url{https://github.com/evansiroky/timezone-boundary-builder}
#' @examples
#' # A code that now belongs to another airport
#' airports_2019[airports_2019$IATA == "AAP", c("Name", "City", "Country")]
#' airports[airports$IATA == "AAP", c("Name", "City", "Country")]
"airports_2019"
