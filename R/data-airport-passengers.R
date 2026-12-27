#' Annual passenger numbers of airports
#'
#' The number of passengers in the latest year for which Wikidata has a value, from 2015 on. Use the \code{passengers} argument of \code{\link{city_airports}}, \code{\link{airports_near_airport}} and \code{\link{airports_around}} to add these numbers to a result.
#'
#' The years differ between airports. Numbers from 2020 and 2021 are low because of the COVID-19 pandemic. An airport without a row has no number in Wikidata, which is common for small airports.
#'
#' @format A data frame with 4036 rows and 3 variables:
#' \describe{
#'   \item{IATA}{3-letter IATA code}
#'   \item{Passengers}{Number of passengers in that year}
#'   \item{Year}{Year of the number}
#' }
#' @source Property "patronage" (P3872) in Wikidata, \url{https://www.wikidata.org/wiki/Property:P3872}, public domain (CC0). Retrieved on 2026-12-26.
"airport_passengers"
