#' Calculate great circle distance between two airports
#'
#' A function that calculates distances between pairs of airport codes. Distances are calculated using the Haversine formula which assumes a spherical earth. Distances are returned in kilometres.
#'
#' @param airport1 Takes a three-letter IATA code corresponding to an airport. Case insensitive
#' @param airport2 As above
#' @return The great circle distance in kilometres between the two airports
#'
#' @export
#'
#' @examples
#' airport_distance("YVR","YYZ")
airport_distance <- function(airport1, airport2) {
  # Distance is calculated using the Haversine formula to calculate great circle
  # distances between points based off of the description detailed at
  # http://www.movable-type.co.uk/scripts/latlong.html
  #
  # The Haversine formula is reasonably accurate for great circle distances but does
  # not account for Earth's ellipsoidal nature, and can result in errors of around 0.3%.
  #
  # Use at your own risk and not for anything important.
  #
  # For a more robust implementation of distances between coordinates, consider the
  # Vincenty Ellipsoid methods, which are found in the geosphere package

  check_single_input(airport1, "airport1")
  check_single_input(airport2, "airport2")

  # Load airports data
  airports <- airportr::airports

  # Find airports by IATA code
  match1 <- airports %>% dplyr::filter(IATA == toupper(airport1))
  match2 <- airports %>% dplyr::filter(IATA == toupper(airport2))

  if(nrow(match1) == 0 || nrow(match2) == 0) {
    stop("One or more supplied IATA codes are invalid", call. = FALSE)
  }

  haversine_km(match1$Latitude, match1$Longitude, match2$Latitude, match2$Longitude)
}

#' Lookup airports nearby other airports
#'
#' A function that returns details of airports within a user-specified distance of a given airport. Distances are great circle distances, calculated the same way as in \code{\link{airport_distance}}. The result includes the input airport itself.
#'
#' @param input An airport name, IATA code, or ICAO code. Codes are case insensitive. Input type will be guessed. If
#' several airports share a name, use a code instead
#' @param distance Search radius in kilometres
#' @param passengers If \code{TRUE}, add the columns \code{Passengers} and \code{Passengers Year} from
#' \code{\link{airport_passengers}} and sort the airports by passenger number, largest first
#' @return A tibble of airports that fall within the specified range of input airport
#'
#' @export
#'
#' @examples
#' airports_near_airport("YVR")
#'
#' # Or with a user specified distance in kilometres
#' airports_near_airport("YVR", distance = 200)
#'
#' # The airport with the most passengers comes first
#' airports_near_airport("YVR", passengers = TRUE)
airports_near_airport <- function(input, distance = 100, passengers = FALSE) {
  # Load airports data
  airports <- airportr::airports

  check_single_number(distance, "distance", min = 0)

  # Get airport details
  match <- airportr::airport_detail(input)

  if(is.null(match) || nrow(match) == 0) {
    stop("Unable to find airport details for input", call. = FALSE)
  }

  if(nrow(match) > 1) {
    stop("Several airports have this name. Use an IATA or ICAO code.", call. = FALSE)
  }

  # Keep airports within the great circle distance
  matches <- airports %>%
    dplyr::filter(
      dplyr::between(haversine_km(match$Latitude, match$Longitude, Latitude, Longitude), 0, distance)
    )

  if(passengers) {
    matches <- add_passengers(matches)
  }

  return(matches)
}

#' Lookup airports near specified coordinates
#'
#' A function that returns details of all airports within a user-specified distance of an input coordinate location. Takes as input a latitude and longitude argument. Distances are great circle distances, calculated the same way as in \code{\link{airport_distance}}.
#'
#' @param lat Latitude in decimal degrees
#' @param lon Longitude in decimal degrees
#' @param distance Search radius in kilometres
#' @param passengers If \code{TRUE}, add the columns \code{Passengers} and \code{Passengers Year} from
#' \code{\link{airport_passengers}} and sort the airports by passenger number, largest first
#' @return A tibble of airports that fall within the specified range of specified location
#'
#' @export
#'
#' @examples
#' airports_around(49.2, -123)
#'
#' # Or with a user specified distance in kilometres
#' airports_around(49.2, -123, distance = 200)
#'
#' # The airport with the most passengers within 50 km of Los Angeles
#' airports_around(34.05, -118.24, distance = 50, passengers = TRUE)$Name[1]
airports_around <- function(lat, lon, distance = 100, passengers = FALSE) {
  # Load airports data
  airports <- airportr::airports

  # Validate input coordinates
  if(!is.numeric(lat) || !is.numeric(lon)) {
    stop("Latitude and longitude must be numeric values", call. = FALSE)
  }
  check_single_number(lat, "lat")
  check_single_number(lon, "lon")
  check_single_number(distance, "distance", min = 0)

  if(lat < -90 || lat > 90) {
    stop("Latitude must be between -90 and 90 degrees", call. = FALSE)
  }

  if(lon < -180 || lon > 180) {
    stop("Longitude must be between -180 and 180 degrees", call. = FALSE)
  }

  # Keep airports within the great circle distance
  matches <- airports %>%
    dplyr::filter(dplyr::between(haversine_km(lat, lon, Latitude, Longitude), 0, distance))

  if(passengers) {
    matches <- add_passengers(matches)
  }

  return(matches)
}
