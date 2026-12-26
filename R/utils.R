utils::globalVariables(c("IATA","ICAO","Name","Latitude","Longitude","City","Country","Country Code", "Country Code (Alpha-2)", "Country Code (Alpha-3)"))

# Constants for code matching
IATA_CODE_LENGTH <- 3
ICAO_CODE_LENGTH <- 4
FUZZY_MATCH_DISTANCE <- 0.15

# Constants for distance calculations
# Earth radius in kilometres (spherical approximation)
EARTH_RADIUS_KM <- 6373
# Degrees to radians conversion factor
DEG_TO_RAD <- pi / 180

# Great circle distance in kilometres (Haversine formula), coordinates in degrees
haversine_km <- function(lat1, lon1, lat2, lon2) {
  lat1 <- lat1 * DEG_TO_RAD
  lat2 <- lat2 * DEG_TO_RAD
  dlat <- lat2 - lat1
  dlon <- (lon2 - lon1) * DEG_TO_RAD
  # Rounding can give values just above 1 for antipodes
  a <- pmin(1, sin(dlat / 2)^2 + cos(lat1) * cos(lat2) * sin(dlon / 2)^2)
  2 * EARTH_RADIUS_KM * atan2(sqrt(a), sqrt(1 - a))
}

# Marker that OpenFlights uses for a missing code
MISSING_CODE <- "\\N"

# Helper function to reject input that would match the wrong rows
check_single_input <- function(x, arg) {
  if (length(x) != 1) {
    stop("`", arg, "` must be a single value. To look up several values, use vapply() or lapply(). See ?airport_lookup for an example.", call. = FALSE)
  }
  if (x %in% MISSING_CODE) {
    stop("`", arg, "` is \"\\\\N\", which marks a missing code in the airports data.", call. = FALSE)
  }
  if (is.na(x) || !nzchar(as.character(x))) {
    stop("`", arg, "` is missing or empty.", call. = FALSE)
  }
}

# Helper function to reject numbers that would give an unclear error or an empty result
check_single_number <- function(x, arg, min = -Inf) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < min) {
    stop("`", arg, "` must be a single number", if (min == 0) " of 0 or more", ".", call. = FALSE)
  }
}

# Helper function to detect input type based on format
detect_input_type <- function(input) {
  airports <- airportr::airports

  input <- as.character(input) # nchar() rejects factors
  input_length <- nchar(input)
  is_uppercase <- input == toupper(input)

  if (input_length == IATA_CODE_LENGTH && is_uppercase) {
    if (!is.na(match(input, airports$IATA))) {
      return("IATA")
    } else {
      stop("Invalid IATA code", call. = FALSE)
    }
  }

  if (input_length == ICAO_CODE_LENGTH && is_uppercase) {
    if (!is.na(match(input, airports$ICAO))) {
      return("ICAO")
    } else {
      stop("Invalid ICAO code", call. = FALSE)
    }
  }

  if (input_length > ICAO_CODE_LENGTH) {
    return("name")
  }

  stop("Unable to detect input type. Please specify input_type explicitly.", call. = FALSE)
}

# Helper function to validate input and output types
validate_types <- function(input_type, output_type = NULL) {
  valid_types <- c("IATA", "ICAO", "name", "city")

  if (!input_type %in% valid_types[1:3]) {
    stop("Input type must be one of \"IATA\", \"ICAO\", or \"name\"", call. = FALSE)
  }

  if (!is.null(output_type) && !output_type %in% valid_types) {
    stop("Output type must be one of \"IATA\", \"ICAO\", \"name\", or \"city\"", call. = FALSE)
  }

  if (!is.null(output_type) && input_type == output_type && input_type != "name") {
    stop("Input type matches output type. Nothing to do.", call. = FALSE)
  }
}

# Helper function to find similar matches
find_similar_names <- function(input, max_distance = FUZZY_MATCH_DISTANCE) {
  airports <- airportr::airports

  agrep(input, airports$Name,
        ignore.case = TRUE,
        max.distance = max_distance,
        value = TRUE)
}

# Environment to store package-level data
.airportr_env <- new.env(parent = emptyenv())

# Create country lookup table lazily
get_country_lookup <- function() {
  if (is.null(.airportr_env$country_lookup)) {
    .airportr_env$country_lookup <- airportr::airports %>%
      dplyr::distinct(Country, `Country Code`, `Country Code (Alpha-2)`, `Country Code (Alpha-3)`)
  }
  .airportr_env$country_lookup
}
