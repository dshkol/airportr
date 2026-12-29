utils::globalVariables(c("IATA","ICAO","Name","Latitude","Longitude","City","Country","Country Code", "Country Code (Alpha-2)", "Country Code (Alpha-3)"))

# Constants for code matching
IATA_CODE_LENGTH <- 3
ICAO_CODE_LENGTH <- 4
FUZZY_MATCH_DISTANCE <- 0.15
MAX_SUGGESTIONS <- 5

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

# Helper function to return NA for missing codes
missing_code_to_na <- function(x) {
  x[x %in% MISSING_CODE] <- NA_character_
  x
}

# Helper function to replace codes and names that changed, such as KIV of Chisinau, now RMO
# former is a data frame in R/sysdata.rda, see data-raw/data_read.R
current_value <- function(x, type) {
  if (use_2019_data()) {
    return(x) # has the former codes and names itself
  }
  former <- former[former$type == type, ]
  changed <- match(x, former$old)
  ifelse(is.na(changed), x, former$new[changed])
}

# Helper function to reject input that would match the wrong rows
check_single_input <- function(x, arg) {
  if (length(x) != 1) {
    stop("`", arg, "` must be a single value. To look up several values, use vapply() or lapply(). See ?airport_lookup for an example.", call. = FALSE)
  }
  if (toupper(x) %in% MISSING_CODE) {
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
  airports <- get_airports()

  input <- as.character(input) # nchar() rejects factors
  input_length <- nchar(input)
  is_uppercase <- input == toupper(input)
  # Codes can be in either case. Mixed case such as "Lima" is more likely a name
  is_code_case <- is_uppercase || input == tolower(input)

  if (input_length == IATA_CODE_LENGTH && is_code_case) {
    if (current_value(toupper(input), "IATA") %in% airports$IATA) {
      return("IATA")
    } else {
      stop("Invalid IATA code", call. = FALSE)
    }
  }

  if (input_length == ICAO_CODE_LENGTH && is_code_case) {
    if (current_value(toupper(input), "ICAO") %in% airports$ICAO) {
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

# Helper function to find the closest matches, best first
find_similar <- function(input, values) {
  similar <- unique(agrep(input, values,
                          ignore.case = TRUE,
                          max.distance = FUZZY_MATCH_DISTANCE,
                          value = TRUE))
  # Rank by the best matching part of each value, then by the whole value
  part <- drop(utils::adist(input, similar, partial = TRUE, ignore.case = TRUE))
  whole <- drop(utils::adist(input, similar, ignore.case = TRUE))
  utils::head(similar[order(part, whole)], MAX_SUGGESTIONS)
}

# Helper function to warn with suggestions in the message
warn_similar <- function(what, similar) {
  warning("No exact matches but some ", what, " in the database include:\n",
          paste0("  ", similar, collapse = "\n"),
          call. = FALSE, immediate. = TRUE)
}

# Helper function to find the airports that match a code or name
# Returns NULL with a warning if no airport has the name
find_airport <- function(input, input_type) {
  airports <- get_airports()

  if (input_type != "name") {
    input <- toupper(input)
  }
  input <- current_value(as.character(input), input_type)

  column <- c(IATA = "IATA", ICAO = "ICAO", name = "Name")[[input_type]]
  match <- airports %>% dplyr::filter(airports[[column]] == input)
  if (nrow(match) > 0) {
    return(match)
  }

  if (input_type != "name") {
    stop("Unable to find matching ", input_type, " code.", call. = FALSE)
  }

  similar <- find_similar(input, airports$Name)
  if (length(similar) > 0) {
    warn_similar("similar names", similar)
  } else {
    warning("Unable to find matching name in database.", call. = FALSE, immediate. = TRUE)
  }
  NULL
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
