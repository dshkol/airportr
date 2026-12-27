## Fetch and prepare airport data from OpenFlights database
## This script should be run periodically to update airport data
## Last updated: 2025-11-09

library(dplyr)
library(readr)

airport_cols <- c("OpenFlights ID",
                  "Name",
                  "City",
                  "Country",
                  "IATA",
                  "ICAO",
                  "Latitude",
                  "Longitude",
                  "Altitude",
                  "UTC",
                  "DST",
                  "Timezone",
                  "Type",
                  "Source")

# Fetch airport data from OpenFlights
message("Fetching airport data from OpenFlights...")
airports <- tryCatch(
  readr::read_csv(
    "https://raw.githubusercontent.com/jpatokal/openflights/master/data/airports.dat",
    col_names = airport_cols,
    show_col_types = FALSE
  ),
  error = function(e) {
    stop("Failed to fetch airport data: ", e$message)
  }
)

# Fetch ISO country codes
message("Fetching ISO country codes...")
iso2 <- tryCatch(
  readr::read_csv(
    "https://raw.githubusercontent.com/lukes/ISO-3166-Countries-with-Regional-Codes/master/slim-2/slim-2.csv",
    na = "",  # "NA" is the alpha-2 code of Namibia
    show_col_types = FALSE
  ) %>%
    select(country = name, alpha2 = `alpha-2`, country_code = `country-code`),
  error = function(e) {
    stop("Failed to fetch ISO-2 codes: ", e$message)
  }
)

iso3 <- tryCatch(
  readr::read_csv(
    "https://raw.githubusercontent.com/lukes/ISO-3166-Countries-with-Regional-Codes/master/slim-3/slim-3.csv",
    show_col_types = FALSE
  ) %>%
    select(country = name, alpha3 = `alpha-3`),
  error = function(e) {
    stop("Failed to fetch ISO-3 codes: ", e$message)
  }
)

iso_codes <- full_join(iso2, iso3, by = "country") %>% select(country, country_code, alpha2, alpha3)

# Correct cells that are wrong or malformed in OpenFlights
is_upper <- function(x) !is.na(x) & grepl("[A-Z]{2}", x) & x == toupper(x)
title_case <- function(x) {
  x <- tools::toTitleCase(tolower(x))
  x <- gsub("D'oeste", "D'Oeste", x, fixed = TRUE)
  gsub(" Do ", " do ", x, fixed = TRUE)
}

airports <- airports %>%
  mutate(
    # Apostrophes are written as \\' in some city names
    City = gsub("\\'", "'", City, fixed = TRUE),
    City = if_else(is_upper(City), title_case(City), City),
    City = if_else(IATA == "PAT" & City == "Patina", "Patna", City),
    # Offsets of three airports are written as hours and minutes
    UTC = case_when(
      UTC == "4.3" ~ "4.5",
      UTC == "5.3" ~ "5.5",
      UTC == "5.45" ~ "5.75",
      TRUE ~ UTC
    ),
    # Offsets are numbers, "\\N" marks a missing one
    UTC = as.numeric(na_if(UTC, "\\N"))
  )

# Corrections of single airports by ICAO code, an empty cell means no change
corrections <- readr::read_csv("data-raw/corrections.csv", col_types = "ccccdd")
rows <- match(corrections$ICAO, airports$ICAO)
stopifnot(!anyNA(rows))
for (column in setdiff(names(corrections), "ICAO")) {
  value <- corrections[[column]]
  airports[[column]][rows[!is.na(value)]] <- value[!is.na(value)]
}

airports <- left_join(
  airports %>%
    mutate(
      Country2 = Country,
      Country = case_when(
        Country == "Cote d'Ivoire" ~ "Côte d'Ivoire",
        Country == "United Kingdom" ~ "United Kingdom of Great Britain and Northern Ireland" ,
        Country == "Congo (Brazzaville)" ~ "Congo",
        Country == "Congo (Kinshasa)" ~ "Congo, Democratic Republic of the",
        Country == "Swaziland" ~ "Eswatini" ,
        Country == "Reunion" ~ "Réunion",
        Country == "Cape Verde" ~ "Cabo Verde",
        Country == "Tanzania" ~ "Tanzania, United Republic of" ,
        Country == "Czech Republic" ~ "Czechia",
        Country == "Moldova" ~ "Moldova, Republic of",
        Country == "Macedonia" ~ "North Macedonia",
        Country == "Iran" ~ "Iran, Islamic Republic of",
        Country == "West Bank" ~ "Palestine, State of" ,
        Country == "Syria" ~ "Syrian Arab Republic",
        Country == "Midway Islands" ~ "United States Minor Outlying Islands",
        Country == "Wake Island" ~ "United States Minor Outlying Islands",
        Country == "Johnston Atoll" ~ "United States Minor Outlying Islands",
        Country == "Micronesia" ~ "Micronesia, Federated States of" ,
        Country == "Taiwan" ~ "Taiwan, Province of China" ,
        Country == "South Korea" ~ "Korea, Republic of",
        Country == "Bolivia" ~ "Bolivia, Plurinational State of",
        Country == "Venezuela" ~ "Venezuela, Bolivarian Republic of",
        Country == "Virgin Islands" ~ "Virgin Islands (U.S.)",
        Country == "Netherlands Antilles" &
          City == "Kralendijk" ~ "Bonaire, Sint Eustatius and Saba",
        Country == "Netherlands Antilles" &
          City == "Willemstad" ~ "Curaçao",
        Country == "Netherlands Antilles" &
          City == "Oranjestad" ~ "Bonaire, Sint Eustatius and Saba",
        Country == "Netherlands Antilles" &
          City == "Philipsburg" ~ "Sint Maarten (Dutch part)",
        Country == "Netherlands Antilles" &
          City == "Saba" ~ "Bonaire, Sint Eustatius and Saba",
        Country == "British Virgin Islands" ~ "Virgin Islands (British)" ,
        Country == "Saint Helena" ~ "Saint Helena, Ascension and Tristan da Cunha" ,
        Country == "Russia" ~ "Russian Federation",
        Country == "Laos" ~ "Lao People's Democratic Republic",
        Country == "Macau" ~ "Macao",
        Country == "Vietnam" ~ "Viet Nam",
        Country == "Burma" ~ "Myanmar",
        Country == "Brunei" ~ "Brunei Darussalam",
        Country == "East Timor" ~ "Timor-Leste",
        Country == "North Korea" ~ "Korea, Democratic People's Republic of",
        Country == "United States" ~ "United States of America",
        Country == "Palestine" ~ "Palestine, State of",
        Country == "Svalbard" ~ "Svalbard and Jan Mayen",
        Country == "Falkland Islands" ~ "Falkland Islands (Malvinas)",
        Country == "Netherlands" ~ "Netherlands, Kingdom of the",
        Country == "Turkey" ~ "Türkiye",
        TRUE ~ Country
      )
    ),
  iso_codes,
  by = c("Country" = "country")
) %>%
  select(
    `OpenFlights ID`,
    Name,
    City,
    IATA,
    ICAO,
    Country = Country2,
    `Country Code` = country_code,
    `Country Code (Alpha-2)` = alpha2,
    `Country Code (Alpha-3)` = alpha3,
    Latitude,
    Longitude,
    Altitude,
    UTC,
    DST,
    Timezone,
    Type,
    Source
  )

# The ISO table renames countries from time to time
no_code <- unique(airports$Country[is.na(airports$`Country Code (Alpha-2)`)])
if (length(no_code) > 0) {
  stop("No ISO 3166-1 code found for: ", paste(no_code, collapse = ", "))
}

# Save the processed data
message("Saving airport data to data/airports.rda...")
save(airports, file = "data/airports.rda", compress = "xz")

message("Data update complete!")
message("Total airports: ", nrow(airports))
message("Last updated: ", Sys.Date())
