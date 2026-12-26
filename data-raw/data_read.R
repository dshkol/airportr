## Fetch and prepare airport data from OpenFlights and OurAirports
## This script should be run periodically to update airport data
## Last updated: 2025-11-09

library(dplyr)
library(readr)
library(sf)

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
    City = if_else(IATA == "PAT" & City == "Patina", "Patna", City)
  )

# Drop a leftover of a merge in OpenFlights, "[Duplicate] Illertissen see EDMI"
airports <- airports %>% filter(ICAO != "XXXX")

# Corrections of single airports by ICAO code. An empty cell means no change, NA a missing value
corrections <- readr::read_csv("data-raw/corrections.csv", col_types = "ccccdd", na = "")
rows <- match(corrections$ICAO, airports$ICAO)
stopifnot(!anyNA(rows))
for (column in setdiff(names(corrections), "ICAO")) {
  value <- corrections[[column]]
  airports[[column]][rows[!is.na(value)]] <- value[!is.na(value)]
}
airports <- airports %>% mutate(City = na_if(City, "NA"))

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

# IATA codes from OurAirports (public domain) ----
# OpenFlights has few airports and codes that are newer than 2017, OurAirports is updated daily
message("Fetching airport data from OurAirports...")
ourairports <- readr::read_csv(
  "https://davidmegginson.github.io/ourairports-data/airports.csv",
  na = "", # "NA" is the alpha-2 code of Namibia
  show_col_types = FALSE
) %>%
  filter(!is.na(iata_code), iata_code != "XXX", type != "closed") %>%
  transmute(
    Name = name,
    City = sub(" *[(,].*", "", municipality),
    IATA = iata_code,
    ICAO = coalesce(icao_code, if_else(grepl("^[A-Z]{4}$", gps_code), gps_code, NA)),
    alpha2 = iso_country,
    Latitude = latitude_deg,
    Longitude = longitude_deg,
    Altitude = elevation_ft,
    scheduled = scheduled_service == "yes"
  )

distance_km <- function(a, b) {
  rad <- pi / 180
  h <- sin((b$Latitude - a$Latitude) * rad / 2)^2 +
    cos(a$Latitude * rad) * cos(b$Latitude * rad) * sin((b$Longitude - a$Longitude) * rad / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(h)))
}
missing_code <- "\\N"

# 1. Codes that now belong to an airport elsewhere, for example AAP to Samarinda in Indonesia
found <- match(airports$IATA, ourairports$IATA)
moved_km <- distance_km(airports, ourairports[found, ])
reassigned <- which(moved_km > 100 & ourairports$scheduled[found])
airports$IATA[reassigned] <- missing_code

# 2. Airports that moved to a new site, for example Qingdao (TAO)
moved <- which(moved_km > 10 & moved_km <= 100 & ourairports$scheduled[found])
site <- c("Name", "Latitude", "Longitude", "Altitude")
airports[moved, site] <- ourairports[found[moved], site]

# 3. Airports that are in the data without their code. They have the same ICAO code or the same site
codes <- ourairports %>% filter(!IATA %in% airports$IATA)
nearest <- vapply(seq_len(nrow(codes)), function(i) which.min(distance_km(codes[i, ], airports)), integer(1))
same_icao <- match(codes$ICAO, airports$ICAO)
same <- case_when(
  distance_km(codes, airports[same_icao, ]) < 10 ~ same_icao,
  distance_km(codes, airports[nearest, ]) < 1 ~ nearest
)
same[!airports$IATA[same] %in% missing_code] <- NA
stopifnot(!anyDuplicated(same[!is.na(same)]))
airports$IATA[same[!is.na(same)]] <- codes$IATA[!is.na(same)]
codes <- codes[is.na(same), ]

# 4. New rows for all other codes. If the airport had another code before, as Berlin (SXF, now BER),
# the row with the former code stays and the ICAO code goes to the new row
airports$ICAO[airports$ICAO %in% codes$ICAO & airports$ICAO != missing_code] <- missing_code
code_columns <- c("Country", "Country Code", "Country Code (Alpha-2)", "Country Code (Alpha-3)")
countries <- airports %>%
  count(across(all_of(code_columns))) %>%
  slice_max(n, n = 1, with_ties = FALSE, by = `Country Code (Alpha-2)`) %>%
  bind_rows(iso_codes %>%
    filter(!alpha2 %in% airports$`Country Code (Alpha-2)`) %>%
    select(Country = country, `Country Code` = country_code,
           `Country Code (Alpha-2)` = alpha2, `Country Code (Alpha-3)` = alpha3))
codes <- codes %>%
  left_join(countries, by = c("alpha2" = "Country Code (Alpha-2)"), keep = TRUE) %>%
  mutate(
    ICAO = coalesce(ICAO, missing_code),
    Timezone = missing_code,
    Type = "airport",
    Source = "OurAirports"
  )
airports <- bind_rows(airports, select(codes, any_of(names(airports))))
stopifnot(
  !anyNA(airports$Country),
  !anyDuplicated(airports$IATA[airports$IATA != missing_code]),
  !anyDuplicated(airports$ICAO[airports$ICAO != missing_code])
)

# 5. Missing city names
found <- match(airports$IATA, ourairports$IATA)
airports$City <- coalesce(airports$City, ourairports$City[found])

# Time zones, offsets and daylight saving time ----
# The columns in OpenFlights are incomplete and predate many rule changes. The zone
# comes from the coordinates if OpenFlights has none or one with a different clock.
# UTC and DST follow from the zone and the tz database of the system.

# Offsets from UTC in January and July of the next year, in hours
clock <- function(zone) {
  year <- as.integer(format(Sys.Date(), "%Y")) + 1
  days <- as.POSIXct(paste0(year, c("-01-15 12:00", "-07-15 12:00")), tz = "UTC")
  zones <- unique(zone)
  offsets <- vapply(zones, function(z) as.POSIXlt(days, tz = z)$gmtoff / 3600, numeric(2))
  unname(t(offsets)[match(zone, zones), , drop = FALSE])
}

# Time zone of coordinates, from the boundaries of the Timezone Boundary Builder (ODbL)
message("Fetching time zone boundaries...")
boundaries_zip <- tempfile(fileext = ".zip")
options(timeout = max(600, getOption("timeout")))
download.file(
  "https://github.com/evansiroky/timezone-boundary-builder/releases/latest/download/timezones.geojson.zip",
  boundaries_zip, mode = "wb", quiet = TRUE
)
sf::sf_use_s2(FALSE)
boundaries <- sf::read_sf(paste0("/vsizip/", boundaries_zip)) %>%
  filter(tzid != "Asia/Urumqi") # overlaps with Asia/Shanghai, the official time

zone_at <- function(lat, lon) {
  points <- sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = sf::st_crs(boundaries))
  inside <- suppressMessages(sf::st_intersects(points, boundaries))
  row <- vapply(inside, function(i) i[1], integer(1))
  outside <- is.na(row) # at sea or in Antarctica
  row[outside] <- suppressMessages(sf::st_nearest_feature(points[outside, ], boundaries))
  boundaries$tzid[row]
}

add_clock <- function(data) {
  known <- na_if(data$Timezone, "\\N")
  zone <- zone_at(data$Latitude, data$Longitude)
  known <- coalesce(known, zone)
  same_clock <- rowSums(clock(known) != clock(zone)) == 0
  offsets <- clock(if_else(same_clock, known, zone))
  data %>%
    mutate(
      Timezone = if_else(same_clock, known, zone),
      UTC = pmin(offsets[, 1], offsets[, 2]),
      DST = case_when(
        offsets[, 1] == offsets[, 2] ~ "N",
        grepl("^Australia/|/Norfolk$", Timezone) ~ "O",
        grepl("/(Auckland|Chatham|McMurdo|South_Pole)$", Timezone) ~ "Z",
        Latitude < 0 ~ "S", # Chile
        grepl("/(Nuuk|Godthab|Scoresbysund)$", Timezone) ~ "E",
        grepl("^America/|/Bermuda$", Timezone) ~ "A",
        TRUE ~ "E"
      )
    )
}

airports <- add_clock(airports)

# Save the processed data
message("Saving airport data to data/airports.rda...")
save(airports, file = "data/airports.rda", compress = "xz")

message("Data update complete!")
message("Total airports: ", nrow(airports))
message("Last updated: ", Sys.Date())
