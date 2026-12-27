## Update the airports data from OurAirports
## This script should be run periodically to update airport data
## Last updated: 2026-12-27
##
## data-raw/airports.csv has one row per airport, with its OurAirports ID. The script updates
## the names, codes and coordinates of these airports and adds new airports with scheduled
## flights. Airports stay in the data when they close, so that their codes still work.
## To correct a city or country, edit data-raw/airports.csv.

library(dplyr)
library(readr)
library(sf)

missing_code <- "\\N"
base <- read_csv("data-raw/airports.csv", na = "", show_col_types = FALSE)
former <- read_csv("data-raw/former.csv", na = "", col_types = "ccc")

# Files can be set before, to run the script without new downloads
if (!exists("ourairports_csv")) ourairports_csv <- "https://davidmegginson.github.io/ourairports-data/airports.csv"
message("Fetching airport data from OurAirports...")
oa <- read_csv(ourairports_csv, na = "", show_col_types = FALSE) # "NA" is the alpha-2 code of Namibia
stopifnot(nrow(oa) > 80000, !anyDuplicated(oa$id))

distance_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  h <- sin((lat2 - lat1) * rad / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(h)))
}

# Codes ----
is_open <- oa$type != "closed"
scheduled <- is_open & oa$scheduled_service == "yes"
codes <- list(IATA = if_else(is_open, oa$iata_code, NA), ICAO = if_else(is_open, oa$icao_code, NA))
codes <- lapply(codes, function(x) replace(x, x %in% c("XXX", "ZZZ", "XXXX", "ZZZZ"), NA)) # placeholders
row <- match(base$`OurAirports ID`, oa$id)
added <- which(scheduled & (!is.na(codes$IATA) | !is.na(codes$ICAO)))
previous <- base

successor_of <- integer(0) # row in base, named by the row in oa
for (type in names(codes)) {
  old <- if_else(base[[type]] == missing_code, NA, base[[type]])
  own <- codes[[type]][row]
  holder <- if_else(is.na(old), NA, match(old, codes[[type]]))
  near <- distance_km(base$Latitude, base$Longitude, oa$latitude_deg[holder], oa$longitude_deg[holder]) < 100
  # A code belongs to another airport now if that one is nearby, has scheduled flights or is in
  # the data. An airstrip elsewhere does not take the code of a closed airport such as CGX
  lost <- !is.na(holder) & holder != coalesce(row, 0L) &
    (near | scheduled[holder] | holder %in% row)
  successor <- which(lost & near)
  successor_of <- c(successor_of, setNames(successor, holder[successor]))
  added <- union(added, holder[lost])
  # An airport without a code in OurAirports keeps the one it has, unless it is lost
  base[[type]] <- coalesce(own, if_else(lost, NA, old), missing_code)
}

# Names and coordinates ----
found <- !is.na(row)
base$Name[found] <- oa$name[row[found]]
# Locations change only by more than 1 km. Many records move by a few metres from time to time, and
# other packages compare the coordinates of an airport with stored ones (himach, for example)
shifted <- which(distance_km(base$Latitude, base$Longitude, oa$latitude_deg[row], oa$longitude_deg[row]) > 1)
base$Latitude[shifted] <- oa$latitude_deg[row[shifted]]
base$Longitude[shifted] <- oa$longitude_deg[row[shifted]]
base$Altitude <- coalesce(oa$elevation_ft[row], base$Altitude)
base$Source <- if_else(found, "OurAirports", "OpenFlights")

# New airports ----
added <- setdiff(added, row)
# Short codes and local codes are in gps_code as well
gps <- if_else(grepl("^[A-Z]{4}$", oa$gps_code), oa$gps_code, NA)
gps[gps %in% c(codes$ICAO, base$ICAO)] <- NA
# "Phnom Penh (Boeng Khyang)" and "Bideford, Devon" serve Phnom Penh and Bideford
main_city <- function(x) trimws(sub("[(,/].*", "", x))
city <- main_city(oa$municipality[added])
# An airport that replaces another one serves the same city, unless it is far away
replaced <- successor_of[as.character(added)]
moved_km <- distance_km(previous$Latitude[replaced], previous$Longitude[replaced],
                        oa$latitude_deg[added], oa$longitude_deg[added])
city <- coalesce(if_else(moved_km < 60, base$City[replaced], NA), city)
# Use the spelling that the data has already, such as "Noumea" for "Nouméa"
spelling <- function(city, country) {
  city <- iconv(city, to = "ASCII//TRANSLIT")
  if_else(is.na(city), NA, paste(country, tolower(gsub("[^A-Za-z]", "", city))))
}
known <- base$City[match(spelling(city, oa$iso_country[added]),
                         spelling(base$City, base$`Country Code (Alpha-2)`), incomparables = NA)]
city <- coalesce(known, city)

# Country names as in the rest of the data, Monaco is new
countries <- base %>%
  count(Country, `Country Code`, `Country Code (Alpha-2)`, `Country Code (Alpha-3)`) %>%
  slice_max(n, n = 1, with_ties = FALSE, by = `Country Code (Alpha-2)`) %>%
  select(-n)
if (!"MC" %in% countries$`Country Code (Alpha-2)`) {
  countries <- add_row(countries, Country = "Monaco", `Country Code` = "492",
                       `Country Code (Alpha-2)` = "MC", `Country Code (Alpha-3)` = "MCO")
}
new <- tibble(
  `OurAirports ID` = oa$id[added],
  Name = oa$name[added],
  City = city,
  IATA = coalesce(codes$IATA[added], missing_code),
  ICAO = coalesce(codes$ICAO[added], gps[added], missing_code),
  alpha2 = oa$iso_country[added],
  Latitude = oa$latitude_deg[added],
  Longitude = oa$longitude_deg[added],
  Altitude = oa$elevation_ft[added],
  Type = "airport",
  Source = "OurAirports"
) %>%
  # Codes without an ISO 3166-1 equivalent: XP, the Paracel Islands
  filter(alpha2 != "XP") %>%
  left_join(countries, by = c("alpha2" = "Country Code (Alpha-2)"), keep = TRUE) %>%
  select(-alpha2)
if (anyNA(new$Country)) stop("Add the country of: ", paste(new$Name[is.na(new$Country)], collapse = ", "))
base <- bind_rows(base, new)

# Former codes and names ----
# A code or name that changed, such as KIV of Chisinau, now RMO, still finds the airport
for (type in c(names(codes), "name")) {
  column <- if (type == "name") "Name" else type
  before <- previous[[column]]
  now <- base[[column]][seq_along(before)]
  # Names of several airports have no unique result
  unclear <- c(missing_code, before[duplicated(before)], base[[column]][duplicated(base[[column]])])
  changed <- before != now & !before %in% unclear & !now %in% unclear
  # Follow earlier changes to the current value
  earlier <- former$type == type
  former$new[earlier] <- coalesce(now[match(former$new[earlier], before)], former$new[earlier])
  former <- former %>%
    bind_rows(tibble(type = type, old = before[changed], new = now[changed])) %>%
    filter(!(.data$type == .env$type & (old %in% base[[column]] | !new %in% base[[column]])))
}
former <- former %>%
  distinct(type, old, .keep_all = TRUE) %>%
  arrange(type, old)

for (type in names(codes)) {
  stopifnot(!anyDuplicated(base[[type]][base[[type]] != missing_code]))
}

# Time zones, offsets and daylight saving time ----
# OurAirports has no time zones. The zone comes from the coordinates if there is none
# yet or one with a different clock.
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
if (!exists("boundaries_zip")) {
  boundaries_zip <- tempfile(fileext = ".zip")
  options(timeout = max(600, getOption("timeout")))
  download.file(
    "https://github.com/evansiroky/timezone-boundary-builder/releases/latest/download/timezones.geojson.zip",
    boundaries_zip, mode = "wb", quiet = TRUE
  )
}
sf::sf_use_s2(FALSE)
boundaries <- sf::read_sf(paste0("/vsizip/", boundaries_zip)) %>%
  filter(tzid != "Asia/Urumqi") # overlaps with Asia/Shanghai, the official time

zone_at <- function(lat, lon) {
  points <- sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = sf::st_crs(boundaries))
  inside <- suppressMessages(sf::st_intersects(points, boundaries))
  row <- vapply(inside, function(i) i[1], integer(1))
  outside <- is.na(row) # at sea or in Antarctica
  if (any(outside)) {
    row[outside] <- suppressMessages(sf::st_nearest_feature(points[outside, ], boundaries))
  }
  boundaries$tzid[row]
}

add_clock <- function(data) {
  known <- data$Timezone
  zone <- zone_at(data$Latitude, data$Longitude)
  known <- coalesce(known, zone)
  # The airport of Gold Coast is on the state border and uses the time of Queensland
  zone[data$IATA == "OOL"] <- "Australia/Brisbane"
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

base <- add_clock(base) %>% arrange(is.na(`OpenFlights ID`), `OpenFlights ID`, `OurAirports ID`)

# Save ----
# The table for the next update. Its changes in git show what an update does
base %>% select(-UTC, -DST, -Source) %>% write_csv("data-raw/airports.csv", na = "")
write_csv(former, "data-raw/former.csv")

airports <- base %>%
  select(`OpenFlights ID`, Name, City, IATA, ICAO, Country, `Country Code`, `Country Code (Alpha-2)`,
         `Country Code (Alpha-3)`, Latitude, Longitude, Altitude, UTC, DST, Timezone, Type, Source)
save(airports, file = "data/airports.rda", compress = "xz")
former <- as.data.frame(former)
save(former, file = "R/sysdata.rda", compress = "xz")

message("Data update complete!")
message("Total airports: ", nrow(airports))
message("Last updated: ", Sys.Date())
