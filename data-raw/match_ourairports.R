## Link the airports of the previous data (airports_2019, from OpenFlights) to their OurAirports records
## This ran once, on 2026-12-27, to create data-raw/airports.csv. To update the data, use data_read.R

library(dplyr)
library(readr)

load("data/airports_2019.rda") # the OpenFlights data with the corrections up to 0.3.0
airports <- airports_2019
missing_code <- "\\N"

if (!exists("ourairports_csv")) ourairports_csv <- "https://davidmegginson.github.io/ourairports-data/airports.csv"
oa <- read_csv(ourairports_csv, na = "", show_col_types = FALSE)

distance_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  h <- sin((lat2 - lat1) * rad / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(h)))
}
km_to <- function(row) {
  distance_km(airports$Latitude, airports$Longitude, oa$latitude_deg[row], oa$longitude_deg[row])
}

# Records with one of the codes of the airport, the closest one counts
iata <- if_else(airports$IATA == missing_code, NA, airports$IATA)
icao <- if_else(airports$ICAO == missing_code, NA, airports$ICAO)
by_code <- cbind(match(icao, oa$ident), match(icao, oa$icao_code), match(icao, oa$gps_code),
                 match(icao, oa$local_code), match(iata, oa$iata_code))
by_code[is.na(icao), 1:4] <- NA
by_code[is.na(iata), 5] <- NA
km <- apply(by_code, 2, km_to)
km[is.na(km)] <- Inf
closest <- cbind(seq_len(nrow(km)), max.col(-km, ties.method = "first"))
code_row <- by_code[closest]
code_km <- km[closest]

# 1. The same code at the same site
row <- if_else(code_km < 5, code_row, NA)

# 2. The same site, for example of a closed airport. OurAirports removes the codes of closed airports
for (i in which(is.na(row))) {
  site_km <- distance_km(airports$Latitude[i], airports$Longitude[i], oa$latitude_deg, oa$longitude_deg)
  site_km[row[!is.na(row)]] <- Inf
  if (min(site_km) < 1) row[i] <- which.min(site_km)
}

# 3. The same code nearby, for airports with inaccurate coordinates or a new site
nearby <- is.na(row) & code_km < 100 & grepl("^[A-Z]{4}$", airports$ICAO) & !code_row %in% row
row[nearby] <- code_row[nearby]

# OurAirports has a closed and an open record for the airport of Gävle
row[airports$ICAO == "ESSK"] <- match("GVX", oa$iata_code)

# Two rows for the same airport: Shute Harbour, also listed as Whitsunday Island
double <- duplicated(row) & !is.na(row)
stopifnot(identical(airports$ICAO[double], "YSHR") || identical(airports$ICAO[double], "YWHI"))

message("Matched: ", sum(!is.na(row)), ", of these closed: ", sum(oa$type[row] == "closed", na.rm = TRUE),
        ", without a record: ", sum(is.na(row)))

# OurAirports often has the municipality of the site, such as Zaventem for Brussels. The cities stay
# as they are, except for cities that have a new name since long ago or that were wrong
new_city <- c(
  "NQZ Tselinograd" = "Astana", "TSE Tselinograd" = "Astana", "DMB Dzhambul" = "Taraz",
  "PLX Semiplatinsk" = "Semey", "AKX Aktyubinsk" = "Aktobe", "MAA Madras" = "Chennai",
  "BDQ Baroda" = "Vadodara", "TRV Trivandrum" = "Thiruvananthapuram", "GOH Godthaab" = "Nuuk",
  "SFJ Sondrestrom" = "Kangerlussuaq", "UPG Ujung Pandang" = "Makassar", "KQT Kurgan Tyube" = "Bokhtar",
  "KRW Krasnovodsk" = "Turkmenbashi", "CRZ Chardzhou" = "Turkmenabat", "KSH Bakhtaran" = "Kermanshah",
  "UTT Umtata" = "Mthatha", "PTG Potgietersrus" = "Polokwane", "GXF Sayun Intl" = "Seiyun",
  "TZL Null" = "Tuzla", "MXP Milano" = "Milan", "PNH Phnom-penh" = "Phnom Penh"
)

airports %>%
  mutate(`OurAirports ID` = oa$id[row], .before = 1) %>%
  filter(!double) %>%
  mutate(City = coalesce(new_city[paste(IATA, City)], City)) %>%
  select(-UTC, -DST, -Source) %>%
  write_csv("data-raw/airports.csv", na = "")

# Codes that no longer exist, see data_read.R
kept <- match(row[double], row)
tibble(type = c("IATA", "ICAO"),
       old = c(airports$IATA[double], airports$ICAO[double]),
       new = c(airports$IATA[kept], airports$ICAO[kept])) %>%
  write_csv("data-raw/former.csv")
