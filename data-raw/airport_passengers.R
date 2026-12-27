## Fetch annual passenger numbers of airports from Wikidata (public domain, CC0)
## This script can be run at any time, it does not depend on data_read.R
## Last updated: 2026-12-26

library(dplyr)
library(readr)

# All statements of the property "patronage" (P3872) of items with an IATA code (P238)
query <- "
SELECT ?iata ?passengers ?date ?precision ?rank WHERE {
  ?item wdt:P238 ?iata ; p:P3872 ?statement .
  ?statement ps:P3872 ?passengers ; wikibase:rank ?rank ;
             pqv:P585 [ wikibase:timeValue ?date ; wikibase:timePrecision ?precision ] .
}"

message("Fetching passenger numbers from Wikidata...")
statements <- readr::read_csv(
  url(
    paste0("https://query.wikidata.org/sparql?query=", utils::URLencode(query, reserved = TRUE)),
    headers = c(Accept = "text/csv", `User-Agent` = "airportr data-raw script")
  ),
  na = "", # NA could be a code
  show_col_types = FALSE
)

this_year <- as.integer(format(Sys.Date(), "%Y"))

airport_passengers <- statements %>%
  mutate(Year = as.integer(substr(date, 1, 4))) %>%
  filter(
    precision == 9, # whole years, other statements are months
    !grepl("DeprecatedRank$", rank),
    Year >= 2015, Year < this_year,
    passengers > 0,
    grepl("^[A-Z]{3}$", iata)
  ) %>%
  # The latest year of each airport. Sources differ slightly, partial counts are lower than the total
  filter(Year == max(Year), .by = iata) %>%
  summarise(Passengers = as.integer(round(max(passengers))), .by = c(iata, Year)) %>%
  arrange(iata) %>%
  select(IATA = iata, Passengers, Year)

stopifnot(!anyDuplicated(airport_passengers$IATA), !anyNA(airport_passengers))

save(airport_passengers, file = "data/airport_passengers.rda", compress = "xz")
message("Airports with passenger numbers: ", nrow(airport_passengers))
