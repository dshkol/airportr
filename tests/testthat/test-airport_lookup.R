## Tests for calls without library(airportr)

test_that("functions find the airports data when the package is not attached", {
  detach("package:airportr")
  on.exit(attachNamespace("airportr"))
  expect_equal(airportr::airport_lookup("CYVR"), "Vancouver International Airport")
  expect_equal(airportr::airport_detail("London Heathrow Airport")$IATA, "LHR")
  expect_equal(airportr::airport_location("YVR")$Latitude, 49.19, tolerance = 0.001)
  expect_equal(airportr::city_airports("London", "CA")$IATA, "YXU")
  expect_equal(airportr::airport_distance("YVR", "LHR"), 7581, tolerance = 0.001)
  expect_true("YVR" %in% airportr::airports_near_airport("YVR")$IATA)
  expect_true("YVR" %in% airportr::airports_around(49.2, -123)$IATA)
})

## Tests for airport_lookup function

test_that("airport_lookup works with IATA codes", {
  expect_equal(airport_lookup("YVR"), "Vancouver International Airport")
  expect_equal(airport_lookup("YVR", output_type = "city"), "Vancouver")
  expect_equal(airport_lookup("YVR", output_type = "ICAO"), "CYVR")
})

test_that("airport_lookup works with ICAO codes", {
  expect_equal(airport_lookup("CYVR", input_type = "ICAO"), "Vancouver International Airport")
  expect_equal(airport_lookup("CYVR", input_type = "ICAO", output_type = "IATA"), "YVR")
  expect_equal(airport_lookup("CYVR", input_type = "ICAO", output_type = "city"), "Vancouver")
})

test_that("airport_lookup works with airport names", {
  expect_equal(airport_lookup("Vancouver International Airport", input_type = "name", output_type = "IATA"), "YVR")
  expect_equal(airport_lookup("Vancouver International Airport", input_type = "name", output_type = "ICAO"), "CYVR")
})

test_that("airport_lookup requires output_type for name input", {
  expect_error(airport_lookup("Vancouver"), "Output type needs to be specified")
  expect_error(airport_lookup("Vancouver International Airport"), "Output type needs to be specified")
})

test_that("airport_lookup detects invalid codes", {
  expect_error(airport_lookup("XXX"), "Invalid IATA code")
  expect_error(airport_lookup("ZZZZ"), "Invalid ICAO code")
})

test_that("airport_lookup validates input and output types", {
  expect_error(airport_lookup("YVR", input_type = "invalid"), "Input type must be one of")
  expect_error(airport_lookup("YVR", output_type = "invalid"), "Output type must be one of")
})

## Tests for airport_detail function

test_that("airport_detail returns correct structure", {
  result <- airport_detail("YVR")
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1)
  expect_true("Name" %in% names(result))
  expect_true("IATA" %in% names(result))
  expect_true("ICAO" %in% names(result))
})

test_that("airport_detail works with different input types", {
  result_iata <- airport_detail("YVR")
  result_icao <- airport_detail("CYVR", input_type = "ICAO")
  expect_equal(result_iata$Name, result_icao$Name)
})

test_that("airport_detail handles invalid input", {
  expect_error(airport_detail("XXX"), "Invalid IATA code")
  expect_error(airport_detail("ZZZZ"), "Invalid ICAO code")
})

## Tests for city_airports function

test_that("city_airports finds airports by city", {
  result <- city_airports("Vancouver")
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) > 0)
  expect_true(all(result$City == "Vancouver"))
})

test_that("city_airports works with country filter", {
  result <- city_airports("London", "Canada")
  expect_s3_class(result, "data.frame")
  expect_true(all(result$City == "London"))
  expect_true(all(result$Country == "Canada"))
})

test_that("city_airports warns for multiple countries", {
  expect_warning(city_airports("London"), "multiple countries")
})

test_that("city_airports handles invalid country codes", {
  expect_error(city_airports("London", "ZZZ"), "Invalid country name or code")
})

## Tests for airport_location function

test_that("airport_location returns coordinates", {
  result <- airport_location("YVR")
  expect_s3_class(result, "data.frame")
  expect_true("Latitude" %in% names(result))
  expect_true("Longitude" %in% names(result))
  expect_equal(nrow(result), 1)
})

test_that("airport_location works with different input types", {
  result_iata <- airport_location("YVR", "IATA")
  result_icao <- airport_location("CYVR", "ICAO")
  expect_equal(result_iata$Latitude, result_icao$Latitude)
  expect_equal(result_iata$Longitude, result_icao$Longitude)
})

test_that("airport_location handles invalid input", {
  expect_error(airport_location("XXX"), "Invalid IATA code")
})

test_that("airport_location works with airport names", {
  result <- airport_location("Vancouver International Airport", input_type = "name")
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1)
  expect_true(result$Latitude > 49 && result$Latitude < 50)
  expect_true(result$Longitude < -122 && result$Longitude > -124)
})

## Tests for fuzzy matching and warning paths

test_that("airport_lookup suggests similar names when no exact match", {
  expect_warning(result <- airport_lookup("Vancover", input_type = "name", output_type = "IATA"),
                 "No exact matches but some similar names")
  expect_null(result)
})

test_that("airport_detail suggests similar names when no exact match", {
  expect_warning(result <- airport_detail("Heathow Airport", input_type = "name"),
                 "No exact matches but some similar names")
  expect_null(result)
})

test_that("airport_location suggests similar names when no exact match", {
  expect_warning(result <- airport_location("Vancover International", input_type = "name"),
                 "No exact matches but some similar names")
  expect_null(result)
})

test_that("city_airports suggests similar city names when no match", {
  expect_warning(result <- city_airports("Vancouvr"),
                 "No exact matches but some similarly named cities")
  expect_null(result)
})

test_that("city_airports handles non-existent cities", {
  expect_error(city_airports("Nonexistentcityname123"),
               "Unable to find matching or similar names")
})

test_that("airport_lookup handles multiple exact name matches", {
  # Bathurst Airport exists in both Canada and Australia
  expect_warning(result <- airport_lookup("Bathurst Airport", input_type = "name", output_type = "IATA"),
                 "Multiple airport names are exact matches")
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) > 1)
  expect_true("Bathurst" %in% result$City)
})

test_that("city_airports works with different country code formats", {
  # Test Alpha-2 code
  result_alpha2 <- city_airports("London", "CA")
  expect_true(all(result_alpha2$Country == "Canada"))

  # Test Alpha-3 code
  result_alpha3 <- city_airports("London", "CAN")
  expect_true(all(result_alpha3$Country == "Canada"))

  # Test numeric code
  result_numeric <- city_airports("London", "124")
  expect_true(all(result_numeric$Country == "Canada"))
})

test_that("city_airports finds airports when a code covers several country names", {
  # ISO 3166-1 MM covers the rows labelled "Burma" and "Myanmar"
  expect_equal(city_airports("Mandalay", "MM")$ICAO, "VYMD")
  expect_equal(city_airports("Kalemyo", "MMR")$ICAO, "VYKL")
  expect_equal(city_airports("Yangon", "104")$ICAO, "VYYY")
})

test_that("city_airports validates country input type", {
  expect_error(city_airports("London", 124),
               "Country names or codes have to be in character format")
})

test_that("airport_lookup auto-detects IATA codes", {
  # Should detect 3-character uppercase as IATA
  expect_equal(airport_lookup("YYZ", output_type = "city"), "Toronto")
})

test_that("airport_lookup auto-detects ICAO codes", {
  # Should detect 4-character uppercase as ICAO
  expect_equal(airport_lookup("CYYZ", output_type = "city"), "Toronto")
})

test_that("airport_detail auto-detects codes", {
  result_iata <- airport_detail("YYZ")
  result_icao <- airport_detail("CYYZ")
  expect_equal(result_iata$Name, result_icao$Name)
})

test_that("airport_location auto-detects codes", {
  result_iata <- airport_location("YYZ")
  result_icao <- airport_location("CYYZ")
  expect_equal(result_iata$Latitude, result_icao$Latitude)
})

test_that("airport_lookup and city_airports spell Patna correctly for PAT", {
  expect_equal(airport_lookup("PAT", output_type = "city"), "Patna")
  result <- city_airports("Patna")
  expect_s3_class(result, "data.frame")
  expect_true("PAT" %in% result$IATA)
})

test_that("airports have their ISO 3166-1 codes", {
  expect_false(anyNA(airports[["Country Code"]]))
  expect_false(anyNA(airports[["Country Code (Alpha-2)"]]))
  expect_false(anyNA(airports[["Country Code (Alpha-3)"]]))
  iso <- c(Bolivia = "BO", Iran = "IR", Micronesia = "FM", Namibia = "NA",
           Netherlands = "NL", `North Korea` = "KP", Turkey = "TR", Venezuela = "VE")
  rows <- airports[match(names(iso), airports$Country), ]
  expect_equal(rows[["Country Code (Alpha-2)"]], unname(iso))
  expect_equal(unique(city_airports("Amsterdam", "NL")$Country), "Netherlands")
  expect_equal(unique(city_airports("Windhoek", "NA")$Country), "Namibia")
})

test_that("city_airports accepts country names with parentheses", {
  expect_equal(city_airports("Brazzaville", "Congo (Brazzaville)")$IATA, "BZV")
  expect_equal(city_airports("Brazzaville", "congo (brazzaville)")$IATA, "BZV")
})

test_that("lookups reject several values instead of recycling them", {
  expect_error(airport_lookup(c("LHR", "CDG"), "IATA", "city"), "single value")
  expect_error(airport_detail(c("YVR", "LHR")), "single value")
  expect_error(airport_location(c("YVR", "LHR"), "IATA"), "single value")
  expect_error(city_airports(c("London", "Paris")), "single value")
  expect_error(city_airports("London", c("CA", "GB")), "single value")
  expect_error(airport_lookup(character(0)), "single value")
  expect_equal(
    vapply(c("LHR", "CDG"), airport_lookup, character(1), output_type = "city"),
    c(LHR = "London", CDG = "Paris")
  )
})

test_that("lookups do not match the missing code marker", {
  expect_error(airport_lookup("\\N", "IATA", "name"), "missing code")
  expect_error(airport_detail("\\N", "ICAO"), "missing code")
  expect_error(airport_location("\\N", "IATA"), "missing code")
})

test_that("airport_lookup returns NA when an airport has no code", {
  expect_identical(airport_lookup("CAQ3", output_type = "IATA"), NA_character_)
  # Several airports share this name and some have no IATA code
  shared <- airports$Name[duplicated(airports$Name) & airports$IATA == "\\N"][1]
  expect_warning(result <- airport_lookup(shared, "name", "IATA"), "Multiple airport names")
  expect_true(anyNA(result$IATA))
  expect_false("\\N" %in% c(result$IATA, result$ICAO))
})

test_that("suggestions are part of the warning, closest first and at most five", {
  msg <- NULL
  expect_silent(withCallingHandlers(
    airport_lookup("Vancover", "name", "IATA"),
    warning = function(w) {
      msg <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  ))
  expect_match(msg, "include:\n  Vancouver International Airport\n", fixed = TRUE)
  expect_warning(airport_detail("JFK Airport"), "(\n  [^\n]+){5}$")
  expect_warning(city_airports("Londn"), "include:\n  London\n", fixed = TRUE)
})

test_that("codes work in lowercase", {
  expect_equal(airport_lookup("yvr"), airport_lookup("YVR"))
  expect_equal(airport_lookup("cyvr", output_type = "IATA"), "YVR")
  expect_equal(airport_lookup("Yvr", "IATA", "city"), "Vancouver")
  expect_equal(airport_detail("yvr"), airport_detail("YVR"))
  expect_equal(airport_location("cyvr", "ICAO"), airport_location("CYVR", "ICAO"))
  expect_error(airport_lookup("xxx"), "Invalid IATA code")
  expect_error(airport_lookup("\\n", "IATA", "name"), "missing code")
  # LIMA is an ICAO code in Italy, "Lima" is a city name
  expect_error(airport_detail("Lima"), "Unable to detect input type")
})
