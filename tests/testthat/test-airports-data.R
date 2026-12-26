test_that("UTC is numeric and missing offsets are NA", {
  # Text with "\\N" markers in 0.2.0 to 0.2.3, numeric in 0.1.3
  expect_type(airports$UTC, "double")
  expect_equal(airport_detail("LHR")$UTC, 0)
  expect_equal(airport_detail("KTM")$UTC, 5.75)
  expect_identical(is.na(airports$UTC), airports$DST == "\\N")
  # All offsets are multiples of a quarter of an hour
  offsets <- airports$UTC[!is.na(airports$UTC)]
  expect_equal(offsets * 4, round(offsets * 4))
})

test_that("city names have no escape characters and are not in capitals", {
  city <- airports$City[!is.na(airports$City)]
  expect_false(any(grepl("\\", city, fixed = TRUE)))
  expect_false(any(grepl("[A-Z]{2}", city) & city == toupper(city)))
  expect_true("MGM" %in% suppressWarnings(city_airports("Montgomery"))$IATA)
  expect_setequal(city_airports("Xi'an")$IATA, c("XIY", "SIA"))
})

test_that("no airport is at latitude 0 and longitude 0", {
  expect_false(any(airports$Latitude == 0 & airports$Longitude == 0))
})

test_that("every airport has a time zone, an offset and a daylight saving code", {
  expect_false(any(airports$Timezone == "\\N"))
  expect_false(anyNA(airports$UTC))
  expect_true(all(airports$DST %in% c("E", "A", "S", "O", "Z", "N")))
  # Airports in one zone share the offset and the code
  zones <- unique(airports[, c("Timezone", "UTC", "DST")])
  expect_false(anyDuplicated(zones$Timezone) > 0)
})

test_that("offsets and daylight saving codes follow current rules", {
  clock <- function(iata) {
    row <- airport_detail(iata)
    list(row$UTC, row$DST)
  }
  expect_equal(clock("LHR"), list(0, "E"))
  expect_equal(clock("JFK"), list(-5, "A"))
  expect_equal(clock("SYD"), list(10, "O"))
  # No daylight saving time in Brazil since 2019 and in British Columbia since 2026
  expect_equal(clock("GRU"), list(-3, "N"))
  expect_equal(clock("YVR"), list(-7, "N"))
})

test_that("airports are in the right country", {
  country <- function(iata) airport_detail(iata)$Country
  expect_equal(country("OCN"), "United States") # Oceanside, was Australia
  expect_equal(country("BPE"), "China") # Qinhuangdao, was Burma
  expect_equal(country("OUE"), "Congo (Brazzaville)") # Ouesso, was Congo (Kinshasa)
  expect_equal(country("RBX"), "South Sudan") # Rumbek, was Sudan
  expect_true("OCN" %in% city_airports("Oceanside", "US")$IATA)
})

test_that("valid IATA codes that OpenFlights does not have are in the data", {
  expect_equal(airport_lookup("BER"), "Berlin Brandenburg Airport")
  expect_equal(airport_lookup("NLU", output_type = "ICAO"), "MMSM")
  expect_equal(airport_detail("WSI")$Country, "Australia")
  # In OpenFlights without its IATA code
  expect_equal(airport_lookup("BGAM", output_type = "IATA"), "AGM")
  # Codes stay unique
  for (code in c("IATA", "ICAO")) {
    codes <- airports[[code]]
    expect_false(anyDuplicated(codes[codes != "\\N"]) > 0)
  }
})

test_that("former IATA codes still work and the ICAO code belongs to the current one", {
  expect_equal(airport_lookup("SXF", output_type = "city"), "Berlin")
  expect_equal(airport_lookup("EDDB", output_type = "IATA"), "BER")
})

test_that("codes that moved to another airport give the current airport", {
  # AAP was Andrau Airpark in Houston until 1998
  expect_equal(airport_detail("AAP")$Country, "Indonesia")
  # Qingdao Jiaodong replaced Liuting in 2021
  expect_equal(airport_location("TAO")$Longitude, 120.09, tolerance = 0.001)
})
