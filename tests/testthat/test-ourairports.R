test_that("codes are unique and airports with scheduled flights are in the data", {
  for (type in c("IATA", "ICAO")) {
    codes <- airports[[type]][airports[[type]] != "\\N"]
    expect_false(anyDuplicated(codes) > 0)
  }
  expect_equal(airport_lookup("BER"), "Berlin Brandenburg Airport")
  expect_equal(airport_detail("WSI")$Country, "Australia")
  expect_setequal(city_airports("Milan")$IATA, c("MXP", "LIN"))
  # Closed airports stay
  expect_equal(airport_lookup("THF", output_type = "city"), "Berlin")
})

test_that("former codes find the airport", {
  expect_equal(airport_detail("KIV")$IATA, "RMO")
  expect_equal(airport_lookup("kiv", output_type = "ICAO"), "LUKK")
  expect_equal(airport_detail("UTTT")$ICAO, "UZTT")
  expect_equal(airport_lookup(c("KIV", "UTTT", "YVR"), output_type = "IATA"), c("RMO", "TAS", "YVR"))
  expect_equal(airport_distance("KIV", "LHR"), airport_distance("RMO", "LHR"))
  expect_equal(airports_near_airport("KIV"), airports_near_airport("RMO"))
  # A former code of one airport is no code of another one
  for (type in c("IATA", "ICAO")) {
    old <- former[former$type == type, ]
    expect_false(any(old$old %in% airports[[type]]))
    expect_true(all(old$new %in% airports[[type]]))
  }
})

test_that("former names find the airport", {
  expect_equal(airport_lookup("Oslo Lufthavn", "name", "IATA"), "OSL")
  expect_equal(airport_detail("Oslo Lufthavn")$IATA, "OSL")
  expect_equal(airport_lookup(c("Oslo Lufthavn", "London Heathrow Airport"), "name", "IATA"), c("OSL", "LHR"))
})

test_that("codes that moved to another airport give the current airport", {
  expect_equal(airport_detail("AAP")$Country, "Indonesia") # was in Houston
  expect_equal(airport_location("TAO")$Longitude, 120.09, tolerance = 0.001) # new site since 2021
})

test_that("the airport of Gold Coast has the time of Queensland", {
  expect_equal(airport_detail("OOL")$DST, "N")
})
