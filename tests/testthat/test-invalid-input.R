test_that("missing and empty input gives a clear error", {
  expect_error(airport_lookup(NA), "`input` is missing")
  expect_error(airport_detail(NA_character_), "`input` is missing")
  expect_error(airport_location("", "IATA"), "`input` is missing or empty")
  expect_error(city_airports(NA), "`city` is missing")
  expect_error(city_airports("London", NA_character_), "`country` is missing")
  expect_error(airport_distance("YVR", NA), "`airport2` is missing")
})

test_that("the input type is detected for factors and names in capitals", {
  expect_equal(airport_lookup(factor("YVR"), output_type = "city"), "Vancouver")
  expect_warning(capture.output(airport_detail("LONDON HEATHROW AIRPORT")), "similar names")
})

test_that("coordinates and distances have to be single numbers", {
  expect_error(airports_around(NA_real_, 1), "`lat` must be a single number")
  expect_error(airports_around(1, c(1, 2)), "`lon` must be a single number")
  # These gave an empty result
  expect_error(airports_around(49.2, -123, -5), "`distance` must be a single number of 0 or more")
  expect_error(airports_around(49.2, -123, NA_real_), "`distance` must be a single number")
  expect_error(airports_near_airport("YVR", -5), "`distance` must be a single number")
  expect_error(airports_near_airport("YVR", "100"), "`distance` must be a single number")
  expect_equal(airports_near_airport("YVR", 0)$IATA, "YVR")
})
