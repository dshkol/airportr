## Tests for distance calculation functions

test_that("airport_distance calculates distance correctly", {
  # Distance between Vancouver (YVR) and Toronto (YYZ) is approximately 3360 km
  distance <- airport_distance("YVR", "YYZ")
  expect_true(is.numeric(distance))
  expect_gt(distance, 3300)
  expect_lt(distance, 3400)
})

test_that("airport_distance is symmetric", {
  dist1 <- airport_distance("YVR", "YYZ")
  dist2 <- airport_distance("YYZ", "YVR")
  expect_equal(dist1, dist2)
})

test_that("airport_distance validates IATA codes", {
  expect_error(airport_distance("XXX", "YYZ"), "invalid")
  expect_error(airport_distance("YVR", "XXX"), "invalid")
  expect_error(airport_distance("XXX", "XXX"), "invalid")
})

test_that("airport_distance returns zero for same airport", {
  distance <- airport_distance("YVR", "YVR")
  expect_equal(distance, 0, tolerance = 0.1)
})

## Tests for airports_near_airport function

test_that("airports_near_airport finds nearby airports", {
  result <- airports_near_airport("YVR", distance = 100)
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) > 0)
  # Should include YVR itself
  expect_true("YVR" %in% result$IATA)
})

test_that("airports_near_airport accepts different distances", {
  result_50 <- airports_near_airport("YVR", distance = 50)
  result_200 <- airports_near_airport("YVR", distance = 200)
  expect_true(nrow(result_200) >= nrow(result_50))
})

test_that("airports_near_airport handles invalid input", {
  expect_error(airports_near_airport("XXX"), "Invalid IATA code")
})

## Tests for airports_around function

test_that("airports_around finds airports near coordinates", {
  # Coordinates near Vancouver
  result <- airports_around(49.2, -123.0, distance = 100)
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) > 0)
})

test_that("airports_around validates coordinates", {
  expect_error(airports_around(100, -123), "Latitude must be between -90 and 90")
  expect_error(airports_around(-100, -123), "Latitude must be between -90 and 90")
  expect_error(airports_around(49, 200), "Longitude must be between -180 and 180")
  expect_error(airports_around(49, -200), "Longitude must be between -180 and 180")
})

test_that("airports_around validates input types", {
  expect_error(airports_around("abc", -123), "must be numeric")
  expect_error(airports_around(49, "abc"), "must be numeric")
})

test_that("airports_around accepts different distances", {
  result_50 <- airports_around(49.2, -123.0, distance = 50)
  result_200 <- airports_around(49.2, -123.0, distance = 200)
  expect_true(nrow(result_200) >= nrow(result_50))
})

test_that("airports_around keeps only airports within the radius", {
  # Spherical law of cosines as an independent great circle formula
  gc <- function(lat1, lon1, lat2, lon2) {
    r <- pi / 180
    x <- sin(lat1 * r) * sin(lat2 * r) +
      cos(lat1 * r) * cos(lat2 * r) * cos((lon2 - lon1) * r)
    6373 * acos(pmin(1, x))
  }
  # Vancouver, and Taveuni (Fiji) next to the 180th meridian
  for (p in list(c(49.19, -123.18), c(-16.69, -179.88))) {
    d <- gc(p[1], p[2], airports$Latitude, airports$Longitude)
    expect_setequal(airports_around(p[1], p[2], 200)$ICAO, airports$ICAO[d <= 200])
  }
})

test_that("airports_near_airport keeps only airports within the radius", {
  near <- airports_near_airport("YEG")$IATA
  expect_true(all(c("YEG", "YXD") %in% near))
  # Rocky Mountain House is 132 km from Edmonton International
  expect_false("YRM" %in% near)
})

test_that("airports_near_airport rejects a name that several airports share", {
  expect_error(airports_near_airport("Bathurst Airport"), "Several airports")
})

test_that("airport_distance takes one code per argument", {
  expect_error(airport_distance("YVR", c("YYZ", "LHR")), "`airport2` must be a single value")
  expect_error(airport_distance("\\N", "YVR"), "missing code")
})

test_that("distance functions accept lowercase codes", {
  expect_equal(airport_distance("yvr", "lhr"), airport_distance("YVR", "LHR"))
  expect_equal(airports_near_airport("yvr"), airports_near_airport("YVR"))
})
