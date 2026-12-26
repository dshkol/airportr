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
