test_that("airport_lookup takes a vector", {
  expect_equal(airport_lookup(c("LHR", "CDG"), "IATA", "city"), c("London", "Paris"))
  expect_equal(airport_lookup(c("LHR", "CDG", "LHR"), output_type = "ICAO"), c("EGLL", "LFPG", "EGLL"))
  expect_equal(airport_lookup(c("YVR", "YYZ"))[1], "Vancouver International Airport")
  # Guessed for each value
  expect_equal(
    airport_lookup(c("YVR", "CYYZ", "London Heathrow Airport"), output_type = "IATA"),
    c("YVR", "YYZ", "LHR")
  )
  expect_equal(airport_lookup(factor(c("YVR", "YYZ")), "IATA", "city"), c("Vancouver", "Toronto"))
  expect_identical(airport_lookup(character(0), output_type = "city"), character(0))
})

test_that("airport_lookup gives the same result for a vector as for single values", {
  codes <- airports$IATA[airports$IATA != "\\N"][seq(1, 6000, by = 200)]
  for (output in c("name", "city", "ICAO")) {
    single <- vapply(codes, airport_lookup, character(1), "IATA", output, USE.NAMES = FALSE)
    expect_identical(airport_lookup(codes, "IATA", output), single)
  }
})

test_that("values without a match give NA and a warning in a vector", {
  expect_warning(result <- airport_lookup(c("LHR", "XXX", "ZZZZ"), output_type = "city"), "\"XXX\", \"ZZZZ\"")
  expect_equal(result, c("London", NA, NA))
  # Missing values are no reason for a warning
  expect_silent(result <- airport_lookup(c("LHR", NA, "\\N"), "IATA", "city"))
  expect_equal(result, c("London", NA, NA))
  # Bathurst Airport exists in Canada and in Australia
  expect_warning(result <- airport_lookup(c("Bathurst Airport", "London Heathrow Airport"), "name", "IATA"), "Bathurst")
  expect_equal(result, c(NA, "LHR"))
  expect_warning(airport_lookup(sprintf("Unknown %d", 1:12), "name", "IATA"), "and 2 more")
})

test_that("airport_lookup checks the types for a vector", {
  expect_error(airport_lookup(c("LHR", "CDG"), "invalid"), "Input type must be one of")
  expect_error(airport_lookup(c("LHR", "CDG"), output_type = "invalid"), "Output type must be one of")
  expect_error(airport_lookup(c("LHR", "CDG"), "IATA", "IATA"), "Nothing to do")
  expect_error(airport_lookup(c("LHR", "London Heathrow Airport")), "Output type needs to be specified")
})
