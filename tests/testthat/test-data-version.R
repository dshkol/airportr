test_that("the option selects the previous data for all functions", {
  with_data("2019", {
    expect_equal(airport_lookup("AAP", output_type = "city"), "Houston")
    expect_equal(airport_detail("KIV")$IATA, "KIV")
    expect_equal(airport_lookup(c("KIV", "TAO"), output_type = "name"),
                 airports_2019$Name[match(c("KIV", "TAO"), airports_2019$IATA)])
    expect_error(airport_lookup("BER"), "Invalid IATA code")
    expect_error(airport_lookup("RMO"), "Invalid IATA code")
    expect_true("MXP" %in% city_airports("Milano")$IATA)
    expect_equal(airport_location("TAO")$Longitude, airports_2019$Longitude[match("TAO", airports_2019$IATA)])
    expect_true("SXF" %in% airports_near_airport("TXL")$IATA)
    expect_true("SXF" %in% airports_around(52.4, 13.5)$IATA)
    expect_error(airport_distance("BER", "LHR"), "invalid")
    expect_silent(airport_lookup("KIV"))
  })
})

test_that("the option can be a number, and other values are errors", {
  with_data(2019, {
    expect_equal(airport_lookup("AAP", output_type = "city"), "Houston")
  })
  with_data("2020", {
    expect_error(airport_lookup("YVR"), "airportr.data")
  })
})

test_that("a message says when a result differs from the previous data, once", {
  with_data(NULL, {
    expect_message(airport_lookup("AAP", output_type = "city"), "AAP: city was Houston")
    expect_silent(airport_lookup("aap", output_type = "city"))
    expect_message(airport_detail("KIV"), "IATA was KIV")
    expect_message(airport_location("TAO"), "TAO: location changed")
    expect_message(airport_distance("LHR", "HFE"), "HFE: location changed")
    expect_message(airport_lookup(c("YVR", "FRA", "JFK")), "FRA: name was .*JFK: name was")
    expect_message(city_airports("Milano"), "no longer found: Malpensa")
    expect_message(airports_around(49.2, -123), "added: .*more")
    expect_message(airports_near_airport("YVR"), "added: ")
  })
})

test_that("there is no message if the result is the same or the data is chosen", {
  with_data(NULL, {
    expect_silent(airport_lookup("YVR"))
    expect_silent(airport_lookup(c("YVR", "LHR"), output_type = "city"))
    expect_silent(airport_distance("KIV", "LHR")) # other code, same location
    expect_silent(airport_lookup("Oslo Lufthavn", "name", "IATA"))
    expect_silent(airport_location("BER")) # was not in the data
    expect_silent(airports_around(49.2, -123, distance = 10))
  })
  with_data("current", {
    expect_silent(airport_lookup("AAP"))
    expect_silent(airports_around(49.2, -123))
  })
})

test_that("the startup message depends on the option", {
  with_data(NULL, {
    expect_message(.onAttach(), "airports_2019", class = "packageStartupMessage")
  })
  with_data("2019", {
    expect_silent(.onAttach())
  })
})

test_that("both tables have the same columns", {
  expect_equal(lapply(airports_2019, class), lapply(airports, class))
  expect_true(all(airports_2019$Country %in% airports$Country))
})
