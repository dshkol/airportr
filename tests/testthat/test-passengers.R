test_that("airport_passengers has one plausible number per airport", {
  expect_named(airport_passengers, c("IATA", "Passengers", "Year"))
  expect_false(anyNA(airport_passengers))
  expect_false(anyDuplicated(airport_passengers$IATA) > 0)
  expect_true(all(airport_passengers$Passengers > 0))
  atlanta <- airport_passengers$Passengers[airport_passengers$IATA == "ATL"]
  expect_gt(atlanta, 9e7)
  expect_lt(atlanta, 1.3e8)
})

test_that("passengers = TRUE puts the busiest airport first", {
  expect_equal(city_airports("London", "GB", passengers = TRUE)$IATA[1], "LHR")
  expect_equal(airports_around(34.05, -118.24, 50, passengers = TRUE)$IATA[1], "LAX")
  near <- airports_near_airport("LGA", 50, passengers = TRUE)
  expect_equal(near$IATA[1:3], c("JFK", "EWR", "LGA"))
  known <- near$Passengers[!is.na(near$Passengers)]
  expect_equal(known, sort(known, decreasing = TRUE))
})

test_that("passengers = TRUE keeps all airports and adds two columns", {
  without <- airports_around(34.05, -118.24, 50)
  with <- airports_around(34.05, -118.24, 50, passengers = TRUE)
  expect_named(without, names(airports))
  expect_named(with, c(names(airports), "Passengers", "Passengers Year"))
  expect_setequal(with$ICAO, without$ICAO)
  # Airports without an IATA code have no number
  expect_true(all(is.na(with$Passengers[with$IATA == "\\N"])))
})
