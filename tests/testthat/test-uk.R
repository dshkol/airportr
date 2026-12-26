test_that("city_airports accepts UK for the United Kingdom", {
  expect_identical(city_airports("London", "UK"), city_airports("London", "GB"))
  expect_identical(city_airports("London", "uk"), city_airports("London", "United Kingdom"))
})
