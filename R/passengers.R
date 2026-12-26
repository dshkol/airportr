# Add annual passenger numbers and sort by them, airports without a number last
add_passengers <- function(airports) {
  numbers <- airportr::airport_passengers
  row <- match(airports$IATA, numbers$IATA)
  airports$Passengers <- numbers$Passengers[row]
  airports$`Passengers Year` <- numbers$Year[row]
  airports[order(airports$Passengers, decreasing = TRUE), ]
}
