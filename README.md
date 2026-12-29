# airportr
[![R-CMD-check](https://github.com/dshkol/airportr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dshkol/airportr/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/airportr)](https://cran.r-project.org/package=airportr)
[![CRAN_Downloads_Badge](https://cranlogs.r-pkg.org/badges/airportr)](https://cranlogs.r-pkg.org/badges/airportr)

This package uses open source airport data to provide tools to look up information, translate names and codes into other formats, as well as some basic calculation functions for measuring distances.

Check out the [airportr reference site](https://dshkol.github.io/airportr/index.html) for more details and examples. 

## Installation

```r
install.packages("airportr")
library(airportr)
```

Alternatively, the dev version can be installed from Github using devtools.
```r
# install.packages("devtools")
devtools::install_github("dshkol/airportr")
library(airportr)
```

## Example Usage: Lookup functions

This package is primarily to facilitate working with and translating structured airport data from one format into another. 

``` r
# Return an airport name given an IATA code
airport_lookup("YVR", input_type = "IATA", output_type = "name")
[1] "Vancouver International Airport"

# Return an airport IATA code given an airport name
airport_lookup("Vancouver International Airport", input_type = "name", output_type ="IATA")
[1] "YVR"

# If input type is not specified will try to guess
airport_lookup("YVR", output_type = "city")
[1] "Vancouver"

# Codes also work in lowercase
airport_lookup("yvr", output_type = "city")
[1] "Vancouver"

# Return all available details for an airport given an airport name, IATA code, or ICAO code
airport_detail("YVR")
# A tibble: 1 × 17
  `OpenFlights ID` Name         City  IATA  ICAO  Country `Country Code` Country Code (Alpha-…¹
             <dbl> <chr>        <chr> <chr> <chr> <chr>   <chr>          <chr>                 
1              156 Vancouver I… Vanc… YVR   CYVR  Canada  124            CA                    
# ℹ abbreviated name: ¹​`Country Code (Alpha-2)`
# ℹ 9 more variables: `Country Code (Alpha-3)` <chr>, Latitude <dbl>, Longitude <dbl>,
#   Altitude <dbl>, UTC <dbl>, DST <chr>, Timezone <chr>, Type <chr>, Source <chr>

airport_detail("CYVR")
# A tibble: 1 × 17
  `OpenFlights ID` Name         City  IATA  ICAO  Country `Country Code` Country Code (Alpha-…¹
             <dbl> <chr>        <chr> <chr> <chr> <chr>   <chr>          <chr>                 
1              156 Vancouver I… Vanc… YVR   CYVR  Canada  124            CA                    
# ℹ abbreviated name: ¹​`Country Code (Alpha-2)`
# ℹ 9 more variables: `Country Code (Alpha-3)` <chr>, Latitude <dbl>, Longitude <dbl>,
#   Altitude <dbl>, UTC <dbl>, DST <chr>, Timezone <chr>, Type <chr>, Source <chr>

# Return location of an airport given an ICAO code
airport_location("CYVR", input_type = "ICAO")
# A tibble: 1 × 2
  Latitude Longitude
     <dbl>     <dbl>
1     49.2     -123.

# Translate several codes at once
airport_lookup(c("YVR", "YYZ"), output_type = "city")
[1] "Vancouver" "Toronto"  

# Limit a city to one country, by name or ISO 3166-1 code
city_airports("London", "CA")$IATA
[1] "YXU"

# Display all airports serving a given city
city_airports("Vancouver")
# A tibble: 5 × 17
  `OpenFlights ID` Name         City  IATA  ICAO  Country `Country Code` Country Code (Alpha-…¹
             <dbl> <chr>        <chr> <chr> <chr> <chr>   <chr>          <chr>                 
1              156 Vancouver I… Vanc… "YVR" CYVR  Canada  124            CA                    
2             4107 Coal Harbou… Vanc… "\\N" CAQ3  Canada  124            CA                    
3             5500 Vancouver H… Vanc… "CXH" CYHC  Canada  124            CA                    
4            12090 Vancouver I… Vanc… "\\N" CAM9  Canada  124            CA                    
5            13022 Harbour (Pu… Vanc… "\\N" CBC7  Canada  124            CA                    
# ℹ abbreviated name: ¹​`Country Code (Alpha-2)`
# ℹ 9 more variables: `Country Code (Alpha-3)` <chr>, Latitude <dbl>, Longitude <dbl>,
#   Altitude <dbl>, UTC <dbl>, DST <chr>, Timezone <chr>, Type <chr>, Source <chr>
```
## Example Usage: Distance functions

This package also includes some convenience functions for working with distances between airports. 

```r
# Calculate distance between two airports in km
airport_distance("YVR","LHR")
[1] 7580.963
```
Another common airport-related task is to locate airports in the vicinity of a city or specified location. This is easy to implement with the `airports_near_airport()` and `airports_around()` functions. Both return the airports within a great circle radius in kilometres, 100 by default: 

```r
airports_near_airport("YEG")
# A tibble: 2 × 17
  `OpenFlights ID` Name         City  IATA  ICAO  Country `Country Code` Country Code (Alpha-…¹
             <dbl> <chr>        <chr> <chr> <chr> <chr>   <chr>          <chr>                 
1               49 Edmonton In… Edmo… YEG   CYEG  Canada  124            CA                    
2              165 Edmonton Ci… Edmo… YXD   CYXD  Canada  124            CA                    
# ℹ abbreviated name: ¹​`Country Code (Alpha-2)`
# ℹ 9 more variables: `Country Code (Alpha-3)` <chr>, Latitude <dbl>, Longitude <dbl>,
#   Altitude <dbl>, UTC <dbl>, DST <chr>, Timezone <chr>, Type <chr>, Source <chr>

airports_around(49.2,-123, distance = 20)
# A tibble: 5 × 17
  `OpenFlights ID` Name         City  IATA  ICAO  Country `Country Code` Country Code (Alpha-…¹
             <dbl> <chr>        <chr> <chr> <chr> <chr>   <chr>          <chr>                 
1              156 Vancouver I… Vanc… "YVR" CYVR  Canada  124            CA                    
2             5500 Vancouver H… Vanc… "CXH" CYHC  Canada  124            CA                    
3             7273 Boundary Ba… Boun… "YDT" CZBB  Canada  124            CA                    
4            12090 Vancouver I… Vanc… "\\N" CAM9  Canada  124            CA                    
5            13022 Harbour (Pu… Vanc… "\\N" CBC7  Canada  124            CA                    
# ℹ abbreviated name: ¹​`Country Code (Alpha-2)`
# ℹ 9 more variables: `Country Code (Alpha-3)` <chr>, Latitude <dbl>, Longitude <dbl>,
#   Altitude <dbl>, UTC <dbl>, DST <chr>, Timezone <chr>, Type <chr>, Source <chr>
```

## New data in version 0.3.0

The airports data is now based on OurAirports, which is updated every day. The previous data was from 2019. Some results differ, and the functions give a message when they do. Code that uses the `airports` table directly gets no message. To keep using the previous data:

```r
# All functions use the previous data
options(airportr.data = "2019")

# The table itself, for code that uses airportr::airports directly
airportr::airports_2019
```

To use the new data without messages, set `options(airportr.data = "current")`.

## Data and License

Software code is licensed under the MIT license. Airport data is from [OurAirports](https://ourairports.com/data/), which is in the public domain, and the [OpenFlights Airport Database](https://openflights.org/data#airport). Time zones are partly from the [Timezone Boundary Builder](https://github.com/evansiroky/timezone-boundary-builder). OpenFlights and the Timezone Boundary Builder make their data available under the [Open Database License](https://opendatacommons.org/licenses/odbl/1-0/), which also applies to the data in this package. A local copy of the license exists in the `inst/extdata` directory. 

OurAirports data comes with no guarantee of accuracy or fitness for use. Disclaimer on the data from OpenFlights:

> This data is not suitable for navigation. OpenFlights does not assume any responsibility whatsoever for its accuracy, and consequently assumes no liability whatsoever for results obtained or loss or damage incurred as a result of application of the data. OpenFlights expressly disclaims all warranties, expressed or implied, including but not limited to implied warranties of merchantability and fitness for any particular purpose.

