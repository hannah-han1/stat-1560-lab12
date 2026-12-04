library(tidyverse)
library(lubridate)
library(testthat)

source("~/Desktop/stat1560/Weekly Labs/stat-1560-lab12/bike-functions.R")

raw_bike <- read.csv("/Users/hannahhan/Desktop/stat1560/Data/sample_bike.csv")

bike <- clean_data(raw_bike)

rates <- estimate_arrival_rates(bike, 
                                '2022-02-15 00:00:00',
                                "2022-02-17 00:00:00")
arrivals <- simulate_arrivals(rates, '2022-02-15 00:00:00',
                              "2022-02-17 00:00:00")

stations <- unique(c(bike$start_station, bike$end_station))

placements <- create_placements(stations, rates, num_bikes = 500)

evaluate_placements(arrivals, placements)
