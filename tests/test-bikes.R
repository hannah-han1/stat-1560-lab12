library(tidyverse)
library(lubridate)
library(testthat)

source("~stat-1560-lab12/bike-functions.R")

# HELPER FUNCTIONS --------------------------------------------------------

# Creates a scenario for tests.
#   X=1: R -> A at 00:00 rebalance 1 bike at A
#   X=2: A -> B at 08:10-08:20
scenario <- function() {
  tibble(
    X = c(1,2),
    start_station = c("R", "A"),
    end_station = c("A", "B"),
    start_time = c(
      ymd_hms("2026-01-01 00:00:00", tz = "UTC"), 
      ymd_hms("2026-01-01 08:10:00", tz = "UTC")
      ),
    end_time = c(
      ymd_hms("2026-01-01 00:00:00", tz = "UTC"), 
      ymd_hms("2026-01-01 08:20:00", tz = "UTC")
    ))
}

# Makes a df with rates for hour 0 to 23 using origin, destination,
# and rate_by_hour as inputs 
mk_rates <- function(origin, destination, rate_by_hour) {
  data.frame(origin = origin, destination = destination,
             hour = 0:23, rate = rate_by_hour, stringsAsFactors = FALSE)
}

# TEST CREATE PLACEMENTS --------------------------------------------------

test_that("demand allocation is proportional when it divides exactly", {
  rates <- data.frame(origin = c("A", "A", "B", "C"),
                      destination = c("B", "C", "A", "A"),
                      rate = c(4, 2, 2, 1)) # totals A = 6, B = 2, C = 1
  p <- create_placements(c("A", "B", "C", "D"), rates, 9)
  
  # allocation is proportional and stations missing from rates get 
  # no demand-based bikes
  expect_equal(p$demand_based, c(6, 2, 1, 0))
})

# TEST CALCULATE AVAILABILITY -------------------------------------------------------
test_that("availability matches hand calculation", {
  ev <- create_events(scenario())
  ws <- ymd_hms("2026-01-01 00:00:00", tz = "UTC")
  we <- ymd_hms("2026-01-02 00:00:00", tz = "UTC")
  av <- calculate_availability(events = ev, 
                               stations = c("A", "B"), 
                               window_start = ws, 
                               window_end = we)
  
  a <- av[av$station == "A", ] # availability of station A
  b <- av[av$station == "B", ] # availability of station B
  
  # A
  # bike present hr 1-7
  expect_equal(a$availability[a$hour %in% 0:7], rep(1, 8))
  # bike present 10 of 60 minutes in hour 8
  expect_equal(a$availability[a$hour == 8], 10 / 60)
  # bike present gone for the rest of the hours
  expect_equal(a$availability[a$hour %in% 9:23], rep(0, 15))
  
  # B
  # bike present hr 1-7
  expect_equal(b$availability[b$hour %in% 0:7], rep(0, 8))
  # bike arrives 08:20 -> 40 of 60 minutes available in hour 8
  expect_equal(b$availability[b$hour == 8], 40 / 60)
  # bike present for the rest of the hours
  expect_equal(b$availability[b$hour %in% 9:23], rep(1, 15))
})

test_that("availability is averaged over days in the window", {
  ev <- create_events(scenario())
  ws <- ymd_hms("2026-01-01 00:00:00", tz = "UTC")
  we <- ymd_hms("2026-01-03 00:00:00", tz = "UTC")
  av <- calculate_availability(ev, c("A", "B"), ws, we)
  a <- av[av$station == "A", ]
  
  # day 1 has a bike until 08:10, day 2 never has one
  # we expect that availability at that hour is equal to
  # (minutes it was available that hour * 60) / (# days * 3600)
  expect_equal(a$availability[a$hour == 3], (60 * 60) / (2 * 3600))
  expect_equal(a$availability[a$hour == 8], (10 * 60) / (2 * 3600))
  expect_equal(a$availability[a$hour == 12], 0)
  
  #TODO: i left off 
  
  # TEST: a departure from an empty station warns and counts as unavailable
  # add an extra departure from station A
  ev_1 <- rbind(ev, data.frame(time = ymd_hms("2026-01-01 09:00:00", tz = "UTC"), 
                      station = "A", inventory_change = -1, priority=2))
  expect_warning(
    av <- calculate_availability(ev_1, c("A", "B"), ws, we),
    "Some station counts are negative"
  )
  expect_true(all(av$availability[(av$station == "A") & (av$hour >= 9)] == 0))
})

# ESTIMATE ARRIVAL RATES --------------------------------------------------

test_that("rate_filled = observed / availability, one-day window", {
  r <- estimate_arrival_rates(scenario(), "2026-01-01 00:00:00", 
                              "2026-01-02 00:00:00")
  
  expect_equal(nrow(r), 24) # one pair x 24 hours
  expect_true(all(r$origin == "A" & r$destination == "B"))
  
  h8 <- r[r$hour == 8, ]
  expect_equal(h8$departures, 1)
  expect_equal(h8$observed_rate, 1)
  expect_equal(h8$availability, 1 / 6)
  expect_equal(h8$rate, 6) # 1 / (1/6)

  # bike present all hour, no departures -> rate 0 (a real observation)
  h3 <- r[r$hour == 3, ]
  expect_equal(h3$observed_rate, 0)
  expect_equal(h3$rate, 0)
  
  # origin never has a bike at hour 12 -> availability 0 -> demand unobserved.
  # It is filled with the pair's mean over the observed hours:
  # hours 0-7 are 0, hour 8 is 6, hours 9-23 are unobserved -> 6 / 9 = 2/3.
  h12 <- r[r$hour == 12, ]
  expect_equal(h12$availability, 0)
  expect_equal(h12$rate, 2 / 3)
  
  expect_false(anyNA(r$rate))
  expect_true(all(is.finite(r$rate)))
})

test_that("days with no trips lower the observed rate and availability", {
  r <- estimate_arrival_rates(scenario(), 
                              "2026-01-01 00:00:00", 
                              "2026-01-03 00:00:00")
  h8 <- r[r$hour == 8, ]
  
  expect_equal(h8$observed_rate, 1 / 2) # 1 trip over 2 days
  expect_equal(h8$availability, 1 / 12) # 600 s available of 7200 s
  expect_equal(r$availability[r$hour == 3], 0.5)
  expect_equal(r$rate[r$hour == 3], 0)  # observed 0 / availability 0.5
  expect_equal(r$rate[r$hour == 12], 2 / 3)  # unobserved -> pair mean
})

test_that("estimate_arrival_rates inputs checks", {
  good <- scenario()
  
  bad <- good
  bad$start_station <- 1:2
  
  # station name is not a character type
  expect_error(estimate_arrival_rates(bad, "2026-01-01 00:00:00",
                                      "2026-01-02 00:00:00"),
               "character")
  
  # window start/end is not a whole day (aka time must be 00:00:00)
  expect_error(estimate_arrival_rates(good, "2026-01-01 00:00:00",
                                      "2026-01-01 12:00:00"),
               "whole number")                      
  expect_error(estimate_arrival_rates(good, "2026-01-01 00:30:00",
                                      "2026-01-02 00:30:00"),
               "on the hour")                       # not on the hour
  
  early <- good
  
  #start time is later than the end time
  early$end_time[2] <- early$start_time[2] - 60
  expect_error(estimate_arrival_rates(early, "2026-01-01 00:00:00",
                                      "2026-01-02 00:00:00"),
               "end_time")
  
  has_na <- good
  has_na$end_station[2] <- NA
  expect_error(estimate_arrival_rates(has_na, "2026-01-01 00:00:00",
                                      "2026-01-02 00:00:00"))
})


# SIMULATE ARRIVALS -------------------------------------------------------

test_that("zero rates produce no requests (with the right columns)", {
  set.seed(1)
  rates <- mk_rates("A", "B", rep(0, 24))
  arr <- simulate_arrivals(rates, "2026-01-01 00:00:00", "2026-01-02 00:00:00")
  expect_equal(nrow(arr), 0)
  expect_named(arr, c("origin", "destination", "arrival_time"))
  
  # TEST: a zero-length window produces no requests
  arr <- simulate_arrivals(rates, "2026-01-01 00:00:00", "2026-01-01 00:00:00")
  expect_equal(nrow(arr), 0)
})


test_that("arrivals only occur in hours with positive rate (thinning)", {
  set.seed(4)
  hourly <- rep(0, 24)
  hourly[6] <- 20 # rate is 0 at all hours but 5
  arr <- simulate_arrivals(mk_rates("A", "B", hourly),
                           "2026-01-01 00:00:00", "2026-01-02 00:00:00")

  expect_true(all(hour(arr$arrival_time) == 5))
  
  # TEST: mean simulated counts match expected counts
  
  # two pairs with constant rates 4/hr and 1/hr over a day -> 96 and 24
  rates <- rbind(mk_rates("A", "B", rep(4, 24)),
                  mk_rates("B", "A", rep(1, 24)))
  by_pair <- replicate(300, {
    a <- simulate_arrivals(rates, "2026-01-01 00:00:00", 
                           "2026-01-02 00:00:00")
    c(sum(a$origin == "A"), sum(a$origin == "B"))
  })
  expect_equal(rowMeans(by_pair)[1], 96, tolerance = 0.02)
  expect_equal(rowMeans(by_pair)[2], 24, tolerance = 0.04)
})


# EVALUATE PLACEMENTS -----------------------------------------------------

test_that("hand-traced requests, including empty origin and same-station trip", {
  placements <- data.frame(station = c("A", "B", "C"),
                           even = c(1, 1, 1),
                           demand_based = c(2, 1, 0))
  arrivals <- tibble(
    origin      = c("A", "A", "C", "B", "A"),
    destination = c("B", "B", "A", "B", "C"),
    times = ymd_hms(c("2026-01-01 08:00:00", "2026-01-01 08:01:00",
                      "2026-01-01 08:02:00", "2026-01-01 08:03:00",
                      "2026-01-01 08:04:00"), tz = "UTC")
  )
  res <- evaluate_placements(arrivals, placements)
  expect_equal(res$unserved_requests, c(1, 2))
  
  # inventories stay nonnegative
  expect_true(all(res$unserved_requests >= 0 & 
                    res$unserved_requests <= nrow(arrivals)))

  # served plus unserved equals total requests
  expect_true(all((res$unserved_requests +
                    res$served) == res$total_requests))
})
