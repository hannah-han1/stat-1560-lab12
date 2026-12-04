library(tidyverse)
library(lubridate)
library(testthat)

source("~/Desktop/stat1560/Weekly Labs/stat-1560-lab12/bike-functions.R")


# HELPER FUNCTIONS --------------------------------------------------------

# creates a small trip data frame
mk_trips <- function(X, s, e, st, et) {
  data.frame(
    X = X,
    start_station = s,
    end_station = e,
    start_time = ymd_hms(st, tz = "UTC"),
    end_time = ymd_hms(et, tz = "UTC"),
    stringsAsFactors = FALSE
  )
}

# creates a small arrivals tibble
mk_arrivals <- function(origin, destination, times) {
  tibble(origin = origin, destination = destination,
         arrival_time = ymd_hms(times, tz = "UTC"))
}

# Uses the mk_trips() function to create a scenario for rate/availability tests.
#   X=1: R -> A at 00:00 rebalance 1 bike at A
#   X=2: A -> B at 08:10-08:20
scenario <- function() {
  mk_trips(
    X = 1:2,
    s = c("R", "A"),
    e = c("A", "B"),
    st = c("2026-01-01 00:00:00", "2026-01-01 08:10:00"),
    et = c("2026-01-01 00:00:00", "2026-01-01 08:20:00")
  )
}

# TEST CREATE PLACEMENTS --------------------------------------------------

test_that("demand allocation is proportional when it divides exactly", {
  rates <- data.frame(origin = c("A", "A", "B", "C"),
                      destination = c("B", "C", "A", "A"),
                      rate = c(4, 2, 2, 1))   # totals A = 6, B = 2, C = 1
  p <- create_placements(c("A", "B", "C"), rates, 9)
  expect_equal(p$demand_based, c(6, 2, 1))
})

test_that("stations missing from rates (or with NA rates) get no demand bikes", {
  rates <- data.frame(origin = c("A", "B", "B"), rate = c(2, 2, NA))
  p <- create_placements(c("A", "B", "C"), rates, 8)
  expect_equal(p$demand_based[p$station == "C"], 0)
  expect_equal(sum(p$demand_based), 8)
})


# TEST CALCULATE AVAILABILITY -------------------------------------------------------
test_that("availability matches hand calculation", {
  ev <- create_events(scenario())
  ws <- ymd_hms("2026-01-01 00:00:00", tz = "UTC")
  we <- ymd_hms("2026-01-02 00:00:00", tz = "UTC")
  av <- calculate_availability(ev, c("A", "B"), ws, we)
  
  expect_equal(nrow(av), 48)
  a <- av[av$station == "A", ]
  b <- av[av$station == "B", ]
  
  # A: bike present until 08:10 -> 10 of 60 minutes available in hour 8
  expect_equal(a$availability[a$hour %in% 0:7], rep(1, 8))
  expect_equal(a$availability[a$hour == 8], 10 / 60)
  expect_equal(a$availability[a$hour %in% 9:23], rep(0, 15))
  
  # B: bike arrives 08:20 -> 40 of 60 minutes available in hour 8
  expect_equal(b$availability[b$hour %in% 0:7], rep(0, 8))
  expect_equal(b$availability[b$hour == 8], 40 / 60)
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
})

test_that("a departure from an empty station warns and counts as unavailable", {
  trips <- mk_trips(1, "A", "B", "2026-01-01 08:00:00", "2026-01-01 08:30:00")
  ev <- create_events(trips)
  ws <- ymd_hms("2026-01-01 00:00:00", tz = "UTC")
  we <- ymd_hms("2026-01-02 00:00:00", tz = "UTC")
  
  expect_warning(
    av <- calculate_availability(ev, c("A", "B"), ws, we),
    "Some station counts are negative"
  )
  
  expect_true(all(av$availability[av$station == "A"] == 0))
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
  browser()
  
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

