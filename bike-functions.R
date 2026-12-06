# This R Script contains the functions used to run an analysis on a bikes 
# data frame.

#' CLEAN DATA
#' 
#' @description Cleans our the raw bike data to be used for our analysis.
#' - converts start_station and end_station to characters
#' - converts start_time and end_time to be UTC time stamps
#' - stops if any of the values are NA, if a trip ends early and if 
#' there is a station with R as the start and end station
#' 
#' @param bikes_raw (df) The raw bikes df
#' 
#' @return (df) a cleaned bikes df
clean_data <- function(bike_raw) {
  bike <- bike_raw |>
    mutate(start_station = as.character(start_station),
           end_station = as.character(end_station),
           start_time = ymd_hms(start_time, tz = "UTC"),
           end_time = ymd_hms(end_time, tz = "UTC"))
  
  if (anyNA(bike)){
    stop("NA values in data")
  }
  if (!all(bike$end_time >= bike$start_time)){
    stop("Invalid start and end times")
  }
  if (any(bike$start_station == "R" & bike$end_station == "R")){
    stop("Invalid R to R trip")
  }
  
  return(bike)
}


#' CREATE PLACEMENTS
#' 
#' @description
#' Creates two initial bike placements:one with an even number of bikes at each 
#' station and one that has a demand-based allocation.
#' 
#' @param stations (list) the stations to place bikes in
#' @param rates (df) of the number rate of requests at each station
#' @param num_bikes (int) fleet size
#' 
#' @return (df) with two rows, the first one being the even allocation and the 
#' second being the one with a demand based allocation
create_placements <- function(stations, rates, num_bikes) {
  
  # Initializing variables
  num_stations <- length(stations)
  
  # 1. Even allocation
  base <- num_bikes %/% num_stations
  rem <- num_bikes %% num_stations
  
  even_bikes <- rep(base, num_stations)
  
  if (rem > 0) {
    even_bikes[1:rem] <- even_bikes[1:rem] + 1
  }
  
  # 2. Demand-based estimation
  station_demand <- rates %>%
    group_by(origin) %>%
    summarise(total_rate = sum(rate, na.rm = TRUE), .groups = "drop") %>%
    right_join(data.frame(station = stations), by = c("origin" = "station")) %>%
    mutate(total_rate = replace_na(total_rate, 0))
  
  # Calculate demand-based allocation
  exact_bikes <- if (sum(station_demand$total_rate) == 0) {
    even_bikes
  } else {
    num_bikes * station_demand$total_rate / sum(station_demand$total_rate)
  }
  
  demand_bikes <- floor(exact_bikes)
  
  # Distribute remaining bikes to stations with largest fractional remainders
  remaining <- num_bikes - sum(demand_bikes)
  
  if (remaining > 0) {
    order_remainders <- order(exact_bikes - demand_bikes, decreasing = TRUE)
    demand_bikes[order_remainders[seq_len(remaining)]] <-
      demand_bikes[order_remainders[seq_len(remaining)]] + 1
  }
  
  # 3. Combine allocations
  placements <- data.frame(
    station = stations,
    even = even_bikes,
    demand_based = demand_bikes
  )
  
  return(placements)
}

#' CREATE EVENT TABLE HELPER
#' 
#' @description This function creates a events table based off of start_station,
#' start_time, end_station, and end_time. The change is + 1 for start stations
#' and -1 for end stations. 
#' 
#' @param data bike data
#' 
#' @return a df with X, event_type, time, station, inventory_change, and 
#' priority arranged based off of the priority and original row order
create_events <- function(data) {
  data$start_station <- as.character(data$start_station)
  data$end_station <- as.character(data$end_station)
  
  event_table <- data %>%
    mutate(event_type = if_else(
      start_station == "R" | end_station == "R", "R", "C"
    )) %>%
    pivot_longer(
      cols = c(start_station, end_station, start_time, end_time),
      names_to = c("event", ".value"),
      names_pattern = "(start|end)_(station|time)"
    ) %>%
    filter(station != "R") %>%
    mutate(
      inventory_change = if_else(event == "start", -1, 1),
      priority = case_when(
        event_type == "R" & inventory_change == -1 ~ 4,
        event_type == "R" ~ 1,
        inventory_change == -1 ~ 2,
        TRUE ~ 3
      )
    ) %>%
    select(time, station, inventory_change, priority) %>%
    arrange(time, priority)
  
  return(event_table)
}

#' CALCULATE AVAILABILITY 
#' 
#' @description Calculates the hourly availability at each station based on
#' the fraction of the time that there is at least one bike available 
#' 
#' @param events (df) event_table from the create_events() function
#' @param stations (list) of the relevant stations
#' @param window_start (POSIXct) start of time window
#' @param window_end (POSIXct) end of time window
#' 
#' @return (df) with columns availability for each station at each hour of the
#' time interval 
calculate_availability <- function(events, stations,
                                   window_start, window_end) {
  
  # Split window into hourly intervals starting with the 
  # start_window and the next hour after that, continuing until
  # the window_end
  boundaries <- seq(window_start, window_end, by = "hour")
  
  # initialize availability df
  availability <- data.frame()
  
  # for each station  
  for (s in stations) {
    
    # get the events for that specific station
    station_events <- events %>%
      filter(station == s)
    
    # for each time 
    for (i in seq_len(length(boundaries) - 1)) {
      
      start <- boundaries[i]
      end <- boundaries[i + 1]
      
      # Inventory at beginning of interval
      # sums the changes for the times less than or equal to the start
      inventory <- sum(
        station_events$inventory_change[station_events$time <= start]
      )
      
      # Events occurring during interval
      hour_events <- station_events %>%
        # filters to keep just the events during the interval
        filter(time > start, time < end) %>%
        # calculate the sum change for each time
        group_by(time) %>%
        summarise(inventory_change = sum(inventory_change), .groups = "drop")
      
      # Calculate time inventory is positive
      times <- c(start, hour_events$time, end)
      # 0 at the end bc endpoint is excluded
      changes <- c(hour_events$inventory_change, 0)
      
      # the number of bikes added including initial inventory excluding the 
      # end point
      inventory_levels <- inventory + cumsum(c(0, head(changes, -1)))
      
      if (any(inventory_levels < 0)) {
        warning("Some station counts are negative (a bike left an empty ",
                "station)")
      }
      
      # difference between 2nd and 1st, 3rd and 2nd etc
      # times[-length(times)] removes the element at the index length(times)
      durations <- as.numeric(
        difftime(times[-1], times[-length(times)], units = "secs")
      )
      
      # sum of the duration where the bike inventory at the station is
      # greater than 0
      available_seconds <- sum(
        durations[inventory_levels > 0]
      )
      
      # bind info about availability at this time at this station to the 
      # availability df
      availability <- bind_rows(
        availability,
        data.frame(
          station = s,
          hour = hour(start),
          available_seconds = available_seconds,
          total_seconds = as.numeric(
            difftime(end, start, units = "secs")
          )
        )
      )
    }
  }
  
  # for each unique station and hour calculate availability 
  availability <- availability %>%
    group_by(station, hour) %>%
    summarise(
      availability = sum(available_seconds) / sum(total_seconds),
      .groups = "drop"
    )
  return(availability)
}

#' ESTIMATING ARRIVAL RATES
#' 
#' @description Uses a bikeshare data frame that has the columns 
#' "start_station", "end_station", "start_time", "end_time" and one
#' row per observation to calculate the per hour observed arrival rate,
#' the availability of bikes at each station, and the expected arrival
#' rate given these pieces of information. 
#' This information is returned in a dataframe that has 1 row 
#' for each unique orgin and destination combination at hours 0-23.
#' 
#' @param data This accepts a dataframe as input to iterate
#' through. In order for this function to work, it must have columns
#' "start_station", "end_station", "start_time", "end_time" and one row per 
#' observation. "start_time" must be stored as a POSIXct object.
#' @param window_start This is the beginning of the time frame
#' that we wish to calculate the arrival rate for. This must be
#' a character string that can be converted to a POSIXct object
#' using the format "%Y-%m-%d %H:%M:%S". 
#' If "data" has observations before "window_start," it will 
#' calculate the inventory with these in mind, however, it 
#' will not factor them into the arrival rates
#' @param window_end This is the end of the time frame
#' that we wish to calculate the arrival rate for. This must be
#' a character string that can be converted to a POSIXct object
#' using the format "%Y-%m-%d %H:%M:%S".
#' If "data" has observations after "window_end," it will not
#' count these for inventory or arrival rate.
#' 
#' @return Returns a data frame that contains 1 row for each 
#' unique origin and destination combination at hours 0-23 and 
#' the columns containing "observed_rate", "availability", and 
#' "rate". 
estimate_arrival_rates <- function(data, window_start, window_end) {
  # CHECK INPUTS
  needed <- c("start_station", "end_station","start_time","end_time")
  
  if (!all(needed %in% names(data))) {
    stop("Missing required columns")
  }
  
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("Stations must be character and times POSIXct; ",
         "clean the data first.")
  }
  bike <- data |> mutate(row = row_number()) # keep original row order
  if (anyNA(bike[needed])) {
    stop("Stations and times must not be missing.")
  }
  if (any(bike$end_time < bike$start_time)) {
    stop("Every end_time must be at or after its start_time.")
  }
  
  # CONVERT WINDOWS
  window_start <- as.POSIXct(window_start,
                             tz = "UTC")
  
  window_end <- as.POSIXct(window_end,
                           tz = "UTC")
  
  num_days <- as.numeric(
    difftime(window_end, window_start, units = "days")
  )
  
  if (is.na(num_days) || num_days < 1 || num_days != round(num_days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("The window must start on the hour and cover a whole number ",
         "of days.")
  }
  
  # CREATE EVENTS AND STATION LIST
  bike <- data %>% arrange(start_time)
  events <- create_events(bike)
  
  stations <- setdiff(unique(c(bike$start_station, bike$end_station)), "R")
  
  # CALCULATE OBSERVED ARRIVAL RATES (x)
  
  obs_rates <- bike %>%
    filter(
      start_station != "R",
      end_station != "R",
      start_time >= window_start,
      start_time < window_end
      )  %>%
    mutate(hour = hour(start_time)) %>%
    count(origin = start_station,
          destination = end_station,
          hour,
          name = "departures") %>%
    complete(
      nesting(origin, destination),
      hour = 0:23,
      fill = list(departures = 0)
    ) %>%
    mutate(observed_rate = departures / num_days)
  
  # CALCULATE AVAILABILITY (alpha)
  availability <- calculate_availability(
    events, stations, window_start, window_end
  )
  
  # COMBINE AND ADJUST RATES
  # NA RATES
  # NA means the origin never had a bike in that hour (availability 0), so 
  # demand could not be observed; it does NOT mean zero demand. Each NA
  # gets the mean of that pair's adjusted hourly
  # rates (0 if the pair has no observed hour at all).

  adj_rates <- obs_rates %>%
    left_join(
      availability,
      by = c("origin" = "station", "hour")
    ) %>%
    mutate(rate = if_else(!is.na(availability) & availability > 0,
                          observed_rate / availability,
                          NA)) %>% 
    group_by(origin, destination) %>%
    mutate(pair_avg = if (all(is.na(rate))) 0 else mean(rate, na.rm = TRUE),
           rate = ifelse(is.na(rate), pair_avg, rate)) %>% 
    ungroup() %>%
    select(-pair_avg) 
  
  stopifnot(!anyNA(adj_rates$rate))
  
  return(as.data.frame(adj_rates))
}

#' SIMULATING ARRIVAL RATES FOR ORIGIN-DESTINATION
#' 
#' @description Uses output from the estimate_arrival_rates function
#' to simulate arrival times within a designated "start_time" and 
#' "end_time." 
#' 
#' @param rates Data frame of observed rates, availability, and 
#' calculated expected rates for each unique origin-destination
#' pair at hours 0-23. Ideally, this is direct output from the
#' estimate_arrival_rates function. 
#' @param start_time Character string denoting the beginning of
#' the period over which we would like to simulate arrival times.
#' This must be formatted in a way that would allow it to be 
#' converted to a POSIXct object with structure ""2026-01-01 00:00:00"".
#' @param end_time Character string denoting the end of
#' the period over which we would like to simulate arrival times.
#' Arrivals will be generated up to this threshold, but not 
#' inclusive of it.
#' This must be formatted in a way that would allow it to be 
#' converted to a POSIXct object with structure ""2026-01-01 00:00:00"".
#' 
#' @return A data frame containing arrival times, sorted 
#' closest to furthest from designated start time. It will
#' also contain the origin and destination of each arrival time.
simulate_arrivals <- function(rates, start_time, end_time) {
  
  # CHECK THE INPUT
  needed <- c("origin", "destination", "hour", "rate")
  if (!all(needed %in% names(rates))) {
    stop("`rates` must have columns: ", paste(needed, collapse = ", "))
  }
  if (any(rates$rate < 0, na.rm = TRUE)) stop("Rates cannot be negative.")
  if (!all(rates$hour %in% 0:23)) stop("`hour` must be between 0 and 23.")
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (is.na(total_hours) || total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  
  # PREPARE EMPTY TABLE WITH THE RIGHT STRUCTURE
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  pairs <- distinct(rates, origin, destination)
  for (k in seq_len(nrow(pairs))) {
    pair <- rates |>
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    # the pair's 24 hourly rates (position 1 = hour 0, ..., 24 = hour 23)
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    hourly[is.na(hourly)] <- 0
    M <- max(hourly)
    if (M == 0) next # means there were no arrivals for this pair
    # candidates from a constant-rate process with rate M: add exponential
    # waiting times (in hours) until we pass the end of the window
    candidates <- c()
    t <- 0
    repeat {
      t <- t + rexp(1, rate = M)
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    if (length(candidates) == 0) next
    times <- start_time + candidates * 3600 # hours -> seconds
    # thinning: keep a candidate in hour h with probability hourly[h] / M
    accept_prob <- hourly[hour(times) + 1] / M
    keep <- runif(length(times)) < accept_prob
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    arrivals <- bind_rows(arrivals, new_arrivals)
  }

    arrivals <- arrange(arrivals, arrival_time)
  return(arrivals)
}

#' EVALUATE PLACEMENTS
#' 
#' @description Based off of simulated requests and two types of 
#' initial placements. This function compares the number of mean unserved 
#' requests per day. 
#' 
#' @param arrivals (df) from the simulate arrivals function
#' @param placements (df) from the create placements function
#' @param num_days (int) the number of days in the window of investigation
#' 
#' @return The number of requests not served for a even allocation and a
#' demand based allocation. 
evaluate_placements <- function(arrivals, placements, num_days = 1) {
  
  o <- match(arrivals$origin, placements$station)
  d <- match(arrivals$destination, placements$station)
  if (anyNA(c(o, d))) {
    stop("Arrivals contain stations that are not in `placements`.")
  }
  
  # Number of unserved requests when starting from `inventory`
  count_unserved <- function(inventory) {
    unserved <- 0
    for (i in seq_along(o)) {
      if (inventory[o[i]] > 0) {
        inventory[o[i]] <- inventory[o[i]] - 1
        inventory[d[i]] <- inventory[d[i]] + 1
      } else {
        unserved <- unserved + 1
      }
    }
    unserved
  }
  
  total <- nrow(arrivals)
  unserved <- c(count_unserved(placements$even),
                count_unserved(placements$demand_based))

  # Return results
  evaluation <- data.frame(
    placement = c("even", "demand_based"),
    unserved_requests = unserved,
    served = total - unserved,
    total_requests = total,
    unserved_per_day = unserved / num_days
  )
}

#' RUN SIMULATIONS
#'
#' @description Simulates `n_sims` sets of requests and evaluates both
#' placements on each one, so both see identical requests.
#'
#' @param rates output of estimate_arrival_rates() (needs a `rate` column)
#' @param placements output of create_placements()
#' @param start_time,end_time simulation window, as in simulate_arrivals()
#' @param n_sims number of replications
#' @param seed optional seed
#'
#' @return (df) evaluate_placements() output for each replication, plus `sim`.
run_simulations <- function(rates, placements, start_time, end_time,
                            n_sims = 500, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  num_days <- as.numeric(difftime(as.POSIXct(end_time, tz = "UTC"),
                                  as.POSIXct(start_time, tz = "UTC"),
                                  units = "days"))
  bind_rows(lapply(seq_len(n_sims), function(i) {
    arrivals <- simulate_arrivals(rates, start_time, end_time)
    mutate(evaluate_placements(arrivals, placements, num_days), sim = i)
  }))
}
  

#' SUMMARIZE PLACEMENTS
#'
#' @description Summary table and paired test of the two placements across
#' replications. The confidence intervals describe simulation uncertainty in
#' the model's mean unserved requests per day; they shrink as `n_sims` grows.
#'
#' @param sims (df) output of run_simulations()
#' @param conf_level confidence level for the intervals and the test
#' @param output_dir folder for summary_table.csv and unserved_by_placement.png
#' 
#' @return list with
#'   `table` per placement: mean served and unserved requests per replication,
#'           % unserved, and mean unserved per day with its t-based CI
#'   `test`  paired t-test of unserved per day (even vs demand_based); a
#'           positive mean difference means demand_based leaves fewer unserved
summarize_placements <- function(sims, conf_level = 0.95, output_dir) {
  
  table <- sims %>%
    group_by(placement) %>%
    summarise(
      n_sims = n_distinct(sim),
      mean_unserved = mean(unserved_requests),
      mean_unserved_per_day = mean(unserved_per_day),
      margin = qt(1 - (1 - conf_level) / 2, n() - 1) *
        sd(unserved_per_day) / sqrt(n()),
      ci_low = mean_unserved_per_day - margin,
      ci_high = mean_unserved_per_day + margin,
      .groups = "drop"
    ) %>%
    select(-margin)

  
  # Both placements see the same requests, so compare them as pairs
  wide <- sims %>%
    select(sim, placement, unserved_per_day) %>%
    pivot_wider(names_from = placement, values_from = unserved_per_day)
  
  test <- t.test(wide$even, wide$demand_based, paired = TRUE,
                 conf.level = conf_level)
  
  # plot
  plot <- ggplot(table, aes(x = placement,
                            y = mean_unserved_per_day)) +
    geom_col(fill = "blue", color = "lightblue") +
    geom_errorbar(
      aes(ymin = ci_low, ymax = ci_high),
      width = 0.2
    ) +
    labs(
      x = "Initial placement",
      y = "Mean unserved requests per day",
      title = "Unserved requests by placement",
      subtitle = paste0(
        n_distinct(sims$sim),
        " simulated replications; ",
        conf_level * 100,
        "% confidence intervals"
      )
    ) +
    theme_minimal()
  
  
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  write.csv(table, file.path(output_dir, "summary_table.csv"),
            row.names = FALSE)
  ggsave(file.path(output_dir, "unserved_by_placement.png"), plot,
         width = 6, height = 4, dpi = 300)
  
  list(table = table,
       test = test, 
       plot = plot)
}
