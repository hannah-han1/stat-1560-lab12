# This R Script contains the functions for estimating arrival rates and 
# simulating arrivals.

#' CREATE EVENT TABLE HELPER
#' 
#'@description This function creates a events table based off of start_station,
#' start_time, end_station, and end_time. The change is + 1 for start stations
#' and -1 for end stations. 
#' @param data bike data
#' @return a df with X, event_type, time, station, inventory_change, and 
#' priority arranged based off of the priority and original row order
create_event_table <- function(data) {
  # enures all station labels are character types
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
    select(X, event_type, time, station, inventory_change, priority) %>%
    arrange(time, priority, X)
  
  return(event_table)
}

#' CALCULATE AVAILABILITY 
#' 
#' @description Calculates the hourly availability at each station based on
#' the fraction of the time that there is at least one bike available 
#' 
#' @param events (df) event_table from the create_event_table() function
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
  boundaries <- sort(unique(c(
    window_start,
    seq(ceiling_date(window_start, "hour"),
        window_end, by = "hour"),
    window_end
  )))
  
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
        station_events$change[station_events$time <= start]
      )
      
      # Events occurring during interval
      hour_events <- station_events %>%
        # filters to keep just the events during the interval
        filter(time > start, time < end) %>%
        # calculate the sum change for each time
        group_by(time) %>%
        summarise(change = sum(change), .groups = "drop")
      
      # Calculate time inventory is positive
      times <- c(start, hour_events$time, end)
      # 0 at the end bc endpoint is excluded
      changes <- c(hour_events$change, 0)
      
      # the number of bikes added including initial inventory excluding the 
      # end point
      inventory_levels <- inventory + cumsum(c(0, head(changes, -1)))
      
      # difference between 2nd and 1st, 3rd and 2nd etc
      # times[-length(times)] removes the element at the index length(times)
      durations <- as.numeric(
        difftime(times[-1], times[-length(times)], units = "secs")
      )
      
      # sum of the durations where the bike inventory at the station is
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
  availability %>%
    group_by(station, hour) %>%
    summarise(
      availability = sum(available_seconds) / sum(total_seconds),
      .groups = "drop"
    )
  return(availability)
}

#' ESTIMATING ARRIVAL RATES
#' 
#' @description Uses a bikeshare dataframe that has the columns 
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
#' @return Returns a dataframe that contains 1 row for each 
#' unique orgin and destination combination at hours 0-23 and 
#' the columns containing "observed_rate", "availability", and 
#' "rate". 
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # CHECK INPUTS
  if (!is.data.frame(data)) {
    stop("data must be a dataframe")
  }
  
  if (!all(c("start_station", "end_station",
             "start_time", "end_time") %in% names(data))) {
    stop("data must contain start_station, end_station, start_time, end_time")
  }
  
  if (!is.POSIXct(data$start_time) ||
      !is.POSIXct(data$end_time)) {
    stop("start_time and end_time must be POSIXct objects")
  }
  
  # CONVERT WINDOWS
  window_start <- as.POSIXct(window_start,
                             format = "%Y-%m-%d %H:%M:%S",
                             tz = attr(data$start_time, "tzone"))
  
  window_end <- as.POSIXct(window_end,
                           format = "%Y-%m-%d %H:%M:%S",
                           tz = attr(data$start_time, "tzone"))
  
  if (is.na(window_start) || is.na(window_end) ||
      window_start >= window_end) {
    stop("Invalid observation window")
  }
  
  # CREATE EVENTS AND STATION LIST
  bike <- data %>% arrange(start_time)
  events <- create_events(bike)
  
  stations <- unique(c(bike$start_station, bike$end_station))
  
  # CALCULATE OBSERVED ARRIVAL RATES (x)
  num_days <- as.numeric(
    difftime(window_end, window_start, units = "days")
  )
  
  rate_tab <- bike %>%
    filter(start_time >= window_start,
           start_time < window_end) %>%
    mutate(hour = hour(start_time)) %>%
    count(origin = start_station,
          destination = end_station,
          hour,
          name = "departures") %>%
    complete(
      origin,
      destination,
      hour = 0:23,
      fill = list(departures = 0)
    ) %>%
    mutate(observed_rate = departures / num_days)
  
  # CALCULATE AVAILABILITY (alpha)
  availability <- calculate_availability(
    events, stations, window_start, window_end
  )
  
  # COMBINE AND ADJUST RATES
  rate_tab <- rate_tab %>%
    left_join(
      availability,
      by = c("origin" = "station", "hour")
    ) %>%
    mutate(
      rate = ifelse(
        availability == 0,
        NA,
        observed_rate / availability
      )
    )
  
  return(as.data.frame(rate_tab))
}


#' SIMULATING ARRIVAL RATES FOR ORIGIN-DESTINATION
#' 
#' @description Uses output from the estimate_arrival_rates function
#' to simulate arrival times within a designated "start_time" and 
#' "end_time." 
#' 
#' @param rates Dataframe of observed rates, availability, and 
#' calculated expected rates for each unique origin-destination
#' pair at hours 0-23. Ideally, this is direct output from the
#' estimate_arrival_rates function. 
#' @param start_time Character string denoting the beginning of
#' the period over which we would like to simulate arrival times.
#' This must be formatted in a way that would allow it to be 
#' converted to a POSIXct object with structure "%H:%M:%S".
#' @param end_time Character string denoting the end of
#' the period over which we would like to simulate arrival times.
#' Arrivals will be generated up to this threshold, but not 
#' inclusive of it.
#' This must be formatted in a way that would allow it to be 
#' converted to a POSIXct object with structure "%H:%M:%S".
#' 
#' @return A dataframe containing arrival times, sorted 
#' closest to furthest from designated start time. It will
#' also contain the origin and destination of each arrival time.

simulate_arrivals <- function(rates, start_time, end_time) {
  
  # Initialize empty output
  arrival_tab <- data.frame(
    origin = rates$origin[FALSE],
    destination = rates$destination[FALSE],
    arrival_time = as.POSIXct(character(), tz = "")
  )
  
  if (end_time <= start_time) {
    return(arrival_tab)
  }
  
  # STEP 1: Impute missing rates
  sim_rates <- rates
  imputation_log <- list()
  
  for (i in seq_len(nrow(sim_rates))) {
    
    if (is.finite(sim_rates$rate[i])) next
    
    # Same OD pair, other hours
    other_rates <- rates$rate[
      rates$origin == rates$origin[i] &
        rates$destination == rates$destination[i] &
        is.finite(rates$rate)
    ]
    
    if (length(other_rates) > 0) {
      
      replacement <- mean(other_rates)
      
    } else {
      
      # Same origin and hour, other destinations
      other_rates <- rates$rate[
        rates$origin == rates$origin[i] &
          rates$hour == rates$hour[i] &
          is.finite(rates$rate)
      ]
      
      if (length(other_rates) > 0) {
        replacement <- mean(other_rates)
      } else {
        
        # Overall average for the same hour
        other_rates <- rates$rate[
          rates$hour == rates$hour[i] &
            is.finite(rates$rate)
        ]
        
        replacement <- if (length(other_rates) > 0) {
          mean(other_rates)
        } else {
          0
        }
      }
    }
    
    sim_rates$rate[i] <- replacement
    
    imputation_log[[length(imputation_log) + 1]] <-
      data.frame(
        origin = rates$origin[i],
        destination = rates$destination[i],
        hour = rates$hour[i],
        imputed_rate = replacement
      )
  }
  
  # STEP 2: Simulate arrivals for each OD pair
  arrival_list <- list()
  
  pairs <- unique(sim_rates[c("origin", "destination")])
  
  for (i in seq_len(nrow(pairs))) {
    
    pair_rates <- sim_rates[
      sim_rates$origin == pairs$origin[i] &
        sim_rates$destination == pairs$destination[i],
    ]
    
    max_rate <- max(pair_rates$rate)
    
    if (max_rate <= 0) next
    
    candidate_time <- start_time
    accepted_times <- as.POSIXct(character(), tz = "")
    
    # Generate candidate arrivals using exponential waiting times
    repeat {
      
      candidate_time <- candidate_time +
        rexp(1, rate = max_rate) * 3600
      
      if (candidate_time >= end_time) break
      
      # Determine the candidate's hour
      candidate_hour <- as.integer(
        format(candidate_time, "%H", tz = "")
      )
      
      actual_rate <- pair_rates$rate[
        pair_rates$hour == candidate_hour
      ]
      
      if (length(actual_rate) == 0) next
      
      # Accept or reject candidate using thinning
      if (runif(1) < actual_rate[1] / max_rate) {
        accepted_times <- c(accepted_times, candidate_time)
      }
    }
    
    # Save accepted arrivals
    if (length(accepted_times) > 0) {
      
      arrival_list[[length(arrival_list) + 1]] <-
        data.frame(
          origin = rep(pairs$origin[i], length(accepted_times)),
          destination = rep(pairs$destination[i], length(accepted_times)),
          arrival_time = accepted_times
        )
    }
  }
  
  # STEP 3: Combine arrivals
  if (length(arrival_list) > 0) {
    
    arrival_tab <- do.call(rbind, arrival_list)
    
    arrival_tab <- arrival_tab[
      order(arrival_tab$arrival_time),
    ]
    
    rownames(arrival_tab) <- NULL
  }
  
  attr(arrival_tab, "imputed_rates") <-
    if (length(imputation_log) > 0) {
      do.call(rbind, imputation_log)
    } else {
      data.frame()
    }
  
  return(arrival_tab)
}

