# Runs the full analysis: clean data -> estimate arrival rates -> place bikes
# -> simulate requests -> compare placements.

library(tidyverse)
library(lubridate)
library(tibble)
library(readr)
library(ggplot2)


# SETTINGS ----------------------------------------------------------------

FUNCTIONS_FILE <- 
  "~/Desktop/stat1560/Weekly Labs/stat-1560-lab12/bike-functions.R"
DATA_FILE      <- "data/sample_bike.csv" # raw trips
OUTPUT_DIR     <- "output"

# Window used to estimate rates: must start on the hour and be whole days
RATE_START <- "2022-02-15 00:00:00"
RATE_END   <- "2022-02-22 00:00:00"

# Window to simulate.
SIM_START <- "2026-01-01 00:00:00"
SIM_END   <- "2026-01-02 00:00:00"

NUM_BIKES <- 150      # bikes to place across the stations
N_SIMS    <- 300     # simulated replications
SEED      <- 1
CONF      <- 0.95


# SETUP -------------------------------------------------------------------

source(FUNCTIONS_FILE)

dir.create(OUTPUT_DIR, showWarnings = FALSE)

bike <- 
  read.csv("/Users/hannahhan/Desktop/stat1560/Weekly Labs/stat-1560-lab12/data/sample_bike.csv") %>% 
  clean_data()


# RUN ANALYSIS ------------------------------------------------------------
rates <- estimate_arrival_rates(bike, 
                                RATE_START,
                                RATE_END)

arrivals <- simulate_arrivals(rates, '2022-02-15 00:00:00',
                              "2022-02-17 00:00:00")

stations <- setdiff(unique(c(bike$start_station, bike$end_station)),"R")

placements <- create_placements(stations, rates, num_bikes = NUM_BIKES)

sims <- run_simulations(rates, placements, SIM_START, SIM_END,
                       n_sims = N_SIMS, seed = SEED)

summarize_placements(sims, conf_level = CONF, output_dir = OUTPUT_DIR)

print(placements)
