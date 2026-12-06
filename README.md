---
title: "README"
output: github_document
---

# Bike-Share Placement Simulation

## Project Overview

This project simulates a bike-share network to evaluate how the initial 
distribution of a fixed fleet of bikes affects the number of customer requests 
served.

Using bike trip data, the project estimates hourly origin-destination (OD) 
demand rates and simulates future bike requests using independent Nonhomogeneous 
Poisson Processes (NHPPs).

Two initial bike placement strategies are compared:

- **Even placement:** Distributes bikes as evenly as possible across stations.
- **Demand-based placement:** Allocates bikes based on estimated demand at each 
station.

The outcome is the number of unserved requests per day for each placement type. 
The analysis also calculates confidence intervals and conducts a paired t-test 
to evaluate differences between placement strategies.

## Required Packages

The project uses the following R packages: tidyverse, ggplot2, lubridate, 
testthat.

### Installing packages

Run the following command in R to install the required packages:

```r
install.packages(c(
  "tidyverse",
  "testthat",
  "ggplot2",
  "lubridate"
))
```

Load the packages:

```r
library(tidyverse)
library(testthat)
library(ggplot2)
library(lubridate)
```

## Data

The project uses a sample of bike-share trip data.

The dataset should contain the following columns:

| Column | Description |
|---|---|
| start_station | Origin station identifier |
| end_station | Destination station identifier |
| start_time | Trip departure timestamp |
| end_time | Trip arrival timestamp |

Timestamps should be stored or converted to POSIXct format.

The data cleaning function handles missing or invalid records and prepares the 
data for demand estimation.

Make sure `sample_bike.csv` is located inside the project's `data/` directory
before running the analysis. If using the original dataset from another 
directory, update the file path in `run_analysis.R` accordingly.

## Running the Tests

The test script is located at:

```text
tests/test_bikes.R
```

The tests using small test datasets with known expected outcomes.

To run the tests:

```r
source("bike_functions.R")
source("tests/test_bikes.R")
```

The tests evaluate the functions used to estimate demand, simulate arrivals, 
calculate station availability, create initial placements, and evaluate
placement performance.

## Running the Analysis

The main analysis script is:

```text
run_analysis.R
```

To run the full analysis:

```r
source("run_analysis.R")
```

The analysis performs the following steps:

1. **Load and clean data:** Imports historical trip data and prepares station 
identifiers and timestamps.
2. **Estimate demand:** Calculates hourly arrival rates for each 
origin-destination pair using historical trip data.
3. **Simulate arrivals:** Generates future customer requests using independent
NHPPs with hourly rates that repeat each day.
4. **Create initial placements:** Generates even and demand-based distributions
of the same fixed bike fleet.
5. **Evaluate placements:** Simulates customer requests under each placement 
strategy and tracks served and unserved requests.
6. **Summarize results:** Calculates average performance across simulation 
replications.
7. **Compare strategies:** Uses a paired t-test to compare unserved requests 
per day between the two placement strategies.

## Simulation Assumptions

The model uses the following assumptions:

- Arrival rates vary by hour and repeat daily.
- The total number of bikes is fixed across placement strategies.
- Both placement strategies experience the same simulated customer requests.
- Bikes are returned immediately after a simulated trip, rather than remaining 
unavailable during the trip.
- A request is served only if at least one bike is available at the origin 
station.
- Requests made when the origin station has no available bikes are counted as 
unserved.

## Output Files

Results are saved in the `output/` directory.

The analysis also returns:

- `table`: Summary statistics by placement.
- `test`: Results of the paired t-test.
- `plot`: The ggplot visualization.

## Recommendations

The paired t-test found a statistically significant difference in unserved 
requests between even and demand-based placement strategies 
(t = 3.11, p = 0.002). Even placement resulted in approximately 2.94 more 
unserved requests per day than demand-based placement, on average for 100 
simulations. The 95%confidence interval for the mean difference was 
[1.08, 4.81]. Therefore, demand-based placement is recommended because it 
significantly reduces the number of unserved requests compared to even placement.