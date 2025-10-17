# =========================================================
# R SCRIPT: generate_inputs.R
# Creates symbolic CSVs for VIP transport optimization
# =========================================================

library(dplyr)
library(lubridate)
library(geosphere)

set.seed(100)  # reproducibility

# ----- Cars -----

# Define vehicle parameters
vehicles <- data.frame(
  vehicle_id = paste0("car", 1:6),
  capacity = c(1, 1, 1, 1, 1, 1),
  initial_location_id = rep("loc1", 6),
  avail_start_iso = c(
    "2025-10-17T06:00:00-04:00",
    "2025-10-17T06:00:00-04:00",
    "2025-10-17T08:00:00-04:00",
    "2025-10-17T07:00:00-04:00",
    "2025-10-17T06:00:00-04:00",
    "2025-10-17T06:00:00-04:00"
  ),
  avail_end_iso = c(
    "2025-10-17T22:00:00-04:00",
    "2025-10-17T22:00:00-04:00",
    "2025-10-17T20:00:00-04:00",
    "2025-10-17T23:00:00-04:00",
    "2025-10-17T22:00:00-04:00",
    "2025-10-17T22:00:00-04:00"
  ),
  turnaround_min = c(10, 10, 15, 10, 10, 10),
  maintenance_windows = c("", "", "", "", "", ""),  # leave empty if no maintenance
  stringsAsFactors = FALSE
)

# Save to CSV

write.csv(vehicles, "Vehicles.csv", row.names = FALSE)

# ----- Locations -----
locations <- data.frame(
  location_id = paste0("loc", 1:10),
  name= rep("Location Name", 10),
  lat = runif(10, 40.60, 40.80),
  lon = runif(10, -74.00, -73.70),
  address=rep("address", 10)
)
write.csv(locations, "Locations.csv", row.names = FALSE)

# ----- Trip Requests -----
set.seed(101)

# Define parameters
num_requests <- 50
location_ids <- unique(locations$location_id)

# Generate requests
requests <- tibble(
  request_id = paste0("R", sprintf("%03d", 1:num_requests)),
  origin_location_id = sample(location_ids, num_requests, replace = TRUE),
  dest_location_id = sample(location_ids, num_requests, replace = TRUE),
  earliest_pickup_iso = as.POSIXct("2025-10-17 06:00:00", tz = "UTC") + minutes(sample(0:600, num_requests, replace = TRUE)),
  service_minutes = sample(15:60, num_requests, replace = TRUE),
  num_passengers = rep(1, num_requests),
  priority = sample(1:5, num_requests, replace = TRUE),           # 1=highest, 5=lowest
  allow_pool = sample(c(FALSE), num_requests, replace = TRUE),
  paired_return_id = NA_character_
)

# Compute latest_pickup_iso (earliest + 30 mins buffer)
requests <- requests %>%
  mutate(
    latest_pickup_iso = earliest_pickup_iso + minutes(30),
    earliest_pickup_iso = format(earliest_pickup_iso, "%Y-%m-%dT%H:%M:%S%z"),
    latest_pickup_iso = format(latest_pickup_iso, "%Y-%m-%dT%H:%M:%S%z")
  )

# Save CSV

cat("✅ requests.csv generated successfully with", nrow(requests), "rows.\n")
write.csv(requests, "Requests.csv", row.names = FALSE)

# ----- Travel Time Matrix -----
n <- nrow(locations)

# Define locations
location_ids <- unique(locations$location_id)

# Create all possible origin-destination pairs (excluding same-location)
travel_time_matrix <- expand.grid(
  origin_id = location_ids,
  dest_id = location_ids,
  stringsAsFactors = FALSE
) %>%
  filter(origin_id != dest_id)

# Generate random travel times (in minutes) between 5 and 40 mins
# and random distances between 2 and 30 km — you can edit these manually later
set.seed(123)
travel_time_matrix <- travel_time_matrix %>%
  mutate(
    travel_time_minutes = sample(5:40, n(), replace = TRUE),
    distance_km = round(runif(n(), 2, 30), 1)
  )

# Save to CSV
write.csv(travel_time_matrix, "TravelTimeMatrix.csv", row.names = FALSE)

cat("✅ TravelTimeMatrix.csv generated successfully with", nrow(travel_time_matrix), "rows.\n")
