library(dplyr)
library(lubridate)
library(readr)

# -----------------------------
# Load data
# -----------------------------
vehicle_state <- read_csv("vehicles.csv", col_types = cols(
  vehicle_id = col_character(),
  capacity = col_double(),
  initial_location_id = col_character(),
  avail_start_iso = col_character(),
  avail_end_iso = col_character(),
  turnaround_min = col_double(),
  maintenance_windows = col_character()
)) %>%
  mutate(
    current_location = initial_location_id,
    available_from = as.POSIXct(avail_start_iso, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC"),
    avail_end = as.POSIXct(avail_end_iso, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC"),
    schedule = list(NULL)
  )

requests_to_assign <- read_csv("requests.csv", col_types = cols(
  request_id = col_character(),
  origin_location_id = col_character(),
  dest_location_id = col_character(),
  earliest_pickup_iso = col_character(),
  latest_pickup_iso = col_character(),
  service_minutes = col_double(),
  num_passengers = col_double(),
  priority = col_double(),
  allow_pool = col_logical(),
  paired_return_id = col_character()
)) %>%
  mutate(
    earliest_pickup = as.POSIXct(earliest_pickup_iso, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC"),
    latest_pickup   = as.POSIXct(latest_pickup_iso,   format="%Y-%m-%dT%H:%M:%S%z", tz="UTC"),
    assigned = FALSE,
    assigned_vehicle = NA_character_,
    reason = NA_character_
  )


requests_to_assign <- subset(requests_to_assign,!requests_to_assign$origin_location_id==requests_to_assign$dest_location_id)
tt_lookup <- read_csv("TravelTimeMatrix.csv", col_types = cols(
  origin_id = col_character(),
  dest_id = col_character(),
  travel_time_minutes = col_double(),
  distance_km = col_double()
))

# -----------------------------
# Helper function
# -----------------------------
get_travel_minutes <- function(tt_lookup, from, to, default = 9999) {
  val <- tt_lookup %>% filter(origin_id == from & dest_id == to) %>% pull(travel_time_minutes)
  if (length(val) == 0) return(default)
  return(val)
}

# Use fixed assign_request_to_vehicle from previous fix
assign_request_to_vehicle <- function(vstate_row, req_row, tt_lookup) {
  v <- vstate_row
  r <- req_row
  
  travel_to_origin <- get_travel_minutes(tt_lookup, v$current_location, r$origin_location_id, default = 9999)
  arr_at_origin <- v$available_from + as.difftime(travel_to_origin, units = "mins")
  
  scheduled_start <- max(arr_at_origin, r$earliest_pickup)
  if (scheduled_start > r$latest_pickup) return(NULL)
  
  travel_origin_to_dest <- get_travel_minutes(tt_lookup, r$origin_location_id, r$dest_location_id, default = 9999)
  end_service <- scheduled_start + as.difftime(r$service_minutes + travel_origin_to_dest, units = "mins")
  
  turnaround_min <- ifelse(is.na(v$turnaround_min), 0, v$turnaround_min)
  new_vstate <- v
  new_vstate$current_location <- r$dest_location_id
  new_vstate$available_from <- end_service + as.difftime(turnaround_min, units = "mins")
  
  new_entry <- tibble(
    vehicle_id = v$vehicle_id,
    request_id = r$request_id,
    pickup_time = arr_at_origin,
    start_service = scheduled_start,
    end_service = end_service,
    origin = r$origin_location_id,
    dest = r$dest_location_id,
    travel_to_origin_min = travel_to_origin,
    travel_origin_to_dest_min = travel_origin_to_dest
  )
  
  if (!is.null(v$schedule[[1]])) {
    new_vstate$schedule <- list(bind_rows(v$schedule[[1]], new_entry))
  } else {
    new_vstate$schedule <- list(new_entry)
  }
  
  return(new_vstate)
}

# -----------------------------
# Greedy assignment loop
# -----------------------------
requests_to_assign <- requests_to_assign %>% arrange(desc(priority), earliest_pickup)

for (i in seq_len(nrow(requests_to_assign))) {
  req <- requests_to_assign[i, ]
  
  if (is.na(req$earliest_pickup) || is.na(req$latest_pickup)) {
    requests_to_assign$reason[i] <- "Bad times"
    next
  }
  
  candidates <- vehicle_state %>%
    rowwise() %>%
    mutate(
      travel_to_origin = get_travel_minutes(tt_lookup, current_location, req$origin_location_id, default = 9999),
      earliest_arrival = available_from + as.difftime(travel_to_origin, units="mins"),
      feasible = !is.na(avail_end) & (available_from <= avail_end) & (earliest_arrival <= req$latest_pickup)
    ) %>%
    ungroup() %>%
    mutate(cap_ok = capacity >= req$num_passengers) %>%
    filter(feasible, cap_ok) %>%
    arrange(earliest_arrival)
  
  assigned_flag <- FALSE
  
  if (nrow(candidates) == 0) {
    requests_to_assign$reason[i] <- "No feasible vehicle (capacity, availability, travel)"
    next
  }
  
  for (vidx in seq_len(nrow(candidates))) {
    vrow <- candidates[vidx, ]
    trial <- assign_request_to_vehicle(vrow, req, tt_lookup)
    if (!is.null(trial)) {
      original_vehicle <- vehicle_state %>% filter(vehicle_id == vrow$vehicle_id)
      if (trial$available_from <= original_vehicle$avail_end) {
        # commit assignment
        vehicle_state <- vehicle_state %>% mutate(
          current_location = ifelse(vehicle_id == vrow$vehicle_id, trial$current_location, current_location),
          available_from = ifelse(vehicle_id == vrow$vehicle_id, trial$available_from, available_from),
          schedule = ifelse(vehicle_id == vrow$vehicle_id, list(trial$schedule[[1]]), schedule)
        )
        requests_to_assign$assigned[i] <- TRUE
        requests_to_assign$assigned_vehicle[i] <- vrow$vehicle_id
        assigned_flag <- TRUE
        break
      }
    }
  }
  
  if (!assigned_flag) {
    if (is.na(requests_to_assign$reason[i])) {
      requests_to_assign$reason[i] <- "All candidates infeasible after sequencing"
    }
  }
}

# -----------------------------
# Export vehicle schedules
# -----------------------------
vehicle_schedule <- bind_rows(lapply(vehicle_state$schedule, function(x) if (!is.null(x)) x else NULL))
write_csv(vehicle_schedule, "vehicle_schedule.csv")

cat("✅ Vehicle scheduling completed. Schedule exported to vehicle_schedule.csv\n")
