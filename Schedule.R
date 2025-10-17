# vip_scheduler_greedy.R
# Greedy scheduler for VIP vehicle allocation (no pooling)
# Requirements: install.packages(c("readr","dplyr","lubridate","tibble","ggplot2","stringr"))
rm(list = ls())
library(readr)
library(dplyr)
library(lubridate)
library(tibble)
library(ggplot2)
library(stringr)

setwd("C:/Users/Admin/Documents/Ranjan/")

# ---- Configuration ----
vehicles_file <- "Vehicles.csv"
locations_file <- "Locations.csv"
ttm_file <- "TravelTimeMatrix.csv"  # travel time minutes
requests_file <- "Requests.csv"

output_schedule <- "Schedule.csv"
output_unassigned <- "Unassigned_Requests.csv"
gantt_png <- "vehicle_gantt.png"

# ---- Helpers ----
# safe parsing of ISO datetimes (preserves tz offset if present)
parse_iso <- function(x) {
  # lubridate's ymd_hms is forgiving; try several formats
  lubridate::ymd_hms(x, tz = "UTC", quiet = TRUE) %>%
    { ifelse(is.na(.), lubridate::ymd_hm(x, tz = "UTC", quiet = TRUE), .) } %>%
    as.POSIXct(origin="1970-01-01", tz="UTC")
}
# For convenience, convert parsed times back to the string in local timezone if needed
fmt_iso <- function(t) {
  if (is.na(t)) return(NA_character_)
  format(t, "%Y-%m-%dT%H:%M:%S%z")
}

# travel time lookup: origin,dest -> minutes
make_tt_lookup <- function(tt_df) {
  # create named matrix/dictionary for quick lookup
  with(tt_df, {
    key <- paste(origin_id, dest_id, sep = "||")
    v <- travel_time_minutes
    names(v) <- key
    v
  })
}

get_travel_minutes <- function(lookup, origin, dest, default = 9999) {
  key <- paste(origin, dest, sep = "||")
  if (key %in% names(lookup)) return(as.numeric(lookup[[key]]))
  # fallback: if origin == dest -> 0
  if (origin == dest) return(0)
  # else default large travel time
  return(default)
}

# ---- Read data ----
vehicles <- read_csv(vehicles_file, col_types = cols(
  vehicle_id = col_character(),
  capacity = col_double(),
  initial_location_id = col_character(),
  avail_start_iso = col_character(),
  avail_end_iso = col_character(),
  turnaround_min = col_double(),
  maintenance_windows = col_character()
))

locations <- read_csv(locations_file, col_types = cols(
  location_id = col_character(),
  name = col_character(),
  lat = col_double(),
  lon = col_double(),
  address = col_character()
))

ttm <- read_csv(ttm_file, col_types = cols(
  origin_id = col_character(),
  dest_id = col_character(),
  travel_time_minutes = col_double(),
  distance_km = col_double()
))

requests <- read_csv(requests_file, col_types = cols(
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
))

# ---- Preprocess times and lookup creation ----
# parse times (we keep as POSIXct in UTC for arithmetic)
vehicles <- vehicles %>%
  mutate(avail_start = ymd_hms(avail_start_iso, quiet = TRUE),
         avail_end   = ymd_hms(avail_end_iso, quiet = TRUE))

# fallback if ymd_hms failed (try ymd_hm)
idx_na <- which(is.na(vehicles$avail_start) & !is.na(vehicles$avail_start_iso))
if (length(idx_na) > 0) {
  vehicles$avail_start[idx_na] <- ymd_hm(vehicles$avail_start_iso[idx_na], quiet = TRUE)
}
idx_na2 <- which(is.na(vehicles$avail_end) & !is.na(vehicles$avail_end_iso))
if (length(idx_na2) > 0) {
  vehicles$avail_end[idx_na2] <- ymd_hm(vehicles$avail_end_iso[idx_na2], quiet = TRUE)
}

requests <- requests %>%
  mutate(earliest_pickup = ymd_hms(earliest_pickup_iso, quiet = TRUE),
         latest_pickup   = ymd_hms(latest_pickup_iso, quiet = TRUE))

# fallback to ymd_hm if NA
r_idx_na <- which(is.na(requests$earliest_pickup) & !is.na(requests$earliest_pickup_iso))
if (length(r_idx_na) > 0) {
  requests$earliest_pickup[r_idx_na] <- ymd_hm(requests$earliest_pickup_iso[r_idx_na], quiet = TRUE)
}
r_idx_na2 <- which(is.na(requests$latest_pickup) & !is.na(requests$latest_pickup_iso))
if (length(r_idx_na2) > 0) {
  requests$latest_pickup[r_idx_na2] <- ymd_hm(requests$latest_pickup_iso[r_idx_na2], quiet = TRUE)
}

# travel time lookup
tt_lookup <- make_tt_lookup(ttm)

# ---- Initialize vehicle states ----
# Each vehicle has current_location, available_from (POSIXct), schedule (list)
vehicle_state <- vehicles %>%
  mutate(current_location = initial_location_id,
         available_from = avail_start) %>%
  rowwise() %>%
  mutate(schedule = list(tibble(
    vehicle_id = character(0),
    request_id = character(0),
    pickup_time = as.POSIXct(character(0)),
    start_service = as.POSIXct(character(0)),
    end_service = as.POSIXct(character(0)),
    origin = character(0),
    dest = character(0),
    travel_to_origin_min = double(0),
    travel_origin_to_dest_min = double(0)
  ))) %>%
  ungroup()

# Helper: update a vehicle state with an assignment
assign_request_to_vehicle <- function(vstate_row, req_row, tt_lookup) {
  v <- vstate_row
  r <- req_row
  
  # get travel minutes from vehicle current location to request origin
  travel_to_origin <- get_travel_minutes(tt_lookup, v$current_location, r$origin_location_id, default = 9999)
  
  # earliest vehicle arrival at origin (convert minutes to seconds)
  arr_at_origin <- v$available_from + as.difftime(travel_to_origin, units = "mins")
  
  # scheduled pickup must be between earliest and latest
  # convert req_row ISO strings to POSIXct if not already
  if (is.character(r$earliest_pickup)) r$earliest_pickup <- as.POSIXct(r$earliest_pickup, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC")
  if (is.character(r$latest_pickup))   r$latest_pickup <- as.POSIXct(r$latest_pickup, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC")
  
  scheduled_start <- max(arr_at_origin, r$earliest_pickup)
  if (scheduled_start > r$latest_pickup) {
    return(NULL)  # infeasible
  }
  
  # travel from origin to dest
  travel_origin_to_dest <- get_travel_minutes(tt_lookup, r$origin_location_id, r$dest_location_id, default = 9999)
  
  end_service <- scheduled_start + as.difftime(r$service_minutes + travel_origin_to_dest, units = "mins")
  
  # update vstate
  turnaround_min <- ifelse(is.na(v$turnaround_min), 0, v$turnaround_min)
  new_vstate <- v
  new_vstate$current_location <- r$dest_location_id
  new_vstate$available_from <- end_service + as.difftime(turnaround_min, units = "mins")
  
  # append to schedule tibble
  new_entry <- tibble(
    vehicle_id = v$vehicle_id,
    request_id = r$request_id,
    pickup_time = as.POSIXct(arr_at_origin, origin="1970-01-01", tz="UTC"),
    start_service = as.POSIXct(scheduled_start, origin="1970-01-01", tz="UTC"),
    end_service = as.POSIXct(end_service, origin="1970-01-01", tz="UTC"),
    origin = r$origin_location_id,
    dest = r$dest_location_id,
    travel_to_origin_min = travel_to_origin,
    travel_origin_to_dest_min = travel_origin_to_dest
  )
  
  # combine with existing schedule safely
  if (!is.null(v$schedule[[1]])) {
    new_vstate$schedule <- list(bind_rows(v$schedule[[1]], new_entry))
  } else {
    new_vstate$schedule <- list(new_entry)
  }
  
  return(new_vstate)
}


# ---- Greedy assignment loop ----
# Order requests by priority desc, then earliest_pickup asc (higher priority first)
requests_to_assign <- requests_to_assign %>%
  mutate(
    earliest_pickup = as.POSIXct(earliest_pickup, format="%Y-%m-%dT%H:%M:%S%z", tz="UTC"),
    latest_pickup   = as.POSIXct(latest_pickup,   format="%Y-%m-%dT%H:%M:%S%z", tz="UTC")
  )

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
      earliest_arrival = available_from + as.difftime(travel_to_origin, units = "mins"),
      feasible = !is.na(avail_end) & (available_from <= avail_end) & (earliest_arrival <= req$latest_pickup)
    ) %>%
    ungroup() %>%
    mutate(cap_ok = capacity >= req$num_passengers) %>%
    filter(feasible, cap_ok) %>%
    arrange(earliest_arrival)
  
  assigned_flag <- FALSE
  
  if (nrow(candidates) == 0) {
    # no vehicle feasible
    requests_to_assign$reason[i] <- "No feasible vehicle (capacity, availability or travel time)"
    next
  }
  # try candidates in order
  for (vidx in seq_len(nrow(candidates))) {
    vrow <- candidates[vidx, ]
    trial <- assign_request_to_vehicle(vrow, req, tt_lookup)
    if (!is.null(trial)) {
      # check vehicle avail_end constraint
      # ensure trial$available_from <= vehicle avail_end
      original_vehicle <- vehicle_state %>% filter(vehicle_id == vrow$vehicle_id)
      if (trial$available_from <= original_vehicle$avail_end) {
        # commit assignment: replace vehicle_state row
        vehicle_state <- vehicle_state %>% mutate(
          current_location = ifelse(vehicle_id == vrow$vehicle_id, trial$current_location, current_location),
          available_from = ifelse(vehicle_id == vrow$vehicle_id, trial$available_from, available_from),
          schedule = ifelse(vehicle_id == vrow$vehicle_id, list(trial$schedule[[1]]), schedule)
        )
        # update requests_to_assign
        requests_to_assign$assigned[i] <- TRUE
        requests_to_assign$assigned_vehicle[i] <- vrow$vehicle_id
        assigned_flag <- TRUE
        break
      } else {
        # not feasible due to shift end
        next
      }
    } else {
      next
    }
  } # end candidate loop
  if (!assigned_flag) {
    if (is.na(requests_to_assign$reason[i])) requests_to_assign$reason[i] <- "All candidates infeasible after sequencing"
  }
} # end requests loop

# ---- Build schedule and unassigned outputs ----
# Combine all vehicle schedules into one table
all_schedules <- bind_rows(lapply(vehicle_state$schedule, function(x) x)) %>%
  arrange(vehicle_id, start_service)

# Some vehicles may have empty schedule; ensure correct columns
if (nrow(all_schedules) == 0) {
  all_schedules <- tibble(vehicle_id=character(0), request_id=character(0),
                          pickup_time=as.POSIXct(character(0)), start_service=as.POSIXct(character(0)),
                          end_service=as.POSIXct(character(0)), origin=character(0), dest=character(0),
                          travel_to_origin_min=double(0), travel_origin_to_dest_min=double(0))
}

# Export Schedule.csv (formatted times)
schedule_out <- all_schedules %>%
  mutate(pickup_time_iso = format(pickup_time, "%Y-%m-%dT%H:%M:%S%z"),
         start_service_iso = format(start_service, "%Y-%m-%dT%H:%M:%S%z"),
         end_service_iso = format(end_service, "%Y-%m-%dT%H:%M:%S%z")) %>%
  select(vehicle_id, request_id, pickup_time_iso, start_service_iso, end_service_iso, origin, dest, travel_to_origin_min, travel_origin_to_dest_min)

write_csv(schedule_out, output_schedule)
cat("Wrote schedule to", output_schedule, "\n")

unassigned <- requests_to_assign %>%
  filter(!assigned) %>%
  select(request_id, origin_location_id, dest_location_id, earliest_pickup_iso, latest_pickup_iso, num_passengers, priority, reason)

write_csv(unassigned, output_unassigned)
cat("Wrote unassigned requests to", output_unassigned, "\n")

# ---- KPIs ----
num_requests <- nrow(requests)
num_served <- sum(requests_to_assign$assigned)
weighted_served <- sum(requests_to_assign$priority * as.numeric(requests_to_assign$assigned), na.rm=TRUE)
total_deadhead_min <- all_schedules %>% summarise(sum_travel_to_origin = sum(travel_to_origin_min, na.rm=TRUE)) %>% pull(sum_travel_to_origin)
vehicle_util <- vehicle_state %>%
  rowwise() %>%
  mutate(active_min = if (nrow(schedule[[1]])==0) 0 else sum(as.numeric(difftime(schedule[[1]]$end_service, schedule[[1]]$start_service, units="mins")), na.rm=TRUE)) %>%
  ungroup()

cat("===== KPIs =====\n")
cat("Total requests:", num_requests, "\n")
cat("Served requests:", num_served, "\n")
cat("Weighted served (priority sum of served):", weighted_served, "\n")
cat("Total deadhead (travel-to-origin) minutes:", total_deadhead_min, "\n")
cat("Per-vehicle active minutes:\n")
print(vehicle_util %>% select(vehicle_id, active_min))

# ---- Gantt plot ----
if (nrow(all_schedules) > 0) {
  gantt_df <- all_schedules %>%
    mutate(vehicle = vehicle_id,
           start = start_service,
           end = end_service,
           request = request_id)
  p <- ggplot(gantt_df, aes(x = start, xend = end, y = vehicle, yend = vehicle, color = vehicle)) +
    geom_segment(size = 6) +
    geom_text(aes(x = start + (end - start)/2, y = vehicle, label = request), color = "black", size = 3, vjust = 0.4) +
    labs(title = "Vehicle Schedule Gantt", x = "Time", y = "Vehicle") +
    theme_minimal() +
    theme(legend.position = "none")
  ggsave(gantt_png, p, width = 12, height = 4, dpi = 150)
  cat("Saved Gantt chart to", gantt_png, "\n")
} else {
  cat("No schedule entries to plot.\n")
}

# ---- Summary message ----
cat("Finished scheduling. Outputs:\n -", output_schedule, "\n -", output_unassigned, "\n - (gantt) ", gantt_png, "\n")
