# ============================================================
# Elder Creek Storm Pulse Project
# Phase 1: Prepare the December 2004 precipitation event
# ============================================================

# Set the project folder
setwd(
  "D:/watershed-project"
)

# Load packages
library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# Create project folders if needed
dir.create("data", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# Set the project folder
setwd(
  "D:/watershed-project"
)

# Create the data folder if needed
dir.create("data", showWarnings = FALSE)

# Select the original precipitation CSV
source_file <- file.choose()

# Copy and rename it for reproducible use
file.copy(
  from = source_file,
  to = "data/precipitation_raw.csv",
  overwrite = TRUE
)

# Confirm the file exists
print(file.exists("data/precipitation_raw.csv"))
print(list.files("data"))

# Use a project-relative input path
precip_path <- "data/precipitation_raw.csv"

# Stop with a clear message if the input file is missing
if (!file.exists(precip_path)) {
  stop(
    "Missing data/precipitation_raw.csv. ",
    "Copy the original precipitation CSV into the project's data folder ",
    "and rename it precipitation_raw.csv."
  )
}

# Read the raw precipitation data
precip_raw <- read_csv(
  precip_path,
  show_col_types = FALSE
)

# Inspect the data
print(names(precip_raw))
glimpse(precip_raw)

# Identify hourly precipitation-value columns
hour_cols <- grep(
  "^HR[0-9]{2}Val$",
  names(precip_raw),
  value = TRUE
)

print(hour_cols)

# Convert dates and inspect the storm period
precip_storm_raw <- precip_raw %>%
  mutate(
    date = mdy(DATE)
  ) %>%
  filter(
    date >= as.Date("2004-12-25"),
    date <= as.Date("2004-12-30")
  )

print(
  precip_storm_raw %>%
    select(
      DATE,
      all_of(hour_cols),
      DlySum
    )
)

# Count missing hourly values encoded as -9999
missing_code_count <- precip_raw %>%
  select(all_of(hour_cols)) %>%
  summarise(
    missing_values = sum(
      unlist(across(everything())) == -9999,
      na.rm = TRUE
    )
  )

print(missing_code_count)

# Inspect the raw precipitation range
hourly_values <- precip_raw %>%
  select(all_of(hour_cols)) %>%
  unlist(use.names = FALSE) %>%
  suppressWarnings(as.numeric())

hourly_values[hourly_values == -9999] <- NA_real_

precip_value_summary <- data.frame(
  minimum_value = min(hourly_values, na.rm = TRUE),
  maximum_value = max(hourly_values, na.rm = TRUE),
  missing_values = sum(is.na(hourly_values))
)

print(precip_value_summary)

# Print the full precipitation date range
print(
  precip_raw %>%
    summarise(
      first_date = min(mdy(DATE), na.rm = TRUE),
      last_date = max(mdy(DATE), na.rm = TRUE),
      number_of_daily_rows = n()
    )
)

# Check daily totals against hourly totals
precip_storm_check <- precip_storm_raw %>%
  mutate(
    across(
      all_of(hour_cols),
      ~ suppressWarnings(as.numeric(.x))
    ),
    hourly_sum_raw = rowSums(
      across(all_of(hour_cols)),
      na.rm = TRUE
    ),
    dly_sum_raw = as.numeric(DlySum),
    hourly_sum_in = hourly_sum_raw / 100,
    dly_sum_in = dly_sum_raw / 100,
    difference_in = dly_sum_in - hourly_sum_in
  ) %>%
  select(
    DATE,
    hourly_sum_raw,
    dly_sum_raw,
    hourly_sum_in,
    dly_sum_in,
    difference_in
  )

print(precip_storm_check)

print(
  precip_storm_check %>%
    summarise(
      total_daily_precip_in = sum(dly_sum_in, na.rm = TRUE),
      total_hourly_precip_in = sum(hourly_sum_in, na.rm = TRUE)
    )
)

# Create the exact 120-hour event:
# December 25, 2004 00:00 UTC through December 30, 2004 00:00 UTC.
# December 30 is excluded.

precip_event <- precip_raw %>%
  mutate(
    date = mdy(DATE)
  ) %>%
  filter(
    date >= as.Date("2004-12-25"),
    date < as.Date("2004-12-30")
  ) %>%
  select(
    date,
    all_of(hour_cols)
  ) %>%
  pivot_longer(
    cols = all_of(hour_cols),
    names_to = "hour_name",
    values_to = "precip_raw"
  ) %>%
  mutate(
    hour = as.integer(
      sub("^HR([0-9]{2})Val$", "\\1", hour_name)
    ),
    precip_raw = suppressWarnings(
      as.numeric(precip_raw)
    ),
    precip_raw = if_else(
      precip_raw == -9999,
      NA_real_,
      precip_raw
    ),
    # Raw values are hundredths of an inch
    precip_in = precip_raw / 100,
    
    # Convert hundredths of an inch to millimeters
    precip_mm = precip_raw * 0.254,
    
    # Construct UTC timestamps
    time = as.POSIXct(
      paste(
        date,
        sprintf("%02d:00:00", hour)
      ),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )
  ) %>%
  select(
    time,
    precip_raw,
    precip_in,
    precip_mm
  ) %>%
  arrange(time)

# Summarize the selected event
precip_event_summary <- precip_event %>%
  summarise(
    start_time = min(time, na.rm = TRUE),
    end_time = max(time, na.rm = TRUE),
    number_of_hours = n(),
    missing_hours = sum(is.na(precip_mm)),
    total_precip_in = sum(precip_in, na.rm = TRUE),
    total_precip_mm = sum(precip_mm, na.rm = TRUE),
    maximum_hourly_precip_in = max(
      precip_in,
      na.rm = TRUE
    ),
    maximum_hourly_precip_mm = max(
      precip_mm,
      na.rm = TRUE
    ),
    maximum_precip_time = time[
      which.max(precip_mm)
    ]
  )

print(precip_event_summary)

# Inspect the first ten hourly records
print(head(precip_event, 10))

# Save the cleaned precipitation event
write_csv(
  precip_event,
  "data/precipitation_event.csv"
)

# Confirm that the output file exists
print(file.exists("data/precipitation_event.csv"))
print(list.files("data"))

#-----------------------------------------------------------
# ============================================================
# Phase 2: Inspect the discharge data
# ============================================================

library(readr)
library(dplyr)
library(lubridate)

# Set the project folder
setwd(
  "D:/watershed-project"
)

# Make sure the data folder exists
dir.create("data", showWarnings = FALSE)

# Select the original discharge CSV
source_file <- file.choose()

# Copy and rename it for reproducible use
file.copy(
  from = source_file,
  to = "data/discharge_raw.csv",
  overwrite = TRUE
)

# Confirm the file exists
print(file.exists("data/discharge_raw.csv"))
print(list.files("data"))

discharge_path <- "data/discharge_raw.csv"

if (!file.exists(discharge_path)) {
  stop("Missing data/discharge_raw.csv.")
}

# Read only the columns needed for this project
discharge_raw <- read_csv(
  discharge_path,
  col_select = c(
    monitoring_location_id,
    parameter_code,
    time,
    unit_of_measure,
    value,
    qualifier,
    approval_status
  ),
  show_col_types = FALSE
)

# Inspect the column structure
print(names(discharge_raw))
glimpse(discharge_raw)

# Parse timestamps as UTC
discharge_clean <- discharge_raw %>%
  mutate(
    time_utc = ymd_hms(
      time,
      tz = "UTC"
    ),
    discharge_value = suppressWarnings(
      as.numeric(value)
    )
  ) %>%
  filter(
    monitoring_location_id == "USGS-11379500",
    parameter_code == "00060",
    time_utc >= as.POSIXct(
      "2004-12-24 00:00:00",
      tz = "UTC"
    ),
    time_utc < as.POSIXct(
      "2004-12-31 00:00:00",
      tz = "UTC"
    )
  ) %>%
  arrange(time_utc)

# Inspect the selected discharge period
print(head(discharge_clean))
print(tail(discharge_clean))

# Check units, time range, and missing values
discharge_check <- discharge_clean %>%
  summarise(
    first_time = min(time_utc, na.rm = TRUE),
    last_time = max(time_utc, na.rm = TRUE),
    number_of_records = n(),
    missing_discharge_values = sum(
      is.na(discharge_value)
    ),
    minimum_discharge_cfs = min(
      discharge_value,
      na.rm = TRUE
    ),
    maximum_discharge_cfs = max(
      discharge_value,
      na.rm = TRUE
    ),
    units_present = paste(
      unique(unit_of_measure),
      collapse = ", "
    ),
    time_step_minutes = median(
      as.numeric(
        diff(sort(unique(time_utc))),
        units = "mins"
      ),
      na.rm = TRUE
    ),
    duplicate_timestamps = sum(
      duplicated(time_utc)
    )
  )

print(discharge_check)

# Check the number of records within the exact 120-hour event
discharge_event <- discharge_clean %>%
  filter(
    time_utc >= as.POSIXct(
      "2004-12-25 00:00:00",
      tz = "UTC"
    ),
    time_utc < as.POSIXct(
      "2004-12-30 00:00:00",
      tz = "UTC"
    )
  )

print(
  discharge_event %>%
    summarise(
      event_start = min(time_utc, na.rm = TRUE),
      event_end = max(time_utc, na.rm = TRUE),
      event_records = n(),
      event_missing_values = sum(
        is.na(discharge_value)
      ),
      event_max_discharge_cfs = max(
        discharge_value,
        na.rm = TRUE
      ),
      event_peak_time = time_utc[
        which.max(discharge_value)
      ]
    )
)
# Identify timestamp gaps in the discharge data

discharge_gaps <- discharge_clean %>%
  arrange(time_utc) %>%
  mutate(
    previous_time = lag(time_utc),
    gap_minutes = as.numeric(
      difftime(
        time_utc,
        previous_time,
        units = "mins"
      )
    )
  ) %>%
  filter(
    !is.na(gap_minutes),
    gap_minutes != 15
  ) %>%
  select(
    previous_time,
    time_utc,
    gap_minutes
  )

print(discharge_gaps)

# Summarize the exact 120-hour storm window
print(
  discharge_event %>%
    summarise(
      event_start = min(time_utc, na.rm = TRUE),
      event_end = max(time_utc, na.rm = TRUE),
      event_records = n(),
      event_missing_values = sum(
        is.na(discharge_value)
      ),
      event_max_discharge_cfs = max(
        discharge_value,
        na.rm = TRUE
      ),
      event_peak_time = time_utc[
        which.max(discharge_value)
      ]
    )
)
#Hourly completeness 
library(dplyr)
library(lubridate)

discharge_hourly_check <- discharge_event %>%
  mutate(
    hour = floor_date(time_utc, unit = "hour")
  ) %>%
  group_by(hour) %>%
  summarise(
    number_of_15min_records = n(),
    mean_discharge_cfs = mean(
      discharge_value,
      na.rm = TRUE
    ),
    maximum_discharge_cfs = max(
      discharge_value,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    complete_hour = number_of_15min_records == 4
  )

print(discharge_hourly_check)

print(
  discharge_hourly_check %>%
    filter(!complete_hour)
)
# ============================================================
# Create hourly discharge and combined event data
# ============================================================

# Aggregate the 15-minute discharge data to hourly means
discharge_hourly <- discharge_event %>%
  mutate(
    time = floor_date(
      time_utc,
      unit = "hour"
    )
  ) %>%
  group_by(time) %>%
  summarise(
    discharge_cfs = mean(
      discharge_value,
      na.rm = TRUE
    ),
    number_of_15min_records = n(),
    .groups = "drop"
  ) %>%
  mutate(
    # Convert cubic feet per second to cubic meters per second
    discharge_m3s = discharge_cfs * 0.0283168466
  ) %>%
  arrange(time)

# Check the hourly discharge data
print(head(discharge_hourly))
print(tail(discharge_hourly))

# Check hourly discharge completeness
print(
  discharge_hourly %>%
    summarise(
      number_of_hours = n(),
      minimum_records_in_hour = min(
        number_of_15min_records
      ),
      maximum_records_in_hour = max(
        number_of_15min_records
      ),
      missing_hourly_values = sum(
        is.na(discharge_m3s)
      ),
      peak_discharge_cfs = max(
        discharge_cfs,
        na.rm = TRUE
      ),
      peak_discharge_time = time[
        which.max(discharge_cfs)
      ]
    )
)

# Combine hourly precipitation and hourly discharge
event <- precip_event %>%
  select(
    time,
    precip_mm
  ) %>%
  left_join(
    discharge_hourly %>%
      select(
        time,
        discharge_cfs,
        discharge_m3s,
        number_of_15min_records
      ),
    by = "time"
  ) %>%
  arrange(time)

# Check the combined event table
print(names(event))
print(head(event))
print(tail(event))

# Check the combined event
print(
  event %>%
    summarise(
      event_start = min(time, na.rm = TRUE),
      event_end = max(time, na.rm = TRUE),
      number_of_hours = n(),
      missing_precipitation = sum(
        is.na(precip_mm)
      ),
      missing_discharge = sum(
        is.na(discharge_m3s)
      ),
      total_precipitation_mm = sum(
        precip_mm,
        na.rm = TRUE
      ),
      maximum_hourly_precipitation_mm = max(
        precip_mm,
        na.rm = TRUE
      ),
      maximum_precipitation_time = time[
        which.max(precip_mm)
      ],
      peak_discharge_m3s = max(
        discharge_m3s,
        na.rm = TRUE
      ),
      peak_discharge_time = time[
        which.max(discharge_m3s)
      ]
    )
)

# Save the combined hourly event table
write_csv(
  event,
  "data/event.csv"
)

# Confirm the saved file
print(file.exists("data/event.csv"))
print(list.files("data"))

#Event summary 
event_summary <- event %>%
  summarise(
    event_start = min(time, na.rm = TRUE),
    event_end = max(time, na.rm = TRUE),
    number_of_hours = n(),
    missing_precipitation = sum(is.na(precip_mm)),
    missing_discharge = sum(is.na(discharge_m3s)),
    total_precipitation_mm = sum(precip_mm, na.rm = TRUE),
    maximum_hourly_precipitation_mm = max(
      precip_mm,
      na.rm = TRUE
    ),
    maximum_precipitation_time = time[
      which.max(precip_mm)
    ],
    peak_discharge_m3s = max(
      discharge_m3s,
      na.rm = TRUE
    ),
    peak_discharge_time = time[
      which.max(discharge_m3s)
    ]
  )

print(event_summary, width = Inf)

# Show every hour tied for maximum precipitation
event %>%
  filter(
    precip_mm == max(precip_mm, na.rm = TRUE)
  ) %>%
  select(
    time,
    precip_mm
  )

# Show every raw discharge record tied for maximum discharge
discharge_event %>%
  filter(
    discharge_value == max(
      discharge_value,
      na.rm = TRUE
    )
  ) %>%
  select(
    time_utc,
    discharge_value,
    unit_of_measure
  )

# ============================================================
# Phase 3: Validate directed network connectivity
# ============================================================
library(sf)
library(dplyr)

# Select the reach network shapefile
reach_file <- file.choose()

reaches_clean <- st_read(reach_file, quiet = FALSE)

# Confirm required fields exist
required_fields <- c(
  "reach_id",
  "from_node",
  "to_node",
  "strahler_o"
)

missing_fields <- setdiff(required_fields, names(reaches_clean))

if (length(missing_fields) > 0) {
  stop(
    "The reach layer is missing: ",
    paste(missing_fields, collapse = ", ")
  )
}

# Save the prepared network
saveRDS(
  reaches_clean,
  "data/reaches_clean.rds"
)


print(names(reaches_clean))
print(st_crs(reaches_clean))

# Use a projected CRS with meter units.
# Replace 32610 if your watershed is not in UTM zone 10N.
reaches_clean <- st_transform(reaches_clean, 32610)

reaches_clean <- reaches_clean %>%
  mutate(
    length_m = as.numeric(st_length(geometry))
  )

saveRDS(
  reaches_clean,
  "data/reaches_clean.rds"
)
if (!exists("reaches_clean")) {
  if (!file.exists("data/reaches_clean.rds")) {
    stop(
      "Missing data/reaches_clean.rds. Run the reach-network preparation step first."
    )
  }
  
  reaches_clean <- readRDS("data/reaches_clean.rds")
}

if (!inherits(reaches_clean, "sf")) {
  stop("reaches_clean must be an sf spatial object.")
}
if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph")
}

library(igraph)
library(dplyr)

# Check for duplicate reach IDs
duplicate_reach_ids <- reaches_clean %>%
  st_drop_geometry() %>%
  count(reach_id) %>%
  filter(n > 1)

print(duplicate_reach_ids)

# Identify headwater reaches.
# A headwater reach has a from_node that never appears as a to_node.
reaches_table <- reaches_clean %>%
  st_drop_geometry()

headwater_reaches <- reaches_table %>%
  filter(
    !(from_node %in% to_node)
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_o,
    length_m
  )

print(headwater_reaches)
print(nrow(headwater_reaches))

# Identify terminal reaches.
# A terminal reach has a to_node that never appears as a from_node.
terminal_reaches <- reaches_table %>%
  filter(
    !(to_node %in% from_node)
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_o,
    length_m
  )

print(terminal_reaches)

# Inspect the known gage reach
gage_reach <- reaches_table %>%
  filter(
    reach_id == 1321
  )

print(gage_reach)

# Check whether the gage reach flows to a terminal node
gage_reach_check <- gage_reach %>%
  mutate(
    gage_to_node_is_terminal = !(
      to_node %in% from_node
    )
  )

print(gage_reach_check)

# Construct the directed network
edge_table <- reaches_table %>%
  transmute(
    from = as.character(from_node),
    to = as.character(to_node)
  )

directed_network <- graph_from_data_frame(
  edge_table,
  directed = TRUE
)

# Check graph structure
print(
  data.frame(
    number_of_nodes = vcount(directed_network),
    number_of_edges = ecount(directed_network),
    is_directed = is_directed(directed_network),
    is_acyclic = is_dag(directed_network)
  )
)
# ============================================================
# Calculate the longest directed network path
# ============================================================

library(igraph)
library(dplyr)

# Remove geometry
reaches_table <- reaches_clean %>%
  st_drop_geometry()

# Create a clean edge table
edge_table <- reaches_table %>%
  transmute(
    from = as.character(from_node),
    to = as.character(to_node),
    reach_id = reach_id,
    length_m = as.numeric(length_m)
  )

# Create the directed graph
routing_graph <- graph_from_data_frame(
  edge_table,
  directed = TRUE
)

# Get all unique node IDs
all_nodes <- unique(
  c(edge_table$from, edge_table$to)
)

# Initialize cumulative path lengths
cumulative_length_m <- setNames(
  rep(NA_real_, length(all_nodes)),
  all_nodes
)

# Headwater nodes have no incoming reach
headwater_nodes <- setdiff(
  edge_table$from,
  edge_table$to
)

# Headwater nodes begin at zero cumulative distance
cumulative_length_m[headwater_nodes] <- 0

# Get upstream-to-downstream node order
topological_nodes <- igraph::as_ids(
  igraph::topo_sort(
    routing_graph,
    mode = "out"
  )
)

# Process each node in topological order
for (node in topological_nodes) {
  
  outgoing_reaches <- edge_table[
    edge_table$from == node,
    ,
    drop = FALSE
  ]
  
  if (nrow(outgoing_reaches) > 0) {
    
    current_length <- cumulative_length_m[node]
    
    if (is.na(current_length)) {
      stop(
        "Missing cumulative length at node: ",
        node
      )
    }
    
    for (i in seq_len(nrow(outgoing_reaches))) {
      
      downstream_node <- outgoing_reaches$to[i]
      
      candidate_length <- current_length +
        outgoing_reaches$length_m[i]
      
      current_downstream_length <-
        cumulative_length_m[downstream_node]
      
      if (
        is.na(current_downstream_length) ||
        candidate_length > current_downstream_length
      ) {
        cumulative_length_m[downstream_node] <-
          candidate_length
      }
    }
  }
}

# Find the longest cumulative path
longest_path_m <- max(
  cumulative_length_m,
  na.rm = TRUE
)

longest_path_node <- names(
  cumulative_length_m
)[which.max(cumulative_length_m)]

# Report the result
longest_path_result <- data.frame(
  longest_network_path_m = longest_path_m,
  longest_path_endpoint_node = longest_path_node
)

print(longest_path_result)

# Calculate the coefficient that would produce a 15-hour
# effective travel time across the longest path
alpha_hr_per_m <- 15 / longest_path_m

print(
  data.frame(
    alpha_hr_per_m = alpha_hr_per_m,
    assumed_reference_lag_hr = 15
  )
)
# ============================================================
# Calculate effective reach travel times
# ============================================================

library(dplyr)
library(igraph)

# Use the coefficient calibrated to the reported 15-hour lag
alpha_hr_per_m <- 15 / longest_path_m

# Create the reach routing table
routing_reaches <- reaches_clean %>%
  st_drop_geometry() %>%
  transmute(
    reach_id = as.numeric(reach_id),
    from_node = as.character(from_node),
    to_node = as.character(to_node),
    strahler_o = as.numeric(strahler_o),
    length_m = as.numeric(length_m),
    travel_time_hr = alpha_hr_per_m * length_m
  )

# Create the directed graph
routing_graph <- graph_from_data_frame(
  routing_reaches %>%
    select(
      from_node,
      to_node
    ),
  directed = TRUE
)

# All network nodes
all_nodes <- unique(
  c(
    routing_reaches$from_node,
    routing_reaches$to_node
  )
)

# Initialize cumulative arrival time at nodes
node_cumulative_time_hr <- setNames(
  rep(NA_real_, length(all_nodes)),
  all_nodes
)

# Headwater nodes have no upstream incoming reach
headwater_nodes <- setdiff(
  routing_reaches$from_node,
  routing_reaches$to_node
)

# Pulse begins at zero time at each headwater node
node_cumulative_time_hr[headwater_nodes] <- 0

# Store cumulative time for each reach
reach_cumulative_time_hr <- setNames(
  rep(NA_real_, nrow(routing_reaches)),
  as.character(routing_reaches$reach_id)
)

# Process nodes from upstream to downstream
topological_nodes <- igraph::as_ids(
  igraph::topo_sort(
    routing_graph,
    mode = "out"
  )
)

for (node in topological_nodes) {
  
  outgoing_rows <- which(
    routing_reaches$from_node == node
  )
  
  if (length(outgoing_rows) > 0) {
    
    current_node_time <- node_cumulative_time_hr[node]
    
    if (is.na(current_node_time)) {
      stop(
        "Missing cumulative time at node: ",
        node
      )
    }
    
    for (i in outgoing_rows) {
      
      reach_id_i <- as.character(
        routing_reaches$reach_id[i]
      )
      
      downstream_node <- routing_reaches$to_node[i]
      
      reach_time <- routing_reaches$travel_time_hr[i]
      
      cumulative_reach_time <-
        current_node_time + reach_time
      
      reach_cumulative_time_hr[reach_id_i] <-
        cumulative_reach_time
      
      existing_downstream_time <-
        node_cumulative_time_hr[downstream_node]
      
      # At junctions, retain the slowest upstream arrival
      if (
        is.na(existing_downstream_time) ||
        cumulative_reach_time > existing_downstream_time
      ) {
        node_cumulative_time_hr[downstream_node] <-
          cumulative_reach_time
      }
    }
  }
}

# Add cumulative travel times to the routing table
routing_reaches <- routing_reaches %>%
  mutate(
    cumulative_travel_time_hr =
      as.numeric(
        reach_cumulative_time_hr[
          as.character(reach_id)
        ]
      )
  )

# Check travel-time results
print(
  routing_reaches %>%
    summarise(
      number_of_reaches = n(),
      minimum_travel_time_hr = min(
        travel_time_hr,
        na.rm = TRUE
      ),
      maximum_travel_time_hr = max(
        travel_time_hr,
        na.rm = TRUE
      ),
      minimum_cumulative_time_hr = min(
        cumulative_travel_time_hr,
        na.rm = TRUE
      ),
      maximum_cumulative_time_hr = max(
        cumulative_travel_time_hr,
        na.rm = TRUE
      ),
      missing_cumulative_times = sum(
        is.na(cumulative_travel_time_hr)
      )
    )
)

# Inspect the gage reach
print(
  routing_reaches %>%
    filter(
      reach_id == 1321
    )
)

# Save the routing table
write.csv(
  routing_reaches,
  "data/routing_reaches.csv",
  row.names = FALSE
)
# ============================================================
# Phase 4: Calculate effective precipitation
# ============================================================

library(dplyr)
library(readr)

# Basin-wide runoff coefficient
runoff_coefficient <- 0.3172

# Calculate effective precipitation
event_with_effective_precipitation <- event %>%
  mutate(
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )

# Check the calculation
effective_precipitation_check <-
  event_with_effective_precipitation %>%
  summarise(
    runoff_coefficient = runoff_coefficient,
    total_precipitation_mm = sum(
      precip_mm,
      na.rm = TRUE
    ),
    total_effective_precipitation_mm =
      sum(
        effective_precipitation_mm,
        na.rm = TRUE
      ),
    maximum_effective_precipitation_mm =
      max(
        effective_precipitation_mm,
        na.rm = TRUE
      ),
    maximum_effective_precipitation_time =
      time[
        which.max(
          effective_precipitation_mm
        )
      ],
    negative_effective_values = sum(
      effective_precipitation_mm < 0,
      na.rm = TRUE
    ),
    effective_greater_than_precipitation =
      sum(
        effective_precipitation_mm > precip_mm,
        na.rm = TRUE
      ),
    missing_effective_values = sum(
      is.na(
        effective_precipitation_mm
      )
    )
  )

print(
  effective_precipitation_check,
  width = Inf
)

# Inspect the first several rows
print(
  head(
    event_with_effective_precipitation
  )
)

# Save the result
write_csv(
  event_with_effective_precipitation,
  "data/event_with_effective_precipitation.csv"
)

print(
  file.exists(
    "data/event_with_effective_precipitation.csv"
  )
)
print(
  effective_precipitation_check,
  width = Inf
)
# ------------------------------------------------------------
# Import the Elder Creek watershed boundary
# ------------------------------------------------------------

if (!exists("basin_boundary")) {
  
  boundary_file <- file.choose()
  
  basin_boundary <- sf::st_read(
    boundary_file,
    quiet = FALSE
  )
}

# Confirm the boundary imported correctly
print(basin_boundary)

# Confirm it is a spatial layer
if (!inherits(basin_boundary, "sf")) {
  stop(
    "The selected file is not a valid spatial boundary layer."
  )
}

# Confirm a coordinate reference system exists
if (is.na(sf::st_crs(basin_boundary))) {
  stop(
    "The watershed boundary has no coordinate reference system."
  )
}

# Confirm that the boundary contains geometry
if (nrow(basin_boundary) == 0) {
  stop(
    "The selected watershed boundary contains no features."
  )
}

# Align the boundary with the synthetic stream network
basin_boundary <- sf::st_transform(
  basin_boundary,
  sf::st_crs(reaches_clean)
)

print(sf::st_geometry_type(basin_boundary))
print(sf::st_crs(basin_boundary))

# ------------------------------------------------------------
# Import the USGS gage point
# ------------------------------------------------------------

if (!exists("gage_point")) {
  
  gage_file <- file.choose()
  
  gage_point <- sf::st_read(
    gage_file,
    quiet = FALSE
  )
}

# Confirm the gage point imported correctly
print(gage_point)

if (!inherits(gage_point, "sf")) {
  stop(
    "The selected file is not a valid spatial gage-point layer."
  )
}

if (nrow(gage_point) == 0) {
  stop(
    "The selected gage layer contains no features."
  )
}

if (is.na(sf::st_crs(gage_point))) {
  stop(
    "The gage point has no coordinate reference system."
  )
}

# Match the synthetic network CRS
gage_point <- sf::st_transform(
  gage_point,
  sf::st_crs(reaches_clean)
)

print(sf::st_geometry_type(gage_point))
print(sf::st_crs(gage_point))
# ============================================================
# PHASE 5 — ELDER CREEK SYNCHRONIZED COMPOSITE FRAME
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)
library(scales)
library(tidyr)
library(grid)

dir.create(
  "D:/watershed-project/outputs",
  showWarnings = FALSE,
  recursive = TRUE
)

# ------------------------------------------------------------
# 1. Load saved Phase 5 objects
# ------------------------------------------------------------

if (!exists("reaches_clean")) {
  reaches_clean <- readRDS(
    "data/reaches_clean.rds"
  )
}

if (!exists("routing_reaches")) {
  routing_reaches <- read.csv(
    "data/routing_reaches.csv",
    stringsAsFactors = FALSE
  )
}

if (!exists("event")) {
  event <- read.csv(
    "data/event.csv",
    stringsAsFactors = FALSE
  )
}

if (!exists("event_with_effective_precipitation")) {
  event_with_effective_precipitation <-
    read.csv(
      "data/event_with_effective_precipitation.csv",
      stringsAsFactors = FALSE
    )
}

# ------------------------------------------------------------
# 2. Import the watershed boundary and gage point if needed
# ------------------------------------------------------------

if (!exists("basin_boundary")) {
  message(
    "Select the Elder Creek watershed boundary shapefile."
  )
  
  basin_boundary <- st_read(
    file.choose(),
    quiet = FALSE
  )
}

if (!exists("gage_point")) {
  message(
    "Select the USGS gage point shapefile."
  )
  
  gage_point <- st_read(
    file.choose(),
    quiet = FALSE
  )
}

# Match spatial layers to the network CRS
basin_boundary <- st_transform(
  basin_boundary,
  st_crs(reaches_clean)
)

gage_point <- st_transform(
  gage_point,
  st_crs(reaches_clean)
)

# ------------------------------------------------------------
# 3. Standardize dates and IDs
# ------------------------------------------------------------

event <- event %>%
  mutate(
    time = as.POSIXct(
      time,
      tz = "UTC"
    )
  ) %>%
  arrange(time)

event_with_effective_precipitation <-
  event_with_effective_precipitation %>%
  mutate(
    time = as.POSIXct(
      time,
      tz = "UTC"
    )
  ) %>%
  arrange(time)

routing_reaches <- routing_reaches %>%
  mutate(
    reach_id = as.integer(reach_id)
  )

# ------------------------------------------------------------
# 4. Rebuild reach_pulse if it is not in memory
# ------------------------------------------------------------

if (
  !exists("reach_pulse") ||
  !"pulse_state" %in% names(reach_pulse)
) {
  
  message(
    "reach_pulse was not found. Rebuilding it..."
  )
  
  source_times <-
    event_with_effective_precipitation$time
  
  reach_pulse <- tidyr::crossing(
    time = source_times,
    reach_id = routing_reaches$reach_id
  ) %>%
    left_join(
      routing_reaches %>%
        select(
          reach_id,
          cumulative_travel_time_hr
        ),
      by = "reach_id"
    ) %>%
    mutate(
      source_time_exact =
        time -
        cumulative_travel_time_hr * 3600,
      
      source_time = round_date(
        source_time_exact,
        unit = "hour"
      )
    ) %>%
    left_join(
      event_with_effective_precipitation %>%
        select(
          time,
          effective_precipitation_mm
        ),
      by = c(
        "source_time" = "time"
      )
    ) %>%
    mutate(
      pulse_state = case_when(
        
        source_time >
          max(
            source_times,
            na.rm = TRUE
          ) ~ "not_yet_received",
        
        !is.na(
          effective_precipitation_mm
        ) &
          effective_precipitation_mm > 0 ~
          "active",
        
        TRUE ~ "no_effective_rain"
      )
    )
}

# ------------------------------------------------------------
# 5. Select a map time containing active and muted reaches
# ------------------------------------------------------------

mixed_times <- reach_pulse %>%
  group_by(time) %>%
  summarise(
    active_reaches = sum(
      pulse_state == "active",
      na.rm = TRUE
    ),
    muted_reaches = sum(
      pulse_state != "active",
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  filter(
    active_reaches > 0,
    muted_reaches > 0
  ) %>%
  arrange(time)

if (nrow(mixed_times) == 0) {
  stop(
    "No time contains both active and muted reaches."
  )
}

pulse_display_time <- as.POSIXct(
  mixed_times$time[1],
  tz = "UTC"
)

# ------------------------------------------------------------
# 6. Attach pulse status to the network
# ------------------------------------------------------------

pulse_at_time <- reach_pulse %>%
  filter(
    time == pulse_display_time
  ) %>%
  select(
    reach_id,
    pulse_state
  ) %>%
  mutate(
    pulse_display = case_when(
      pulse_state == "active" ~ "active",
      TRUE ~ "muted"
    )
  )

pulse_map_data <- reaches_clean %>%
  left_join(
    pulse_at_time,
    by = "reach_id"
  ) %>%
  mutate(
    pulse_display = case_when(
      pulse_display == "active" ~ "active",
      TRUE ~ "muted"
    ),
    strahler_factor = factor(
      strahler_o,
      levels = sort(
        unique(strahler_o)
      )
    )
  )

# ------------------------------------------------------------
# 7. Prepare map limits and north arrow
# ------------------------------------------------------------

map_bbox <- st_bbox(
  basin_boundary
)

x_range <- as.numeric(
  map_bbox["xmax"] - map_bbox["xmin"]
)

y_range <- as.numeric(
  map_bbox["ymax"] - map_bbox["ymin"]
)

map_x_limits <- c(
  as.numeric(map_bbox["xmin"]) -
    0.03 * x_range,
  
  as.numeric(map_bbox["xmax"]) +
    0.03 * x_range
)

map_y_limits <- c(
  as.numeric(map_bbox["ymin"]) -
    0.03 * y_range,
  
  as.numeric(map_bbox["ymax"]) +
    0.18 * y_range
)

north_x <- as.numeric(
  map_bbox["xmax"]
) - 0.08 * x_range

north_y_bottom <- as.numeric(
  map_bbox["ymax"]
) + 0.04 * y_range

north_y_top <- as.numeric(
  map_bbox["ymax"]
) + 0.11 * y_range

# ------------------------------------------------------------
# 8. Prepare observed chart data
# ------------------------------------------------------------

event_after_pulse <- event %>%
  filter(
    time >= pulse_display_time
  ) %>%
  arrange(time)

plot_start <- pulse_display_time

plot_end <- max(
  event$time,
  na.rm = TRUE
) + hours(8)

if (nrow(event_after_pulse) == 0) {
  stop(
    "No event data remain after the selected display time."
  )
}

# ------------------------------------------------------------
# 9. Find discharge and precipitation peaks
# ------------------------------------------------------------

discharge_peak <- event_after_pulse %>%
  filter(
    !is.na(discharge_m3s)
  ) %>%
  slice_max(
    order_by = discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

precipitation_peak <- event_after_pulse %>%
  filter(
    !is.na(precip_mm)
  ) %>%
  slice_max(
    order_by = precip_mm,
    n = 1,
    with_ties = FALSE
  )

discharge_peak_label <- paste0(
  "Peak: ",
  number(
    discharge_peak$discharge_m3s,
    accuracy = 0.01
  ),
  " m³/s\n",
  format(
    discharge_peak$time,
    "%d %b %Y %H:%M UTC"
  )
)

precipitation_peak_label <- paste0(
  "Peak: ",
  number(
    precipitation_peak$precip_mm,
    accuracy = 0.01
  ),
  " mm/hr\n",
  format(
    precipitation_peak$time,
    "%d %b %Y %H:%M UTC"
  )
)

# ------------------------------------------------------------
# 10. Prepare the lag annotation
# ------------------------------------------------------------

lag_hours <- 15

lag_start_time <- discharge_peak$time -
  hours(lag_hours)

lag_end_time <- discharge_peak$time

discharge_y_max <- max(
  event_after_pulse$discharge_m3s,
  na.rm = TRUE
) * 1.35

lag_y <- discharge_y_max * 0.86

lag_tick_height <- discharge_y_max * 0.035

lag_line <- data.frame(
  x = lag_start_time,
  xend = lag_end_time,
  y = lag_y,
  yend = lag_y
)

lag_ticks <- data.frame(
  x = c(
    lag_start_time,
    lag_end_time
  ),
  xend = c(
    lag_start_time,
    lag_end_time
  ),
  y = c(
    lag_y - lag_tick_height,
    lag_y - lag_tick_height
  ),
  yend = c(
    lag_y + lag_tick_height,
    lag_y + lag_tick_height
  )
)

lag_label <- data.frame(
  x = lag_start_time +
    (lag_end_time - lag_start_time) / 2,
  y = lag_y + lag_tick_height * 1.5,
  label = "15-hour lag"
)

# ------------------------------------------------------------
# 11. Panel 1 — modeled network pulse
# ------------------------------------------------------------

network_panel <- ggplot() +
  
  # Elder Creek watershed boundary
  geom_sf(
    data = basin_boundary,
    fill = "white",
    color = "black",
    linewidth = 1.0
  ) +
  
  # Synthetic stream network
  geom_sf(
    data = pulse_map_data,
    aes(
      color = pulse_display,
      linewidth = strahler_factor
    ),
    lineend = "round"
  ) +
  
  # Gage point
  geom_sf(
    data = gage_point,
    aes(
      shape = "USGS gage 11379500"
    ),
    color = "#C44E3B",
    size = 3.2,
    inherit.aes = FALSE
  ) +
  
  # North arrow
  geom_segment(
    aes(
      x = north_x,
      xend = north_x,
      y = north_y_bottom,
      yend = north_y_top
    ),
    color = "#17324D",
    linewidth = 0.8,
    arrow = grid::arrow(
      length = grid::unit(
        0.12,
        "inches"
      ),
      type = "closed"
    ),
    inherit.aes = FALSE
  ) +
  
  annotate(
    "text",
    x = north_x,
    y = north_y_top +
      0.025 * y_range,
    label = "N",
    color = "#17324D",
    fontface = "bold",
    size = 4
  ) +
  
  scale_color_manual(
    name = "Pulse state",
    values = c(
      active = "#1F9ED1",
      muted = "#C7C7C7"
    ),
    labels = c(
      active = "Active pulse",
      muted = "No active pulse"
    )
  ) +
  
  scale_shape_manual(
    name = "Gage location",
    values = c(
      "USGS gage 11379500" = 16
    )
  ) +
  
  scale_linewidth_manual(
    name = "Strahler\norder",
    values = c(
      "1" = 0.25,
      "2" = 0.35,
      "3" = 0.45,
      "4" = 0.60,
      "5" = 0.80,
      "6" = 1.05,
      "7" = 1.30
    ),
    breaks = as.character(1:7),
    guide = guide_legend(
      nrow = 2,
      byrow = TRUE,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  
  coord_sf(
    xlim = map_x_limits,
    ylim = map_y_limits,
    expand = FALSE,
    clip = "off"
  ) +
  
  labs(
    title = "1. Modeled network pulse",
    subtitle = "Length-based effective travel-time model"
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      color = "#17324D"
    ),
    plot.subtitle = element_text(
      size = 10,
      color = "#66727D"
    ),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(
      size = 9,
      face = "bold",
      color = "#17324D"
    ),
    legend.text = element_text(
      size = 8,
      color = "#384B5A"
    ),
    plot.margin = margin(
      8,
      12,
      8,
      8
    )
  )

# ------------------------------------------------------------
# 12. Panel 2 — observed discharge
# ------------------------------------------------------------

discharge_panel <- ggplot(
  event_after_pulse,
  aes(
    x = time,
    y = discharge_m3s
  )
) +
  
  geom_line(
    color = "#17324D",
    linewidth = 0.9,
    na.rm = TRUE
  ) +
  
  geom_vline(
    xintercept = as.numeric(plot_start),
    color = "#C44E3B",
    linewidth = 0.8
  ) +
  
  geom_segment(
    data = lag_line,
    aes(
      x = x,
      xend = xend,
      y = y,
      yend = yend
    ),
    inherit.aes = FALSE,
    color = "#17324D",
    linewidth = 0.6
  ) +
  
  geom_segment(
    data = lag_ticks,
    aes(
      x = x,
      xend = xend,
      y = y,
      yend = yend
    ),
    inherit.aes = FALSE,
    color = "#17324D",
    linewidth = 0.6
  ) +
  
  geom_text(
    data = lag_label,
    aes(
      x = x,
      y = y,
      label = label
    ),
    inherit.aes = FALSE,
    color = "#17324D",
    fontface = "bold",
    size = 3.4,
    vjust = 0
  ) +
  
  geom_point(
    data = discharge_peak,
    aes(
      x = time,
      y = discharge_m3s
    ),
    inherit.aes = FALSE,
    color = "#17324D",
    size = 3.2
  ) +
  
  geom_label(
    data = discharge_peak,
    aes(
      x = time + hours(3),
      y = discharge_m3s,
      label = discharge_peak_label
    ),
    inherit.aes = FALSE,
    hjust = 0,
    vjust = -0.2,
    color = "#17324D",
    fill = "white",
    size = 3.2,
    lineheight = 0.95,
    label.size = 0.2
  ) +
  
  scale_x_datetime(
    limits = c(
      plot_start,
      plot_end
    ),
    timezone = "UTC",
    date_labels = "%b %d\n%H:%M",
    expand = c(
      0,
      0
    )
  ) +
  
  scale_y_continuous(
    limits = c(
      0,
      discharge_y_max
    ),
    labels = label_comma(),
    expand = expansion(
      mult = c(
        0,
        0.02
      )
    )
  ) +
  
  labs(
    title = "2. Observed discharge",
    subtitle = "USGS gage 11379500 | Observed only",
    x = "Time (UTC)",
    y = "Discharge (m³/s)"
  ) +
  
  theme_minimal(
    base_size = 11
  ) +
  
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      color = "#17324D"
    ),
    plot.subtitle = element_text(
      size = 10,
      color = "#66727D"
    ),
    axis.title = element_text(
      size = 10,
      color = "#384B5A"
    ),
    axis.text = element_text(
      size = 9,
      color = "#384B5A"
    ),
    panel.grid.minor = element_blank(),
    plot.margin = margin(
      8,
      65,
      10,
      8
    )
  )

# ------------------------------------------------------------
# 13. Panel 3 — observed hourly precipitation
# ------------------------------------------------------------

precip_y_max <- max(
  event_after_pulse$precip_mm,
  na.rm = TRUE
) * 1.35

precipitation_panel <- ggplot(
  event_after_pulse,
  aes(
    x = time,
    y = precip_mm
  )
) +
  
  geom_col(
    fill = "#58A9D4",
    width = 3600 * 0.82,
    na.rm = TRUE
  ) +
  
  geom_vline(
    xintercept = as.numeric(plot_start),
    color = "#C44E3B",
    linewidth = 0.8
  ) +
  
  geom_point(
    data = precipitation_peak,
    aes(
      x = time,
      y = precip_mm
    ),
    inherit.aes = FALSE,
    color = "#17324D",
    size = 3.2
  ) +
  
  geom_label(
    data = precipitation_peak,
    aes(
      x = time + hours(3),
      y = precip_mm,
      label = precipitation_peak_label
    ),
    inherit.aes = FALSE,
    hjust = 0,
    vjust = -0.2,
    color = "#17324D",
    fill = "white",
    size = 3.2,
    lineheight = 0.95,
    label.size = 0.2
  ) +
  
  scale_x_datetime(
    limits = c(
      plot_start,
      plot_end
    ),
    timezone = "UTC",
    date_labels = "%b %d\n%H:%M",
    expand = c(
      0,
      0
    )
  ) +
  
  scale_y_continuous(
    limits = c(
      0,
      precip_y_max
    ),
    expand = expansion(
      mult = c(
        0,
        0.02
      )
    )
  ) +
  
  labs(
    title = "3. Observed hourly precipitation",
    subtitle = "Elder Creek precipitation event | December 2004",
    x = "Time (UTC)",
    y = "Precipitation (mm)"
  ) +
  
  theme_minimal(
    base_size = 11
  ) +
  
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      color = "#17324D"
    ),
    plot.subtitle = element_text(
      size = 10,
      color = "#66727D"
    ),
    axis.title = element_text(
      size = 10,
      color = "#384B5A"
    ),
    axis.text = element_text(
      size = 9,
      color = "#384B5A"
    ),
    panel.grid.minor = element_blank(),
    plot.margin = margin(
      8,
      65,
      10,
      8
    )
  )

# ------------------------------------------------------------
# 14. Assemble the composite with a full-width header
# ------------------------------------------------------------

event_hour <- as.integer(
  difftime(
    pulse_display_time,
    min(event$time),
    units = "hours"
  )
)

body_panel <-
  network_panel |
  (
    discharge_panel /
      precipitation_panel
  ) +
  
  plot_layout(
    widths = c(
      1.20,
      1.80
    ),
    heights = c(
      1.25,
      1.25
    )
  )

composite_frame <-
  body_panel +
  
  plot_annotation(
    title =
      "Storm Pulse Through a Synthetic Stream Network",
    
    subtitle =
      "Elder Creek Watershed | USGS Gage 11379500 | December 2004",
    
    caption = paste(
      format(
        pulse_display_time,
        "%d %B %Y, %H:%M UTC"
      ),
      "| Event hour",
      event_hour
    ),
    
    theme = theme(
      plot.title.position = "plot",
      
      plot.title = element_text(
        size = 25,
        face = "bold",
        color = "#17324D",
        hjust = 0,
        margin = margin(
          t = 18,
          b = 6
        )
      ),
      
      plot.subtitle = element_text(
        size = 13,
        color = "#66727D",
        hjust = 0,
        margin = margin(
          b = 8
        )
      ),
      
      plot.caption = element_text(
        size = 11,
        face = "bold",
        color = "#17324D",
        hjust = 0,
        margin = margin(
          t = 8,
          b = 12
        )
      ),
      
      plot.margin = margin(
        t = 22,
        r = 25,
        b = 18,
        l = 25
      )
    )
  )

# ------------------------------------------------------------
# 15. Display and export
# ------------------------------------------------------------

print(composite_frame)

# 11 x 17 landscape JPEG at 300 dpi
ggsave(
  filename =
    "D:/watershed-project/outputs/elder_creek_storm_pulse_11x17.jpg",
  plot = composite_frame,
  width = 17,
  height = 11,
  units = "in",
  dpi = 300,
  device = "jpeg",
  bg = "white",
  limitsize = FALSE
)

# High-resolution PNG copy
ggsave(
  filename =
    "D:/watershed-project/outputs/elder_creek_storm_pulse_11x17.png",
  plot = composite_frame,
  width = 17,
  height = 11,
  units = "in",
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

print(
  file.exists(
    "D:/watershed-project/outputs/elder_creek_storm_pulse_11x17.jpg"
  )
)

print(
  file.exists(
    "D:/watershed-project/outputs/elder_creek_storm_pulse_11x17.png"
  )
)

# ============================================================
# PHASE 7 — SYNCHRONIZED THREE-PANEL ANIMATION
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)
library(scales)
library(magick)
library(grid)

dir.create(
  "D:/watershed-project/outputs",
  showWarnings = FALSE,
  recursive = TRUE
)

# ------------------------------------------------------------
# 1. Set animation start time
# ------------------------------------------------------------

animation_start <- as.POSIXct(
  "2004-12-26 00:00:00",
  tz = "UTC"
)

# ------------------------------------------------------------
# 2. Standardize data
# ------------------------------------------------------------

event <- event %>%
  mutate(
    time = as.POSIXct(
      time,
      tz = "UTC"
    )
  ) %>%
  arrange(time)

reach_pulse <- reach_pulse %>%
  mutate(
    time = as.POSIXct(
      time,
      tz = "UTC"
    )
  ) %>%
  arrange(time)

basin_boundary <- st_transform(
  basin_boundary,
  st_crs(reaches_clean)
)

gage_point <- st_transform(
  gage_point,
  st_crs(reaches_clean)
)

# ------------------------------------------------------------
# 3. Prepare animated network data
# ------------------------------------------------------------

network_animation_data <- reaches_clean %>%
  select(
    reach_id,
    strahler_o,
    geometry
  ) %>%
  left_join(
    reach_pulse %>%
      select(
        time,
        reach_id,
        pulse_state
      ) %>%
      mutate(
        pulse_display = case_when(
          pulse_state == "active" ~
            "Active pulse",
          TRUE ~
            "No active pulse"
        )
      ),
    by = "reach_id"
  ) %>%
  mutate(
    strahler_factor = factor(
      strahler_o,
      levels = 1:7
    )
  ) %>%
  st_as_sf()

# ------------------------------------------------------------
# 4. Restrict animation to December 26 onward
# ------------------------------------------------------------

animation_times <- reach_pulse %>%
  filter(
    time >= animation_start
  ) %>%
  distinct(time) %>%
  arrange(time) %>%
  pull(time)

if (length(animation_times) == 0) {
  stop(
    "No animation times were found on or after December 26, 2004."
  )
}

event_animation_data <- event %>%
  filter(
    time >= animation_start
  ) %>%
  arrange(time)

plot_start <- animation_start

plot_end <- max(
  event$time,
  na.rm = TRUE
) + hours(4)

# ------------------------------------------------------------
# 5. Map limits and north arrow
# ------------------------------------------------------------

map_bbox <- st_bbox(
  basin_boundary
)

x_range <- as.numeric(
  map_bbox["xmax"] - map_bbox["xmin"]
)

y_range <- as.numeric(
  map_bbox["ymax"] - map_bbox["ymin"]
)

map_x_limits <- c(
  as.numeric(map_bbox["xmin"]) -
    0.03 * x_range,
  
  as.numeric(map_bbox["xmax"]) +
    0.03 * x_range
)

map_y_limits <- c(
  as.numeric(map_bbox["ymin"]) -
    0.03 * y_range,
  
  as.numeric(map_bbox["ymax"]) +
    0.18 * y_range
)

north_x <- as.numeric(
  map_bbox["xmax"]
) - 0.08 * x_range

north_y_bottom <- as.numeric(
  map_bbox["ymax"]
) + 0.04 * y_range

north_y_top <- as.numeric(
  map_bbox["ymax"]
) + 0.11 * y_range

# ------------------------------------------------------------
# 6. Calculate peaks and chart limits
# ------------------------------------------------------------

discharge_peak <- event %>%
  filter(
    !is.na(discharge_m3s)
  ) %>%
  slice_max(
    order_by = discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

precipitation_peak <- event %>%
  filter(
    !is.na(precip_mm)
  ) %>%
  slice_max(
    order_by = precip_mm,
    n = 1,
    with_ties = FALSE
  )

discharge_y_max <- max(
  event_animation_data$discharge_m3s,
  na.rm = TRUE
) * 1.35

precipitation_y_max <- max(
  event_animation_data$precip_mm,
  na.rm = TRUE
) * 1.35

discharge_peak_label <- paste0(
  "Peak: ",
  number(
    discharge_peak$discharge_m3s,
    accuracy = 0.01
  ),
  " m³/s\n",
  format(
    discharge_peak$time,
    "%d %b %Y %H:%M UTC"
  )
)

precipitation_peak_label <- paste0(
  "Peak: ",
  number(
    precipitation_peak$precip_mm,
    accuracy = 0.01
  ),
  " mm/hr\n",
  format(
    precipitation_peak$time,
    "%d %b %Y %H:%M UTC"
  )
)

# ------------------------------------------------------------
# 7. Prepare the lag annotation
# ------------------------------------------------------------

lag_hours <- 15

lag_start_time <- discharge_peak$time -
  hours(lag_hours)

lag_end_time <- discharge_peak$time

lag_y <- discharge_y_max * 0.86

lag_tick_height <- discharge_y_max * 0.035

lag_line <- data.frame(
  x = lag_start_time,
  xend = lag_end_time,
  y = lag_y,
  yend = lag_y
)

lag_ticks <- data.frame(
  x = c(
    lag_start_time,
    lag_end_time
  ),
  xend = c(
    lag_start_time,
    lag_end_time
  ),
  y = c(
    lag_y - lag_tick_height,
    lag_y - lag_tick_height
  ),
  yend = c(
    lag_y + lag_tick_height,
    lag_y + lag_tick_height
  )
)

lag_label <- data.frame(
  x = lag_start_time +
    (lag_end_time - lag_start_time) / 2,
  y = lag_y + lag_tick_height * 1.5,
  label = "15-hour lag"
)

# ------------------------------------------------------------
# 8. Create a new frame folder
# ------------------------------------------------------------

frames_dir <- file.path(
  tempdir(),
  "elder_creek_phase_7_final_frames"
)

dir.create(
  frames_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

# ------------------------------------------------------------
# 9. Create synchronized frames
# ------------------------------------------------------------

for (
  frame_number in seq_along(animation_times)
) {
  
  current_time <- animation_times[frame_number]
  
  current_network <- network_animation_data %>%
    filter(
      time == current_time
    )
  
  current_event_hour <- as.integer(
    difftime(
      current_time,
      min(event$time),
      units = "hours"
    )
  )
  
  current_header <- paste(
    "Elder Creek Watershed | USGS Gage 11379500 |",
    format(
      current_time,
      "%d %B %Y, %H:%M UTC"
    ),
    "| Event hour",
    current_event_hour
  )
  
  # ----------------------------------------------------------
  # Panel 1 — modeled network pulse
  # ----------------------------------------------------------
  
  frame_network <- ggplot() +
    
    geom_sf(
      data = basin_boundary,
      fill = "white",
      color = "black",
      linewidth = 0.9
    ) +
    
    geom_sf(
      data = current_network,
      aes(
        color = pulse_display,
        linewidth = strahler_factor
      ),
      lineend = "round",
      alpha = 0.98
    ) +
    
    geom_sf(
      data = gage_point,
      aes(
        shape = "USGS gage 11379500"
      ),
      color = "#C44E3B",
      size = 3.2,
      inherit.aes = FALSE
    ) +
    
    geom_segment(
      aes(
        x = north_x,
        xend = north_x,
        y = north_y_bottom,
        yend = north_y_top
      ),
      color = "#17324D",
      linewidth = 0.8,
      arrow = grid::arrow(
        length = grid::unit(
          0.12,
          "inches"
        ),
        type = "closed"
      ),
      inherit.aes = FALSE
    ) +
    
    annotate(
      "text",
      x = north_x,
      y = north_y_top +
        0.025 * y_range,
      label = "N",
      color = "#17324D",
      fontface = "bold",
      size = 4
    ) +
    
    scale_color_manual(
      name = "Pulse state",
      values = c(
        "Active pulse" = "#00AEEF",
        "No active pulse" = "#D9D9D9"
      )
    ) +
    
    scale_shape_manual(
      name = "Gage location",
      values = c(
        "USGS gage 11379500" = 16
      )
    ) +
    
    scale_linewidth_manual(
      name = "Strahler order",
      values = c(
        "1" = 0.35,
        "2" = 0.48,
        "3" = 0.62,
        "4" = 0.78,
        "5" = 0.98,
        "6" = 1.20,
        "7" = 1.45
      ),
      breaks = as.character(1:7)
    ) +
    
    coord_sf(
      xlim = map_x_limits,
      ylim = map_y_limits,
      expand = FALSE,
      clip = "off"
    ) +
    
    labs(
      title = "1. Modeled network pulse",
      subtitle = "Length-based effective travel-time model"
    ) +
    
    theme_void() +
    
    theme(
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = "#17324D"
      ),
      plot.subtitle = element_text(
        size = 10,
        color = "#66727D"
      ),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.title = element_text(
        size = 9,
        face = "bold"
      ),
      legend.text = element_text(
        size = 8
      )
    )
  
  # ----------------------------------------------------------
  # Panel 2 — observed discharge
  # ----------------------------------------------------------
  
  frame_discharge <- ggplot(
    event_animation_data,
    aes(
      x = time,
      y = discharge_m3s
    )
  ) +
    
    geom_line(
      color = "#17324D",
      linewidth = 0.9
    ) +
    
    geom_vline(
      xintercept = as.numeric(current_time),
      color = "#C44E3B",
      linewidth = 0.8
    ) +
    
    geom_segment(
      data = lag_line,
      aes(
        x = x,
        xend = xend,
        y = y,
        yend = yend
      ),
      inherit.aes = FALSE,
      color = "#17324D",
      linewidth = 0.6
    ) +
    
    geom_segment(
      data = lag_ticks,
      aes(
        x = x,
        xend = xend,
        y = y,
        yend = yend
      ),
      inherit.aes = FALSE,
      color = "#17324D",
      linewidth = 0.6
    ) +
    
    geom_text(
      data = lag_label,
      aes(
        x = x,
        y = y,
        label = label
      ),
      inherit.aes = FALSE,
      color = "#17324D",
      fontface = "bold",
      size = 3.2,
      vjust = 0
    ) +
    
    geom_point(
      data = discharge_peak,
      aes(
        x = time,
        y = discharge_m3s
      ),
      inherit.aes = FALSE,
      color = "#17324D",
      size = 3.2
    ) +
    
    geom_label(
      data = discharge_peak,
      aes(
        x = time + hours(3),
        y = discharge_m3s,
        label = discharge_peak_label
      ),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = -0.2,
      color = "#17324D",
      fill = "white",
      size = 3.0,
      label.size = 0.2
    ) +
    
    scale_x_datetime(
      limits = c(
        plot_start,
        plot_end
      ),
      timezone = "UTC",
      date_labels = "%b %d\n%H:%M",
      expand = c(
        0,
        0
      )
    ) +
    
    scale_y_continuous(
      limits = c(
        0,
        discharge_y_max
      ),
      labels = label_comma(),
      expand = expansion(
        mult = c(
          0,
          0.02
        )
      )
    ) +
    
    labs(
      title = "2. Observed discharge",
      subtitle = "USGS gage 11379500 | Observed only",
      x = "Time (UTC)",
      y = "Discharge (m³/s)"
    ) +
    
    theme_minimal() +
    
    theme(
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = "#17324D"
      ),
      plot.subtitle = element_text(
        size = 10,
        color = "#66727D"
      ),
      panel.grid.minor = element_blank()
    )
  
  # ----------------------------------------------------------
  # Panel 3 — observed hourly precipitation
  # ----------------------------------------------------------
  
  frame_precipitation <- ggplot(
    event_animation_data,
    aes(
      x = time,
      y = precip_mm
    )
  ) +
    
    geom_col(
      fill = "#58A9D4",
      width = 3600 * 0.82
    ) +
    
    geom_vline(
      xintercept = as.numeric(current_time),
      color = "#C44E3B",
      linewidth = 0.8
    ) +
    
    geom_point(
      data = precipitation_peak,
      aes(
        x = time,
        y = precip_mm
      ),
      inherit.aes = FALSE,
      color = "#17324D",
      size = 3.2
    ) +
    
    geom_label(
      data = precipitation_peak,
      aes(
        x = time + hours(3),
        y = precip_mm,
        label = precipitation_peak_label
      ),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = -0.2,
      color = "#17324D",
      fill = "white",
      size = 3.0,
      label.size = 0.2
    ) +
    
    scale_x_datetime(
      limits = c(
        plot_start,
        plot_end
      ),
      timezone = "UTC",
      date_labels = "%b %d\n%H:%M",
      expand = c(
        0,
        0
      )
    ) +
    
    scale_y_continuous(
      limits = c(
        0,
        precipitation_y_max
      ),
      expand = expansion(
        mult = c(
          0,
          0.02
        )
      )
    ) +
    
    labs(
      title = "3. Observed hourly precipitation",
      subtitle = "Elder Creek precipitation | December 2004",
      x = "Time (UTC)",
      y = "Precipitation (mm)"
    ) +
    
    theme_minimal() +
    
    theme(
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = "#17324D"
      ),
      plot.subtitle = element_text(
        size = 10,
        color = "#66727D"
      ),
      panel.grid.minor = element_blank()
    )
  
  # ----------------------------------------------------------
  # Persistent header panel
  # ----------------------------------------------------------
  
  frame_header <- ggplot() +
    
    annotate(
      "text",
      x = 0.01,
      y = 0.72,
      hjust = 0,
      vjust = 0.5,
      label =
        "Storm Pulse Through a Synthetic Stream Network",
      size = 8,
      fontface = "bold",
      color = "#17324D"
    ) +
    
    annotate(
      "text",
      x = 0.01,
      y = 0.20,
      hjust = 0,
      vjust = 0.5,
      label = current_header,
      size = 4.2,
      color = "#66727D"
    ) +
    
    coord_cartesian(
      xlim = c(
        0,
        1
      ),
      ylim = c(
        0,
        1
      ),
      expand = FALSE,
      clip = "off"
    ) +
    
    theme_void() +
    
    theme(
      plot.margin = margin(
        t = 8,
        r = 20,
        b = 2,
        l = 20
      )
    )
  
  # ----------------------------------------------------------
  # Combine the header and panels
  # ----------------------------------------------------------
  
  frame_body <-
    frame_network |
    (
      frame_discharge /
        frame_precipitation
    ) +
    
    plot_layout(
      widths = c(
        1.20,
        1.80
      ),
      heights = c(
        1.25,
        1.25
      )
    )
  
  frame_plot <-
    frame_header /
    frame_body +
    
    plot_layout(
      heights = c(
        0.18,
        1
      )
    )
  
  # Save each frame
  ggsave(
    filename = file.path(
      frames_dir,
      sprintf(
        "frame_%04d.png",
        frame_number
      )
    ),
    plot = frame_plot,
    width = 17,
    height = 11,
    units = "in",
    dpi = 120,
    bg = "white"
  )
}

# ------------------------------------------------------------
# 10. Create GIF and MP4 outputs
# ------------------------------------------------------------

# ============================================================
# Export GIF and MP4 files
# ============================================================

if (!requireNamespace("av", quietly = TRUE)) {
  install.packages("av")
}

library(av)

# Collect the saved PNG frames
frame_files <- list.files(
  frames_dir,
  pattern = "^frame_[0-9]+\\.png$",
  full.names = TRUE
)

frame_files <- frame_files[
  order(frame_files)
]

# Create the GIF
animation_images <- magick::image_read(
  frame_files
)

gif_animation <- magick::image_animate(
  animation_images,
  fps = 5,
  loop = 0
)

gif_output <- paste0(
  "D:/watershed-project/outputs/",
  "elder_creek_phase_7_bright_header_dec26.gif"
)

magick::image_write(
  gif_animation,
  path = gif_output
)

# Create the MP4
mp4_output <- paste0(
  "D:/watershed-project/outputs/",
  "elder_creek_phase_7_bright_header_dec26.mp4"
)

av::av_encode_video(
  input = frame_files,
  output = mp4_output,
  framerate = 5
)

# Confirm both files were created
print(gif_output)
print(file.exists(gif_output))

print(mp4_output)
print(file.exists(mp4_output))