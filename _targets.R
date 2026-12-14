# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)
# Set target options:
tar_option_set(
  # Load necessary packages
  packages = c("sf", "ggplot2")
)
# Source all necessary functions
tar_source("r/targets_functions.R")

# Set the data directory that is simlink'ed to Box
# Box is where we'll store all data - including raw, processed, output, and the targets data store
# For Gavin, I ran ln -s "/Users/gmcdonald/Library/CloudStorage/Box-Box/piracy-data" "/Users/gmcdonald/github/piracy-shipping/data"
box_directory <- here::here("data")
# Now set the targets store to a _targets folder in this Box directory
targets::tar_config_set(store = file.path(box_directory, "_targets"))

# Set up billing and project info for BigQuery
# Not that this requires authentication, so not all users will be able to do this
bq_billing_project <- "mex-fisheries" # JC's UMiami billing project
bq_data_project <- "emlab-gcp" # Where the piracy project lives
bq_dataset <- "piracy" # The dataset name for this project

# Set ggplot theme for all plots
ggplot2::theme_set(ggplot2::theme_minimal(base_size = 7))


# Note: Any target name that includes _bq at the end creates a table on BigQuery
# in the emlab-gcp.piracy dataset
# File targets use paths relative to the project root, not here::here(). The
# store records these paths, so absolute paths only match one person's machine.
list(
  # Set version of model run
  tar_target(
    name = model_version,
    "20260420"
  ),
  # Set study period range
  # We will only pull GFW data for this time range
  # These should be a character format YYYY-MM-DD
  tar_target(
    name = study_period_starting_date,
    "2012-01-01"
  ),
  tar_target(
    name = study_period_ending_date,
    "2023-12-31"
  ),
  # Load ASAM data that was verified by JC's students
  tar_file_read(
    name = asam_data,
    command = "data/processed/clean_asam_data.gpkg",
    read = sf::read_sf(!!.x) |>
      # Standard is to have geometry column called geom
      dplyr::rename(geometry = geom) |>
      # Ensure date of occurrance is in UTC, not local time (see: https://github.com/renatomolinah/piracy-shipping/pull/9)
      dplyr::mutate(dateofocc = lubridate::with_tz(dateofocc, tzone = "UTC")) |>
      # Also make clean mdy date column
      dplyr::mutate(date = format(dateofocc, "%m/%d/%Y") |> lubridate::mdy()) |>
      # Create lon and lat columns: https://stackoverflow.com/a/61745776
      # We'll need these for BQ
      {
        \(.) {
          dplyr::mutate(
            .,
            lon = sf::st_coordinates(.)[, 1],
            lat = sf::st_coordinates(.)[, 2]
          )
        }
      }() |>
      # Filter to just attacks within our study period
      dplyr::filter(date >= lubridate::ymd(study_period_starting_date)) |>
      dplyr::filter(date <= lubridate::ymd(study_period_ending_date))
  ),
  # Upload ASAM data to BQ
  tar_target(
    name = asam_data_bq,
    upload_df_to_bq(
      df_to_upload = asam_data |>
        # Don't need geometry column anymore
        sf::st_drop_geometry(),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("asam_data_v_", model_version)
    )
  ),
  # Create hotspot cluster bounding boxes, using attacks for a given year range
  tar_target(
    name = hotspots,
    generate_hotspot_boundaries(
      asam_data,
      year_min = 2012,
      year_max = 2023
    )
  ),
  # Using hotspot cluster bounding boxes, assign hotspot to each asam attack
  tar_target(
    name = asam_with_hotspots,
    generate_asam_with_hotspots(asam_data, hotspots)
  ),
  # Create SQL code for hotspot cluster bounding boxes
  # This will go into the gridded SQL queries
  tar_target(
    name = hotspots_sql,
    generate_hotspot_sql(hotspots)
  ),
  # Weather aggregation pixel size
  # All weather will be aggregated to this pixel size,
  # to match the level that gridded voyage data is aggregated to
  tar_target(
    name = weather_pixel_size,
    5
  ),
  # Process monthly ERA5 wind (0.25 degrees, 2012-2023, downloaded 2025-08-05)
  # to 5x5 degree grids. See process_wind_data() for the source.
  tar_file_read(
    name = wind_data,
    command = "data/raw/era5_wind/era5_monthly_average_wind_08052025.nc",
    read = process_wind_data(!!.x, pixel_size = weather_pixel_size)
  ),
  # Upload monthly wind data to BQ
  tar_target(
    name = wind_data_bq,
    upload_df_to_bq(
      df_to_upload = wind_data,
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "wind_data_",
        weather_pixel_size,
        "_v_",
        model_version
      )
    )
  ),
  # Process monthly ERA5 wave height (0.5 degrees, 2012-2023, downloaded
  # 2025-08-05) to 5x5 degree grids. See process_wave_data() for the source.
  tar_file_read(
    name = wave_data,
    command = file.path(
      "data/raw/era5_surface_wave_height",
      "era5_monthly_average_wave_08052025.nc"
    ),
    read = process_wave_data(!!.x, pixel_size = weather_pixel_size)
  ),
  # Upload monthly wave data to BQ
  tar_target(
    name = wave_data_bq,
    upload_df_to_bq(
      df_to_upload = wave_data,
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "wave_data_",
        weather_pixel_size,
        "_v_",
        model_version
      )
    )
  ),
  # Process fuel data, downloaded from Bunker Index
  # This interpolates missing dates using price from previous date
  tar_file_read(
    name = fuel_data,
    command = file.path(
      "data/raw/bunker_index/april_9_2026_download",
      "bix_world_ifo_380_index.csv"
    ),
    read = process_fuel_data(!!.x)
  ),
  # Upload fuel price data to BQ
  tar_target(
    fuel_data_bq,
    upload_df_to_bq(
      df_to_upload = fuel_data,
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("fuel_prices_v_", model_version)
    )
  ),
  # Generate vessel characteristic info and save on BigQuery
  tar_file_read(
    name = vessel_info_bq,
    command = "sql/vessel_info.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("vessel_info_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Get voyage trip info in BigQuery
  tar_file_read(
    name = voyage_info_bq,
    command = "sql/voyage_info.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("voyage_info_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Process ungridded, raw AIS messages
  # This ungridded dataset will serve as the basis of all gridded and voyage-level datasets
  tar_file_read(
    name = ungridded_data_bq,
    command = "sql/ungridded_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("ungridded_data_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Keep only these trips
  # Apply some rules-of-thumb filters to remove potentially erroneous trips
  # i.e., trips > 60 days, distance greater than earth's circumfrence, from port = to port,
  # distance greater than4x average trip distance
  # remove trips with measured AIS ping distance less than haversine distance (want to make sure we have enough pings to capture voyage trajectory, for determining pirate attacks)
  # remove trips that have less than 1 ping per ~555km (the distance of a 5x5 degree pixel at the equator) (want to make sure we have enough pings to capture voyage trajectory, for determining pirate attacks)
  # First, let's just make trip-level summary stats
  tar_file_read(
    name = trip_summary_stats_for_filtering_bq,
    command = "sql/trip_summary_stats_for_filtering.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "trip_summary_stats_for_filtering_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  tar_file_read(
    name = keep_these_trips_bq,
    command = "sql/keep_these_trips.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          trip_summary_stats_for_filtering_table = trip_summary_stats_for_filtering_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("keep_these_trips_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Now make trip-level weather data, which will be merged with the voyage-level data
  # This aggregate
  # weather data to the trip level, by averaging weather conditions over the route pixels and time of each trip
  tar_file_read(
    name = trip_level_weather_bq,
    command = "sql/trip_level_weather_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = weather_pixel_size,
          wind_table = wind_data_bq$tableReference$tableId,
          wave_table = wave_data_bq$tableReference$tableId,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("trip_level_weather_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Aggregate ungridded data to level of trip departure date and 5x5 degree pixels
  # This will eventually further be aggregated to the voyage-level for the voyage-level analysis
  tar_file_read(
    name = gridded_data_5_bq,
    command = "sql/gridded_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 5,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_5_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For robustness check, make another version of this table that is 3x3 degrees
  tar_file_read(
    name = gridded_data_3_bq,
    command = "sql/gridded_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_3_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For robustness check, make another version of this table that is 7x7 degrees
  tar_file_read(
    name = gridded_data_7_bq,
    command = "sql/gridded_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 7,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_7_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Aggregate ungridded data to level of shipping activity date and 0.5x0.5 degree pixels
  # This will be the basis of the grid-level analysis
  tar_file_read(
    name = gridded_data_0_5_bq,
    command = "sql/gridded_data_0_5.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 0.5,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_0_5_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Make 0.1x0.1 degree version for grid-level analysis robustness checks
  tar_file_read(
    name = gridded_data_0_1_bq,
    command = "sql/gridded_data_0_5.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 0.1,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_0_1_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Make 1x1 degree version for grid-level analysis robustness checks
  tar_file_read(
    name = gridded_data_1_bq,
    command = "sql/gridded_data_0_5.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 1,
          hotspots = hotspots_sql,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_data_1_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Generate some gridded pirate attack data, for the grid-level analysis
  tar_file_read(
    name = gridded_pirate_attacks_0_5_bq,
    command = "sql/gridded_pirate_attacks.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 0.5,
          hotspots = hotspots_sql,
          asam_data_table = asam_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_pirate_attacks_0_5_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For each attack, find the 0.5 degree pixels within two pixels of the attack
  # pixel (second-order queen neighbors)
  tar_file_read(
    name = attack_queen_neighbors_0_5_bq,
    command = "sql/attack_queen_neighbors.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 0.5,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("attack_queen_neighbors_0_5_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Make a 1x1 degree variant for robustness checks
  tar_file_read(
    name = gridded_pirate_attacks_1_bq,
    command = "sql/gridded_pirate_attacks.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 1,
          hotspots = hotspots_sql,
          asam_data_table = asam_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_pirate_attacks_1_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Make a 0.1x0.1 degree variant for robustness checks
  tar_file_read(
    name = gridded_pirate_attacks_0_1_bq,
    command = "sql/gridded_pirate_attacks.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 0.1,
          hotspots = hotspots_sql,
          asam_data_table = asam_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_pirate_attacks_0_1_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Also make a 5x5 degree version, for making figures
  tar_file_read(
    name = gridded_pirate_attacks_5_bq,
    command = "sql/gridded_pirate_attacks.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 5,
          hotspots = hotspots_sql,
          asam_data_table = asam_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_pirate_attacks_5_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Here we summarize aggregate spatial shipping activity at 0.5x0.5 degrees, for making a global map
  tar_file_read(
    name = aggregate_spatial_shipping_activity_bq,
    command = "sql/aggregate_spatial_shipping_activity.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          gridded_data_table = gridded_data_0_5_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "aggregate_spatial_shipping_activity_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Pull gridded shipipng data locally
  tar_target(
    name = aggregate_spatial_shipping_activity,
    pull_gfw_data_locally(
      bq_table_name = aggregate_spatial_shipping_activity_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    ) |>
      save_as_csv(here::here(
        paste0(
          "data/processed/aggregate_spatial_shipping_activity_",
          model_version,
          ".csv"
        )
      ))
  ),
  # Process the total number of attacks that occurred along each route, by trip, over a rolling time window
  # Run the query to generate total_rolling_route_attacks_per_trip_sql
  # First do 5 degree version
  tar_file_read(
    name = total_rolling_route_attacks_per_trip_5_degrees_bq,
    command = "sql/total_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 5,
          gridded_data_table = gridded_data_5_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "total_rolling_route_attacks_per_trip_5_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Also do 3 degree version
  tar_file_read(
    name = total_rolling_route_attacks_per_trip_3_degrees_bq,
    command = "sql/total_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          gridded_data_table = gridded_data_3_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "total_rolling_route_attacks_per_trip_3_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Also do 7 degree version
  tar_file_read(
    name = total_rolling_route_attacks_per_trip_7_degrees_bq,
    command = "sql/total_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 7,
          gridded_data_table = gridded_data_7_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "total_rolling_route_attacks_per_trip_7_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Process the average number of attacks that occurred along previous trips for each route, by trip, over a rolling time window
  # Run the query to generate average_rolling_route_attacks_per_trip_sql
  tar_file_read(
    name = average_rolling_route_attacks_per_trip_5_degrees_bq,
    command = "sql/average_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 5,
          gridded_data_table = gridded_data_5_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "average_rolling_route_attacks_per_trip_5_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Also do 3 degree version
  tar_file_read(
    name = average_rolling_route_attacks_per_trip_3_degrees_bq,
    command = "sql/average_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          gridded_data_table = gridded_data_3_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "average_rolling_route_attacks_per_trip_3_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Also do 3 degree version
  tar_file_read(
    name = average_rolling_route_attacks_per_trip_7_degrees_bq,
    command = "sql/average_rolling_route_attacks_per_trip.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 7,
          gridded_data_table = gridded_data_7_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          asam_data_table = asam_data_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "average_rolling_route_attacks_per_trip_7_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Process voyage-level data, which aggregates gridded data
  # Run query to generate voyage-level data and save on BigQuery
  tar_file_read(
    name = voyage_data_bq,
    command = "sql/voyage_data.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 5,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          fuel_price_table = fuel_data_bq$tableReference$tableId,
          trip_level_weather_table = trip_level_weather_bq$tableReference$tableId,
          gridded_data_5_table = gridded_data_5_bq$tableReference$tableId,
          gridded_data_3_table = gridded_data_3_bq$tableReference$tableId,
          gridded_data_7_table = gridded_data_7_bq$tableReference$tableId,
          total_rolling_route_attacks_per_trip_5_table = total_rolling_route_attacks_per_trip_5_degrees_bq$tableReference$tableId,
          total_rolling_route_attacks_per_trip_3_table = total_rolling_route_attacks_per_trip_3_degrees_bq$tableReference$tableId,
          total_rolling_route_attacks_per_trip_7_table = total_rolling_route_attacks_per_trip_7_degrees_bq$tableReference$tableId,
          average_rolling_route_attacks_per_trip_5_table = average_rolling_route_attacks_per_trip_5_degrees_bq$tableReference$tableId,
          average_rolling_route_attacks_per_trip_3_table = average_rolling_route_attacks_per_trip_3_degrees_bq$tableReference$tableId,
          average_rolling_route_attacks_per_trip_7_table = average_rolling_route_attacks_per_trip_7_degrees_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "voyage_data_5_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Get unique years contained in voyage_data, so we can download them one at a time
  tar_target(
    name = voyage_data_years,
    get_years_of_voyage_data(
      bq_table_name = voyage_data_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    )
  ),
  # Now download voyage data, one year at a time
  tar_target(
    name = voyage_data_files,
    voyage_data_years |>
      download_year_of_voyage_data(
        bq_table_name = voyage_data_bq$tableReference$tableId,
        bq_billing_project = bq_billing_project
      ),
    pattern = map(voyage_data_years)
  ),
  # Years of attack sphere data, so we can download them one at a time
  tar_target(
    name = attack_sphere_data_years,
    seq(
      lubridate::year(study_period_starting_date),
      lubridate::year(study_period_ending_date)
    )
  ),
  # Gulf of Guinea hotspot bounding box, to select attacks for the rings below
  tar_target(
    name = gulf_of_guinea_hotspot,
    dplyr::filter(hotspots, cluster == "hotspot_gulf_of_guinea")
  ),
  # Daily shipping activity, costs, and emissions in rings around each attack
  # in the Gulf of Guinea hotspot: 0-80, 80-160, 160-300, and 300-450 km
  tar_file_read(
    name = attack_sphere_rings_bq,
    command = "sql/attack_sphere_rings.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          sphere_radius_km = 450,
          ring_inner_radii_km = "0, 80, 160, 300",
          lon_min = gulf_of_guinea_hotspot$lon_min,
          lon_max = gulf_of_guinea_hotspot$lon_max,
          lat_min = gulf_of_guinea_hotspot$lat_min,
          lat_max = gulf_of_guinea_hotspot$lat_max,
          asam_data_table = asam_data_bq$tableReference$tableId,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          fuel_price_table = fuel_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "attack_sphere_rings_gulf_of_guinea_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Download the rings one year at a time, with zeros, for collaborators who
  # use Box and not BigQuery
  tar_target(
    name = attack_sphere_rings_files,
    download_year_of_bq_table(
      year = attack_sphere_data_years,
      bq_table_name = attack_sphere_rings_bq$tableReference$tableId,
      date_column = "date",
      order_by = c(
        "attack_id",
        "inner_radius_km",
        "best_vessel_type",
        "best_vessel_type_cargo",
        "registry_vessel_type_any_cargo",
        "registry_vessel_type_always_cargo",
        "date"
      ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_billing_project = bq_billing_project
    ),
    pattern = map(attack_sphere_data_years),
    format = "file"
  ),
  # The same rings, also split by vessel size: tonnage deciles, the same as in
  # code/0.0_data_set_up.R. Summed over deciles, it gives
  # attack_sphere_rings_bq. It's about 500 GB, so it's partitioned by year and
  # clustered by attack, to keep queries on part of it cheap.
  tar_file_read(
    name = attack_sphere_rings_tonnage_decile_bq,
    command = "sql/attack_sphere_rings_tonnage_decile.sql",
    read = run_gfw_query_partitioned(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          sphere_radius_km = 450,
          ring_inner_radii_km = "0, 80, 160, 300",
          lon_min = gulf_of_guinea_hotspot$lon_min,
          lon_max = gulf_of_guinea_hotspot$lon_max,
          lat_min = gulf_of_guinea_hotspot$lat_min,
          lat_max = gulf_of_guinea_hotspot$lat_max,
          asam_data_table = asam_data_bq$tableReference$tableId,
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          vessel_info_table = vessel_info_bq$tableReference$tableId,
          voyage_data_table = voyage_data_bq$tableReference$tableId,
          fuel_price_table = fuel_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "attack_sphere_rings_tonnage_decile_gulf_of_guinea_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project,
      partition_by = "DATE_TRUNC(date, YEAR)",
      cluster_by = "attack_id"
    ),
  ),
  # Download the rings by vessel size one year at a time, with zeros, for
  # collaborators who use Box and not BigQuery. About 96% of rows are 0s, so
  # only the rows with trips are downloaded and the 0s are filled in locally.
  tar_target(
    name = attack_sphere_rings_tonnage_decile_files,
    download_year_of_zero_filled_bq_table(
      year = attack_sphere_data_years,
      bq_table_name = attack_sphere_rings_tonnage_decile_bq$tableReference$tableId,
      date_column = "date",
      cell_columns = c(
        "attack_id",
        "inner_radius_km",
        "outer_radius_km",
        "date",
        "date_has_attack"
      ),
      group_columns = c(
        "best_vessel_type",
        "best_vessel_type_cargo",
        "registry_vessel_type_any_cargo",
        "registry_vessel_type_always_cargo",
        "tonnage_decile"
      ),
      count_column = "number_trips",
      order_by = c(
        "attack_id",
        "inner_radius_km",
        "best_vessel_type",
        "best_vessel_type_cargo",
        "registry_vessel_type_any_cargo",
        "registry_vessel_type_always_cargo",
        "tonnage_decile",
        "date"
      ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_billing_project = bq_billing_project
    ),
    pattern = map(attack_sphere_data_years),
    format = "file"
  ),
  # Weather in the same rings ----
  # Attacks in the Gulf of Guinea hotspot: the same ones that
  # sql/attack_sphere_rings.sql selects from asam_data_bq
  tar_target(
    name = gulf_of_guinea_attacks,
    asam_data |>
      sf::st_drop_geometry() |>
      dplyr::filter(
        dplyr::between(
          lon,
          gulf_of_guinea_hotspot$lon_min,
          gulf_of_guinea_hotspot$lon_max
        ),
        dplyr::between(
          lat,
          gulf_of_guinea_hotspot$lat_min,
          gulf_of_guinea_hotspot$lat_max
        )
      ) |>
      dplyr::select(attack_id = reference, attack_lon = lon, attack_lat = lat)
  ),
  # Daily ERA5 wind (0.25 degrees) and wave height (0.5 degrees), one file per
  # year and variable, downloaded in March 2026. The 2017 v file was a copy
  # of the 2021 file, so it was downloaded again on 2026-12-14. See
  # make_ring_weather() for the source.
  tar_target(
    name = era5_daily_wind_u_files,
    stringr::str_glue(
      "data/raw/era5_wind/daily/wind_u_component/",
      "era5_wind_speed_u_component_daily_average_{attack_sphere_data_years}.nc"
    ),
    pattern = map(attack_sphere_data_years),
    format = "file"
  ),
  tar_target(
    name = era5_daily_wind_v_files,
    stringr::str_glue(
      "data/raw/era5_wind/daily/wind_v_component/",
      "era5_wind_speed_v_component_daily_average_{attack_sphere_data_years}.nc"
    ),
    pattern = map(attack_sphere_data_years),
    format = "file"
  ),
  tar_target(
    name = era5_daily_wave_files,
    stringr::str_glue(
      "data/raw/era5_surface_wave_height/daily/",
      "era5_surface_wave_height_daily_average_{attack_sphere_data_years}.nc"
    ),
    pattern = map(attack_sphere_data_years),
    format = "file"
  ),
  # Small cells (0.025 degrees, about 2.8 km) within 450 km of an attack, with
  # their area and whether they're at sea, to weight weather pixels by
  tar_target(
    name = gulf_of_guinea_ring_cells,
    make_ring_cells(gulf_of_guinea_attacks, sphere_radius_km = 450)
  ),
  # Wave pixels with data (the wave model's sea), from the first year
  tar_target(
    name = era5_wave_pixels_with_data,
    find_era5_pixels_with_data(
      era5_daily_wave_files[1],
      variable = "swh",
      ring_cells = gulf_of_guinea_ring_cells,
      pixel_degrees = 0.5
    )
  ),
  # Weight of each weather pixel in each ring: the share of the ring's sea
  # area that's in the pixel. Same rings as attack_sphere_rings_bq.
  tar_target(
    name = gulf_of_guinea_ring_wind_weights,
    make_ring_pixel_weights(
      gulf_of_guinea_attacks,
      ring_cells = gulf_of_guinea_ring_cells,
      pixel_degrees = 0.25,
      ring_inner_radii_km = c(0, 80, 160, 300),
      sphere_radius_km = 450
    )
  ),
  tar_target(
    name = gulf_of_guinea_ring_wave_weights,
    make_ring_pixel_weights(
      gulf_of_guinea_attacks,
      ring_cells = gulf_of_guinea_ring_cells,
      pixel_degrees = 0.5,
      ring_inner_radii_km = c(0, 80, 160, 300),
      sphere_radius_km = 450,
      pixels_with_data = era5_wave_pixels_with_data
    )
  ),
  # Daily wind and wave height in each ring around each attack, one year at a
  # time. Join to the traffic data by attack_id, date, inner_radius_km, and
  # outer_radius_km.
  tar_target(
    name = attack_sphere_ring_weather,
    make_ring_weather(
      year = attack_sphere_data_years,
      wind_u_file = era5_daily_wind_u_files,
      wind_v_file = era5_daily_wind_v_files,
      wave_file = era5_daily_wave_files,
      wind_weights = gulf_of_guinea_ring_wind_weights,
      wave_weights = gulf_of_guinea_ring_wave_weights
    ),
    pattern = map(
      attack_sphere_data_years,
      era5_daily_wind_u_files,
      era5_daily_wind_v_files,
      era5_daily_wave_files
    )
  ),
  # Save the ring weather for collaborators who use Box, and upload it to
  # BigQuery to join to the traffic tables there
  tar_target(
    name = attack_sphere_ring_weather_file,
    {
      directory <- file.path(
        "data/processed",
        paste0("attack_sphere_ring_weather_gulf_of_guinea_v_", model_version)
      )
      dir.create(directory, showWarnings = FALSE)
      save_as_parquet(
        attack_sphere_ring_weather,
        file.path(directory, paste0(basename(directory), ".parquet"))
      )
    },
    format = "file"
  ),
  tar_target(
    name = attack_sphere_ring_weather_bq,
    upload_df_to_bq_in_chunks(
      df_to_upload = attack_sphere_ring_weather,
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "attack_sphere_ring_weather_gulf_of_guinea_v_",
        model_version
      )
    )
  ),
  # Make figure with global map showing attacks shipping activity
  # As well as time series of attack
  tar_file_read(
    name = map_with_attack_timeseries_figure,
    command = aggregate_spatial_shipping_activity,
    make_map_with_attack_timeseries_figure(
      asam_with_hotspots,
      hotspots,
      readr::read_csv(!!.x),
      attack_year_min = 2012,
      attack_year_max = 2023
    )
  ),
  # Summarize annual shipping activity by EEZ
  tar_file_read(
    name = shipping_activity_by_year_eez_bq,
    command = "sql/shipping_activity_by_year_eez.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("shipping_activity_by_year_eez_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # Pull the annual shipping activty by EEZ data locally, save as CSV
  tar_target(
    name = shipping_activity_by_year_eez_file,
    pull_gfw_data_locally(
      bq_table_name = shipping_activity_by_year_eez_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    ) |>
      save_as_csv(here::here(
        paste0(
          "data/processed/shipping_activity_by_year_eez_",
          model_version,
          ".csv"
        )
      )),
    format = "file"
  ),
  # For each route, find the 3 degree pixels and dates that vessels travel along
  tar_file_read(
    name = route_pixel_dates_bq,
    command = "sql/route_pixel_dates.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          gridded_data_table = gridded_data_0_5_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("route_pixel_dates_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For each route, find the pixels that vessels travel through across all time
  tar_file_read(
    name = route_pixels_all_time_bq,
    command = "sql/route_pixels_all_time.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          gridded_data_table = gridded_data_0_5_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("route_pixels_all_time_v_", model_version),
      bq_billing_project = bq_billing_project
    ),
  ),
  tar_file_read(
    name = gridded_pirate_attacks_3_bq,
    command = "sql/gridded_pirate_attacks.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          pixel_size = 3,
          hotspots = hotspots_sql,
          asam_data_table = asam_data_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0("gridded_pirate_attacks_3_v_", model_version),
      bq_billing_project = bq_billing_project
    )
  ),
  # For all combinations of route and every possible date,
  # determine if an attack happened along the route on that date
  # Define routes as the pixels that voyages passed through across all time
  # Use 90% threshold - 90% of voyages need to have passed through pixel for it to be considered on the route
  tar_file_read(
    name = route_all_time_date_has_attack_90p_threshold_bq,
    command = "sql/route_all_time_date_has_attack.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          route_pixels_all_time_table = route_pixels_all_time_bq$tableReference$tableId,
          gridded_attack_table = gridded_pirate_attacks_3_bq$tableReference$tableId,
          fraction_route_trips_through_pixel_min_threshold = 0.9,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "route_all_time_date_has_attack_90p_threshold_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # Use 75% threshold - 75% of voyages need to have passed through pixel for it to be considered on the route
  tar_file_read(
    name = route_all_time_date_has_attack_75p_threshold_bq,
    command = "sql/route_all_time_date_has_attack.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          route_pixels_all_time_table = route_pixels_all_time_bq$tableReference$tableId,
          gridded_attack_table = gridded_pirate_attacks_3_bq$tableReference$tableId,
          fraction_route_trips_through_pixel_min_threshold = 0.75,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "route_all_time_date_has_attack_75p_threshold_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For all combinations of route and every possible date,
  # find pixels that voyages passed through before or on each date
  # so if a route hadn't actually been traversed before a particular date, there won't be any rows for that route-date
  tar_file_read(
    name = route_prior_date_pixels_bq,
    command = "sql/route_prior_date_pixels.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          route_pixel_dates_table = route_pixel_dates_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "route_prior_date_pixels_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    ),
  ),
  # For all combinations of route and every possible date,
  # determine if an attack happened along the route on that date
  # using routes as the pixels that voyages passed through before or on each date
  tar_file_read(
    name = route_prior_date_has_attack_bq,
    command = "sql/route_prior_date_has_attack.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          gridded_attack_table = gridded_pirate_attacks_3_bq$tableReference$tableId,
          route_pixel_dates_table = route_pixel_dates_bq$tableReference$tableId,
          study_period_starting_date = study_period_starting_date,
          study_period_ending_date = study_period_ending_date
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "route_prior_date_has_attack_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # Gather all individual AIS pings that were on trips that went through
  # either the Suez Canal, or around the Cape of Good Hope
  tar_file_read(
    name = suez_canal_or_cape_good_hope_pings_bq,
    command = "sql/suez_canal_or_cape_good_hope_pings.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          ungridded_data_table = ungridded_data_bq$tableReference$tableId,
          voyage_info_table = voyage_info_bq$tableReference$tableId,
          keep_these_trips_table = keep_these_trips_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "suez_canal_or_cape_good_hope_pings_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # Pull trip-level summary data for those that pass through suez canal or around cape of good hope
  tar_file_read(
    name = suez_canal_or_cape_good_hope_trip_level_bq,
    command = "sql/suez_canal_or_cape_good_hope_trip_level.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          suez_canal_or_cape_good_hope_pings_table = suez_canal_or_cape_good_hope_pings_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "suez_canal_or_cape_good_hope_trip_level_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # Pull summary of trips, by departure date, that go through either
  # suez canal or around cape of good hope
  tar_target(
    name = suez_canal_or_cape_good_hope_trip_level,
    pull_gfw_data_locally(
      bq_table_name = suez_canal_or_cape_good_hope_trip_level_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    )
  ),
  # Pull summary of trips, by departure date, that go through either
  # suez canal or around cape of good hope
  tar_target(
    name = suez_canal_or_cape_good_hope_trip_level_file,
    suez_canal_or_cape_good_hope_trip_level |>
      save_as_csv(here::here(
        paste0(
          "data/processed/suez_canal_or_cape_good_hope_trip_level_",
          model_version,
          ".csv"
        )
      )),
    format = "file"
  ),
  # summary of trips, by departure date, that go through either
  # suez canal or around cape of good hope
  tar_file_read(
    name = suez_canal_or_cape_good_hope_daily_trips_bq,
    command = "sql/suez_canal_or_cape_good_hope_daily_trips.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          suez_canal_or_cape_good_hope_pings_table = suez_canal_or_cape_good_hope_pings_bq$tableReference$tableId
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "suez_canal_or_cape_good_hope_daily_trips_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # Pull summary of trips, by departure date, that go through either
  # suez canal or around cape of good hope
  tar_target(
    name = suez_canal_or_cape_good_hope_daily_trips,
    pull_gfw_data_locally(
      bq_table_name = suez_canal_or_cape_good_hope_daily_trips_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    )
  ),
  # Pull summary of trips, by departure date, that go through either
  # suez canal or around cape of good hope
  tar_target(
    name = suez_canal_or_cape_good_hope_daily_trips_file,
    suez_canal_or_cape_good_hope_daily_trips |>
      save_as_csv(here::here(
        paste0(
          "data/processed/suez_canal_or_cape_good_hope_daily_trips_",
          model_version,
          ".csv"
        )
      )),
    format = "file"
  ),
  # summary of annual spatial activity in 2012 and 2023, that go through either
  # suez canal or around cape of good hope
  tar_file_read(
    name = suez_canal_or_cape_good_hope_spatial_activity_bq,
    command = "sql/suez_canal_or_cape_good_hope_spatial_activity.sql",
    read = run_gfw_query(
      sql = readr::read_file(!!.x) |>
        stringr::str_glue(
          suez_canal_or_cape_good_hope_pings_table = suez_canal_or_cape_good_hope_pings_bq$tableReference$tableId,
          pixel_size = 0.5
        ),
      bq_data_project = bq_data_project,
      bq_dataset = bq_dataset,
      bq_table_name = paste0(
        "suez_canal_or_cape_good_hope_spatial_activity_v_",
        model_version
      ),
      bq_billing_project = bq_billing_project
    )
  ),
  # pull summary of annual spatial activity in 2012 and 2023, that go through either
  # suez canal or around cape of good hope
  tar_target(
    name = suez_canal_or_cape_good_hope_spatial_activity_file,
    pull_gfw_data_locally(
      bq_table_name = suez_canal_or_cape_good_hope_spatial_activity_bq$tableReference$tableId,
      bq_billing_project = bq_billing_project
    ) |>
      save_as_csv(here::here(
        paste0(
          "data/processed/suez_canal_or_cape_good_hope_spatial_activity_",
          model_version,
          ".csv"
        )
      )),
    format = "file"
  ),
  tar_target(
    suez_canal_cape_good_hope_timeseries_figure,
    make_suez_canal_cape_good_hope_timeseries_figure(
      asam_with_hotspots,
      asam_data,
      suez_canal_or_cape_good_hope_daily_trips
    )
  )
)
