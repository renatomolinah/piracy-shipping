# This function pulls the necessary GFW data
# This requires special permissions, and is also very expensive to run, so will not be done often
# You can add any additional arguments for glue to make substitutions to the query, as necessary
run_gfw_query <- function(
  sql,
  bq_data_project,
  bq_dataset,
  bq_table_name,
  bq_billing_project,
  ...
) {
  table <- bigrquery::bq_table(
    project = bq_data_project,
    table = bq_table_name,
    dataset = bq_dataset
  )

  # Run query and save on BQ. We don't pull this locally yet.
  bigrquery::bq_project_query(
    bq_billing_project,
    sql,
    destination_table = table,
    use_legacy_sql = FALSE,
    allowLargeResults = TRUE,
    write_disposition = "WRITE_TRUNCATE"
  )

  # Return metadata, for targets to know that something chabged
  bigrquery::bq_table_meta(table)
}

#' Run a query and save it as a partitioned, clustered BigQuery table
#'
#' @description Like run_gfw_query(), but the table is partitioned and
#'   clustered, so queries that filter on those columns (e.g., one year) only
#'   scan, and pay for, that part of the table.
#' @param sql Query to run: a single SELECT statement, with no temporary
#'   functions.
#' @param bq_data_project BigQuery project to save the table in.
#' @param bq_dataset BigQuery dataset to save the table in.
#' @param bq_table_name Name of the table.
#' @param bq_billing_project Project to bill the query to.
#' @param partition_by Partitioning expression, e.g. `DATE_TRUNC(date, YEAR)`.
#' @param cluster_by Character vector of up to 4 columns to cluster by.
#' @return Table metadata, so targets can tell when the table changes.
run_gfw_query_partitioned <- function(
  sql,
  bq_data_project,
  bq_dataset,
  bq_table_name,
  bq_billing_project,
  partition_by,
  cluster_by
) {
  table <- bigrquery::bq_table(
    project = bq_data_project,
    table = bq_table_name,
    dataset = bq_dataset
  )

  # bq_project_query() can't set partitioning or clustering on its
  # destination table, so we create the table in the query instead
  glue::glue(
    "CREATE OR REPLACE TABLE `{bq_data_project}.{bq_dataset}.{bq_table_name}`
    PARTITION BY {partition_by}
    CLUSTER BY {paste(cluster_by, collapse = ', ')}
    AS
    {sql}"
  ) |>
    bigrquery::bq_perform_query(billing = bq_billing_project) |>
    bigrquery::bq_job_wait()

  bigrquery::bq_table_meta(table)
}

get_years_of_voyage_data <- function(bq_table_name, bq_billing_project) {
  # Get unique years
  years <- bigrquery::bq_project_query(
    bq_billing_project,
    glue::glue(
      "SELECT DISTINCT(EXTRACT(YEAR FROM departure_date)) year FROM `emlab-gcp.{bq_dataset}.{bq_table_name}`"
    )
  ) |>
    bigrquery::bq_table_download() |>
    dplyr::pull(year) |>
    sort()
}

download_year_of_voyage_data <- function(
  year,
  bq_table_name,
  bq_billing_project
) {
  # Create directory, if it doesn't exist yet
  if (
    !dir.exists(here::here(file.path(
      "data/processed",
      bq_table_name
    )))
  ) {
    dir.create(here::here(file.path(
      "data/processed",
      bq_table_name
    )))
  }

  # If download is already complete, just skip this year
  if (
    file.exists(here::here(file.path(
      "data/processed",
      bq_table_name,
      glue::glue("{bq_table_name}_{year}.parquet")
    )))
  ) {
    return(file.path(
      "data/processed",
      bq_table_name,
      glue::glue("{bq_table_name}_{year}.parquet")
    ))
  }

  bigrquery::bq_project_query(
    bq_billing_project,
    glue::glue(
      "SELECT * FROM emlab-gcp.{bq_dataset}.{bq_table_name} WHERE EXTRACT(year FROM departure_date) = {year}"
    )
  ) |>
    bigrquery::bq_table_download() |>
    save_as_parquet(here::here(file.path(
      "data/processed",
      bq_table_name,
      glue::glue("{bq_table_name}_{year}.parquet")
    )))
}

#' Download one year of a BigQuery table to a parquet file
#'
#' @description Pulls one year of a BigQuery table and saves it as a parquet
#'   file in `data/processed/<bq_table_name>/`, for collaborators who use Box
#'   and not BigQuery. Rows are sorted so the file compresses well and is easy
#'   to browse.
#' @param year Year to download.
#' @param bq_table_name Name of the BigQuery table.
#' @param date_column Name of the date column used to pick the year.
#' @param order_by Character vector of columns to sort the rows by.
#' @param bq_data_project BigQuery project holding the table.
#' @param bq_dataset BigQuery dataset holding the table.
#' @param bq_billing_project Project to bill the query to.
#' @param chunk_rows About how many rows to download at a time.
#' @return Path to the parquet file, relative to the project root.
download_year_of_bq_table <- function(
  year,
  bq_table_name,
  date_column,
  order_by,
  bq_data_project,
  bq_dataset,
  bq_billing_project,
  chunk_rows = 5e6
) {
  directory <- file.path("data/processed", bq_table_name)
  dir.create(directory, showWarnings = FALSE)
  path <- file.path(directory, glue::glue("{bq_table_name}_{year}.parquet"))

  # One year of the table, which BigQuery saves as a temporary table
  year_table <- bigrquery::bq_project_query(
    bq_billing_project,
    glue::glue(
      "SELECT * FROM `{bq_data_project}.{bq_dataset}.{bq_table_name}`
      WHERE EXTRACT(YEAR FROM {date_column}) = {year}"
    )
  )
  year_table_id <- paste(
    year_table$project,
    year_table$dataset,
    year_table$table,
    sep = "."
  )

  # bq_table_download() saves the whole download to temporary files before
  # reading it, and a year can be bigger than the free disk space. Its
  # start_index argument only works for the first page (bigrquery 1.5.1), so
  # we split the year into chunks by the first column we sort by instead.
  first_column <- order_by[1]
  rows_by_value <- bigrquery::bq_project_query(
    bq_billing_project,
    glue::glue(
      "SELECT {first_column} value, COUNT(*) n FROM `{year_table_id}`
      GROUP BY value ORDER BY value"
    )
  ) |>
    bigrquery::bq_table_download()
  chunks <- split(
    rows_by_value$value,
    (cumsum(rows_by_value$n) - rows_by_value$n) %/% chunk_rows
  )

  # The chunks are in sort order, so together they're sorted too
  year_data <- chunks |>
    purrr::map(\(values) {
      bigrquery::bq_project_query(
        bq_billing_project,
        glue::glue(
          "SELECT * FROM `{year_table_id}`
          WHERE {first_column} IN UNNEST(@values)
          ORDER BY {paste(order_by, collapse = ', ')}"
        ),
        parameters = list(values = bigrquery::bq_param_array(values))
      ) |>
        bigrquery::bq_table_download()
    }) |>
    dplyr::bind_rows()

  # Rows with a missing value in first_column would be left out
  stopifnot(nrow(year_data) == bigrquery::bq_table_nrow(year_table))

  arrow::write_parquet(year_data, sink = path, compression = "zstd")

  path
}

#' Download one year of a mostly-zeros BigQuery table to a parquet file
#'
#' @description Like download_year_of_bq_table(), for tables with a row for
#'   every combination of cell (e.g., attack, ring, and date) and group (e.g.,
#'   vessel class), with 0s where nothing happened. Only the rows where
#'   something happened are downloaded, and the rows of 0s are filled back in
#'   locally, for every cell and group the table has that year. So the file
#'   has the same rows as the table, but most of them never pass through
#'   BigQuery's slow download. The file is written a chunk at a time, in sort
#'   order, so a year doesn't have to fit in memory.
#' @param year Year to download.
#' @param bq_table_name Name of the BigQuery table.
#' @param date_column Name of the date column used to pick the year. Only the
#'   year's partition is scanned if the table is partitioned by this column.
#' @param cell_columns Columns that identify a cell. The first one is used to
#'   split the year into chunks.
#' @param group_columns Columns that identify a group within a cell.
#' @param count_column Column that is above 0 in rows where something
#'   happened, and 0 in the rows of 0s.
#' @param order_by Character vector of columns to sort the rows by. Must start
#'   with `cell_columns[1]`.
#' @param bq_data_project BigQuery project holding the table.
#' @param bq_dataset BigQuery dataset holding the table.
#' @param bq_billing_project Project to bill the queries to.
#' @param chunk_rows About how many rows to write at a time.
#' @return Path to the parquet file, relative to the project root.
download_year_of_zero_filled_bq_table <- function(
  year,
  bq_table_name,
  date_column,
  cell_columns,
  group_columns,
  count_column,
  order_by,
  bq_data_project,
  bq_dataset,
  bq_billing_project,
  chunk_rows = 1e7
) {
  first_column <- cell_columns[1]
  stopifnot(order_by[1] == first_column)

  directory <- file.path("data/processed", bq_table_name)
  dir.create(directory, showWarnings = FALSE)
  path <- file.path(directory, glue::glue("{bq_table_name}_{year}.parquet"))

  table_id <- glue::glue("`{bq_data_project}.{bq_dataset}.{bq_table_name}`")
  # A range on the date column, rather than EXTRACT(YEAR ...), so BigQuery
  # only scans that year's partition
  this_year <- glue::glue(
    "{date_column} BETWEEN '{year}-01-01' AND '{year}-12-31'"
  )
  download_query <- function(sql, bigint = "integer") {
    bigrquery::bq_project_query(bq_billing_project, sql) |>
      bigrquery::bq_table_download(bigint = bigint)
  }

  # Totals for the year, to check the file against. These can be too big for
  # R's integers.
  table_totals <- download_query(
    glue::glue(
      "SELECT
        COUNT(*) number_rows,
        COUNTIF({count_column} > 0) number_rows_not_zero,
        SUM({count_column}) total_count
      FROM {table_id}
      WHERE {this_year}"
    ),
    bigint = "numeric"
  )

  rows_not_zero <- download_query(glue::glue(
    "SELECT * FROM {table_id} WHERE {this_year} AND {count_column} > 0"
  ))
  cells <- download_query(glue::glue(
    "SELECT DISTINCT {paste(cell_columns, collapse = ', ')}
    FROM {table_id}
    WHERE {this_year}"
  ))
  groups <- download_query(glue::glue(
    "SELECT DISTINCT {paste(group_columns, collapse = ', ')}
    FROM {table_id}
    WHERE {this_year}"
  ))
  stopifnot(
    nrow(rows_not_zero) == table_totals$number_rows_not_zero,
    # Every cell has a row for every group
    nrow(cells) * nrow(groups) == table_totals$number_rows
  )

  value_columns <- setdiff(
    names(rows_not_zero),
    c(cell_columns, group_columns)
  )
  # Same column order and types as the table
  schema <- arrow::arrow_table(rows_not_zero[0, ])$schema

  # Chunks of first_column values, in sort order, so together they're sorted
  rows_by_value <- cells |>
    dplyr::count(
      dplyr::across(dplyr::all_of(first_column)),
      name = "number_cells"
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(first_column))) |>
    dplyr::mutate(number_rows = number_cells * nrow(groups))
  chunks <- split(
    rows_by_value[[first_column]],
    (cumsum(rows_by_value$number_rows) - rows_by_value$number_rows) %/%
      chunk_rows
  )

  # Write to a temporary file, so a download that fails partway doesn't leave
  # a file that looks complete
  temporary_path <- paste0(path, ".tmp")
  on.exit(unlink(temporary_path), add = TRUE)
  sink <- arrow::FileOutputStream$create(temporary_path)
  writer <- arrow::ParquetFileWriter$create(
    schema,
    sink,
    properties = arrow::ParquetWriterProperties$create(
      names(schema),
      compression = "zstd"
    )
  )

  file_totals <- chunks |>
    purrr::map(\(values) {
      chunk <- cells |>
        dplyr::filter(.data[[first_column]] %in% values) |>
        dplyr::cross_join(groups) |>
        # Joins match NA to NA, e.g. a missing vessel type
        dplyr::left_join(
          rows_not_zero |>
            dplyr::filter(.data[[first_column]] %in% values),
          by = c(cell_columns, group_columns),
          relationship = "one-to-one",
          unmatched = "error"
        ) |>
        dplyr::mutate(
          zero_row = is.na(.data[[count_column]]),
          dplyr::across(
            dplyr::all_of(value_columns),
            \(x) replace(x, zero_row, 0L)
          )
        ) |>
        dplyr::select(dplyr::all_of(names(schema))) |>
        dplyr::arrange(dplyr::across(dplyr::all_of(order_by)))

      writer$WriteTable(
        arrow::arrow_table(chunk, schema = schema),
        chunk_size = 1e6
      )

      tibble::tibble(
        number_rows = nrow(chunk),
        number_rows_not_zero = sum(chunk[[count_column]] > 0),
        total_count = sum(as.numeric(chunk[[count_column]]))
      )
    }) |>
    dplyr::bind_rows() |>
    dplyr::summarize(dplyr::across(dplyr::everything(), sum))

  writer$Close()
  sink$close()

  stopifnot(
    file_totals$number_rows == table_totals$number_rows,
    file_totals$number_rows_not_zero == table_totals$number_rows_not_zero,
    file_totals$total_count == table_totals$total_count
  )
  file.rename(temporary_path, path)

  path
}

# This function pulls GFW data locally from a specific table
pull_gfw_data_locally <- function(
  bq_table_name,
  bq_billing_project,
  ...
) {
  bigrquery::bq_project_query(
    bq_billing_project,
    glue::glue("SELECT * FROM emlab-gcp.{bq_dataset}.{bq_table_name}")
  ) |>
    bigrquery::bq_table_download()
}

# Make Figure that has two panels:
# A: global map, which includes ASAM attacks, shipping activity, and hotspots
# B: Time series of ASAM attacks, by hotspots
make_map_with_attack_timeseries_figure <- function(
  asam_with_hotspots,
  hotspots,
  aggregate_spatial_shipping_activity,
  attack_year_min = 2012,
  attack_year_max = 2023
) {
  sf::sf_use_s2(FALSE)

  asam_data_processed_sf <- asam_with_hotspots |>
    dplyr::filter(year >= attack_year_min, year <= attack_year_max)

  # Make coast and coastline sf objects
  coast <- rnaturalearth::ne_countries(returnclass = "sf")
  coastline <- rnaturalearth::ne_coastline(returnclass = "sf")

  # Make ASAM region sf
  # Make ASAM region sf
  asam_regions <- asam::asam_subregions() |>
    dplyr::select(asam_region = REGION) |>
    sf::st_buffer(dist = 0.01) |>
    dplyr::group_by(asam_region) |>
    dplyr::summarize() |>
    dplyr::ungroup()

  # Make hotspots into sf polygons for plotting
  hotspots_sf <- hotspots |>
    dplyr::mutate(
      cluster = dplyr::case_when(
        cluster == "hotspot_southeast_asia" ~ "Southeast Asia",
        cluster == "hotspot_gulf_of_aden" ~ "Gulf of Aden",
        cluster == "hotspot_gulf_of_guinea" ~ "Gulf of Guinea"
      ) |>
        forcats::fct_relevel("Gulf of Guinea")
    ) |>
    dplyr::rowwise() |>
    dplyr::mutate(
      geometry = sf::st_geometry(sf::st_polygon(list(rbind(
        c(lon_min, lat_min),
        c(lon_max, lat_min),
        c(lon_max, lat_max),
        c(lon_min, lat_max),
        c(lon_min, lat_min)
      ))))
    ) |>
    sf::st_as_sf(sf_column_name = "geometry", crs = 4326)

  # First make global map
  map <- ggplot() +
    geom_tile(
      data = aggregate_spatial_shipping_activity,
      aes(x = lon_bin, y = lat_bin, fill = hours)
    ) +
    geom_sf(data = asam_regions, fill = "transparent", color = "white") +
    geom_sf(data = coastline, color = "white") +
    geom_sf(data = coast, fill = "black", color = "black") +
    ggplot2::geom_sf(
      data = hotspots_sf,
      fill = NA,
      linewidth = 1.025,
      aes(color = cluster)
    ) +
    geom_point(
      data = asam_data_processed_sf,
      aes(x = lon, y = lat),
      color = "red",
      size = 0.01
    ) +
    labs(x = "", y = "") +
    scale_x_continuous(expand = c(0, 1)) +
    scale_y_continuous(expand = c(0, 1)) +
    theme_void() +
    theme(
      panel.background = element_rect(fill = "black"),
      legend.position = "bottom",
      legend.direction = "horizontal"
    ) +
    ggplot2::scale_fill_viridis_c(
      "Shipping hours",
      trans = "pseudo_log",
      breaks = c(0, 100, 10000, 1e6),
      option = "mako"
    ) +
    scale_color_manual(
      values = RColorBrewer::brewer.pal(8, "Dark2")[c(2, 4, 6)]
    ) +
    guides(
      fill = guide_colorbar(
        title.position = "top",
        title.hjust = 0.5,
        frame.colour = "black",
        ticks.colour = "black",
        barwidth = unit(7, "cm"),
        barheight = unit(0.5, "cm")
      ),
      color = "none"
    ) +
    theme(plot.margin = unit(c(0.25, 0, 0, 0), "cm"))

  # Now make time series of attacks
  timeseries <- asam_data_processed_sf |>
    dplyr::group_by(year, cluster) |>
    dplyr::summarize(number_attacks = dplyr::n_distinct(reference)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      cluster = dplyr::case_when(
        cluster == "hotspot_southeast_asia" ~ "Southeast Asia",
        cluster == "hotspot_gulf_of_aden" ~ "Gulf of Aden",
        cluster == "hotspot_gulf_of_guinea" ~ "Gulf of Guinea",
        TRUE ~ "Rest of world"
      ) |>
        forcats::fct_relevel(c(
          "Gulf of Guinea",
          "Gulf of Aden",
          "Southeast Asia"
        ))
    ) |>
    ggplot2::ggplot(aes(x = year, y = number_attacks, fill = cluster)) +
    ggplot2::geom_bar(
      position = "stack",
      stat = "identity",
      color = "black",
      linewidth = 0.25
    ) +
    ggplot2::scale_fill_manual(
      "Hotspot",
      values = RColorBrewer::brewer.pal(8, "Dark2")[c(2, 4, 6, 8)]
    ) +
    ggplot2::labs(x = "", y = "Number of encounters\n") +
    ggplot2::theme(legend.position = c(0.9, 1.1)) +
    ggplot2::scale_x_continuous(
      breaks = seq(attack_year_min, attack_year_max, 1)
    ) +
    theme(legend.box.background = element_rect(fill = 'white', color = 'white'))

  combined_figure <- cowplot::plot_grid(
    map,
    timeseries,
    ncol = 1,
    rel_heights = c(0.67, 0.33),
    #label_y = 1.1,
    labels = c("a", "b")
  )

  ggplot2::ggsave(
    filename = here::here("figures/map_with_attack_timeseries.png"),
    combined_figure,
    height = 7,
    width = 6,
    dpi = 300
  )

  return(combined_figure)
}

process_wind_data <- function(wind_file, pixel_size) {
  # ERA5 monthly averaged reanalysis on single levels, from the Copernicus
  # Climate Data Store, downloaded on 2025-08-05 (the date in the file name and
  # in the file's history attribute):
  # https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels-monthly-means?tab=download
  # 10 m u and v wind components (u10 and v10), monthly means, at 0.25 x 0.25
  # degrees, January 2012 to December 2023. The wave heights in
  # process_wave_data() come from the same download.

  # Load u component
  wind_u <- tidync::tidync(wind_file) |>
    tidync::activate("u10") |>
    tidync::hyper_tibble() |>
    dplyr::rename(
      lon = longitude,
      lat = latitude,
      date = valid_time,
      u_ms = u10
    ) |>
    dplyr::mutate(across(c("lon", "lat"), ~ as.numeric(.))) |>
    # Rotate from 0-360 to -180 to 180
    dplyr::mutate(lon = ifelse(lon > 180, lon - 360, lon)) |>
    # Aggregate to our pixel size
    dplyr::mutate(
      lat_bin = floor(lat / pixel_size) * pixel_size,
      lon_bin = floor(lon / pixel_size) * pixel_size
    ) |>
    # https://help.marine.copernicus.eu/en/articles/5487266-how-to-average-winds#
    # The vector mean wind speed is obtained by first averaging u and v over the period of interest and then calculating the wind_speed from the averaged u and v.
    # The vector average should be used when the wind direction matters as well. For example in the transport of particles by the wind, because winds in opposite directions cancel out in terms of transport:
    dplyr::group_by(date, lat_bin, lon_bin) |>
    dplyr::summarize(
      u_ms = mean(u_ms, na.rm = TRUE)
    ) |>
    dplyr::ungroup()

  # Load v component
  wind_v <- tidync::tidync(wind_file) |>
    tidync::activate("v10") |>
    tidync::hyper_tibble() |>
    dplyr::rename(
      lon = longitude,
      lat = latitude,
      date = valid_time,
      v_ms = v10
    ) |>
    dplyr::mutate(across(c("lon", "lat"), ~ as.numeric(.))) |>
    # Rotate from 0-360 to -180 to 180
    dplyr::mutate(lon = ifelse(lon > 180, lon - 360, lon)) |>
    # Aggregate to our pixel size
    dplyr::mutate(
      lat_bin = floor(lat / pixel_size) * pixel_size,
      lon_bin = floor(lon / pixel_size) * pixel_size
    ) |>
    # https://help.marine.copernicus.eu/en/articles/5487266-how-to-average-winds#
    # The vector mean wind speed is obtained by first averaging u and v over the period of interest and then calculating the wind_speed from the averaged u and v.
    # The vector average should be used when the wind direction matters as well. For example in the transport of particles by the wind, because winds in opposite directions cancel out in terms of transport:
    dplyr::group_by(date, lat_bin, lon_bin) |>
    dplyr::summarize(
      v_ms = mean(v_ms, na.rm = TRUE)
    ) |>
    dplyr::ungroup()

  # Put it all together into tidy tibble
  wind_u |>
    dplyr::inner_join(wind_v, by = c("lon_bin", "lat_bin", "date")) |>
    dplyr::mutate(
      wind_speed_ms = sqrt(u_ms^2 + v_ms^2),
      # Wind direction in degrees clockwise from north, from the average u and
      # v. 270 - atan2(v, u) * 180 / pi is the direction the wind comes from
      # (https://www.eol.ucar.edu/content/wind-direction-quick-reference), and
      # adding 180 turns it around, so this is the direction the wind blows
      # toward: 0 degrees is a wind blowing north (from the south), 90 degrees
      # is a wind blowing east (from the west), etc. So wind_vector in
      # sql/voyage_data.sql and sql/trip_level_weather_data.sql,
      # COS(RADIANS(wind_direction_degrees - heading)) * wind_speed_ms, is
      # positive for a tailwind and negative for a headwind, since heading is
      # the vessel's AIS heading, also clockwise from north.
      # https://stackoverflow.com/a/12632531
      wind_direction_degrees = (270 - atan2(v_ms, u_ms) * 180 / pi + 180) %% 360
    ) |>
    dplyr::mutate(date = lubridate::ymd(date))
}

# The BIX World IFO 380 is the calculated daily average for IFO 380 worldwide,
# covering all ports with IFO 380 prices listed in the Bunker Index prices section. Prices are in US$ per metric tonne.
# Downloaded from https://bunkerindex.com/prices/bix-world.php
# These were downloaded by Renato on April 9, 2026
process_fuel_data <- function(fuel_file) {
  # Load fuel price data
  fuel_price_data <- fuel_file |>
    readr::read_csv() |>
    dplyr::mutate(date = lubridate::mdy(date))

  # All dates
  date_range <- tibble::tibble(
    date = seq(min(fuel_price_data$date), max(fuel_price_data$date), by = 'day')
  )

  # Fill missing dates with last value
  interpolated_fuel_price_data <- fuel_price_data |>
    dplyr::right_join(date_range, by = "date") |>
    dplyr::arrange(date) |>
    tidyr::fill(price_usd_mt, .direction = "down")

  return(interpolated_fuel_price_data)
}

# Generate piracy attack hotspot boundaries
# use dbscan to generate clusters, focusing on a specified year range
generate_hotspot_boundaries <- function(asam_data, year_min, year_max) {
  asam_filtered <- asam_data |>
    dplyr::filter(
      lubridate::year(date) >= year_min,
      lubridate::year(date) <= year_max
    )

  # Find DBSCAN clusters for attacks occurring during this range
  dbscan_clusters <- fpc::dbscan(
    asam_data |>
      dplyr::select(lon, lat) |>
      sf::st_drop_geometry(),
    eps = 10,
    MinPts = 150
  )

  asam_with_clusters <- asam_data |>
    dplyr::mutate(cluster_number = dbscan_clusters$cluster) |>
    dplyr::mutate(
      cluster = dplyr::case_when(
        cluster_number == 1 ~ "hotspot_southeast_asia",
        cluster_number == 2 ~ "hotspot_gulf_of_guinea",
        cluster_number == 3 ~ "hotspot_gulf_of_aden",
        TRUE ~ "0"
      )
    )

  # Creat bounding box for each cluster, filter out 0 cluster since those are non-clustered attacks
  # Round this up or down to nearest 5 degrees, to match units of analysis

  purrr::map(unique(asam_with_clusters$cluster), function(x) {
    temp_df <- asam_with_clusters |>
      dplyr::filter(cluster == x)
    data.frame(
      cluster = x,
      lon_min = floor(min(temp_df$lon) / 5) * 5,
      lat_min = floor(min(temp_df$lat) / 5) * 5,
      lon_max = ceiling(max(temp_df$lon) / 5) * 5,
      lat_max = ceiling(max(temp_df$lat) / 5) * 5
    )
  }) |>
    dplyr::bind_rows() |>
    dplyr::filter(cluster != "0")
}

assign_hotspot_to_asam <- function(asam_data_processed, hotspots) {
  asam_data_processed |>
    dplyr::cross_join(hotspots) |>
    dplyr::mutate(
      attack_in_hotspot = ifelse(
        lat <= lat_max & lat >= lat_min & lon <= lon_max & lon >= lon_min,
        TRUE,
        FALSE
      )
    ) |>
    dplyr::select(asam_reference, cluster, attack_in_hotspot) |>
    tidyr::pivot_wider(
      names_from = cluster,
      values_from = attack_in_hotspot
    ) |>
    dplyr::mutate(
      rest_of_world = ifelse(
        !hotspot_southeast_asia &
          !hotspot_gulf_of_aden &
          !hotspot_gulf_of_guinea,
        TRUE,
        FALSE
      )
    ) |>
    tidyr::pivot_longer(
      cols = c(
        hotspot_southeast_asia,
        hotspot_gulf_of_aden,
        hotspot_gulf_of_guinea,
        rest_of_world
      ),
      names_to = "cluster",
      values_to = "attack_in_hotspot"
    )
}

# Code to generate SQL for assigning lat/lon to hotspots
generate_hotspot_sql <- function(hotspots) {
  hotspots |>
    dplyr::mutate(
      cluster_filter = glue::glue(
        "(CASE WHEN (lat_bin <= {lat_max} AND lat_bin >= {lat_min} AND lon_bin <= {lon_max} AND lon_bin >= {lon_min}) THEN 1 ELSE 0 END) {cluster}"
      )
    ) |>
    dplyr::pull(cluster_filter) |>
    paste0(collapse = ", ")
}

# Take ASAM data and add hotspot info, based on the hotspots boundaries
generate_asam_with_hotspots <- function(asam_data_processed, hotspots) {
  asam_data_processed |>
    dplyr::mutate(year = lubridate::year(date)) |>
    dplyr::cross_join(hotspots) |>
    dplyr::mutate(
      attack_in_hotspot = ifelse(
        lat <= lat_max & lat >= lat_min & lon <= lon_max & lon >= lon_min,
        TRUE,
        FALSE
      )
    ) |>
    dplyr::select(reference, year, lon, lat, cluster, attack_in_hotspot) |>
    tidyr::pivot_wider(
      names_from = cluster,
      values_from = attack_in_hotspot
    ) |>
    dplyr::mutate(
      rest_of_world = ifelse(
        !hotspot_southeast_asia &
          !hotspot_gulf_of_aden &
          !hotspot_gulf_of_guinea,
        TRUE,
        FALSE
      )
    ) |>
    tidyr::pivot_longer(
      cols = c(
        hotspot_southeast_asia,
        hotspot_gulf_of_aden,
        hotspot_gulf_of_guinea,
        rest_of_world
      ),
      names_to = "cluster",
      values_to = "attack_in_hotspot"
    ) |>
    dplyr::filter(attack_in_hotspot) |>
    dplyr::select(-attack_in_hotspot)
}

# Function to upload an arbitrary df to BQ
upload_df_to_bq <- function(
  df_to_upload,
  bq_data_project,
  bq_dataset,
  bq_table_name
) {
  table <- bigrquery::bq_table(
    project = bq_data_project,
    table = bq_table_name,
    dataset = bq_dataset
  )

  bigrquery::bq_table_upload(
    table,
    values = df_to_upload,
    fields = bigrquery::as_bq_fields(df_to_upload),
    write_disposition = "WRITE_TRUNCATE"
  )

  # Return metadata, so targets can keep track of everything
  bigrquery::bq_table_meta(table)
}

save_as_parquet <- function(df, location_to_save) {
  df |>
    arrow::write_parquet(sink = location_to_save)

  return(location_to_save)
}

save_as_csv <- function(df, location_to_save) {
  df |>
    readr::write_csv(file = location_to_save)

  return(location_to_save)
}

# Make Figure that has three panels to help visualize our
# analysis looking at how attacks in the Gulf of Aden relate to
# # shipping activity through the Suez Canal and around the Cape of Good Hope
# A: Monthly attacks in Gulf of Aden
# B: Monthly standard-normalized trips through Suez Canal and around Cape of Good Hope
# C: Monthly percent of trips around Cape of Good Hope
make_suez_canal_cape_good_hope_timeseries_figure <- function(
  asam_with_hotspots,
  asam_data,
  suez_canal_or_cape_good_hope_daily_trips
) {
  # Summarize monthly attacks in Gulf of Aden
  attack_timeseries_gulf_aden_monthly <- asam_with_hotspots |>
    dplyr::filter(cluster == "hotspot_gulf_of_aden") |>
    dplyr::select(reference) |>
    sf::st_drop_geometry() |>
    # Need to get attack date
    dplyr::inner_join(asam_data, by = "reference") |>
    dplyr::select(reference, dateofocc) |>
    dplyr::mutate(
      attack_date = as.Date(dateofocc),
      # Get attack month, by flooring to month and then converting back to date (to get first day of month)
      attack_month = lubridate::floor_date(attack_date, unit = "month") |>
        lubridate::ymd()
    ) |>
    # Now summarize attacks by month
    dplyr::group_by(attack_month) |>
    dplyr::summarize(number_attacks = dplyr::n_distinct(reference)) |>
    dplyr::ungroup()

  # Panel A: Make a barplot of monthly attacks in Gulf of Aden
  attack_trip_timeseries <- attack_timeseries_gulf_aden_monthly |>
    ggplot(aes(
      x = attack_month,
      y = number_attacks
    )) +
    geom_bar(stat = "identity") +
    scale_x_date(
      breaks = scales::breaks_width("1 year"),
      date_labels = "%Y"
    ) +
    theme_minimal() +
    theme(panel.grid.minor = element_blank()) +
    guides(color = guide_legend(reverse = TRUE)) +
    labs(x = "Encounter month", y = "Monthly encounters\nin Gulf of Aden", color = "")

  # Now, aggregate number of trips that go through each location by departure month
  suez_canal_or_cape_good_hope_monthly_trips <- suez_canal_or_cape_good_hope_daily_trips |>
    dplyr::mutate(
      departure_month = lubridate::floor_date(departure_date, unit = "month") |>
        lubridate::ymd()
    ) |>
    dplyr::filter(departure_month <= as.Date("2023-9-01")) |>
    dplyr::group_by(departure_month, trip_location_flag) |>
    dplyr::summarize(number_trips = sum(number_trips)) |>
    dplyr::ungroup()

  # Find the mean and sd of number of trips for each route, to use for standard normalization
  trips_mean_and_sd <- suez_canal_or_cape_good_hope_monthly_trips |>
    dplyr::group_by(trip_location_flag) |>
    dplyr::summarize(
      number_trips_mean = mean(number_trips),
      number_trips_sd = sd(number_trips)
    ) |>
    dplyr::ungroup()

  # Now, add means and sds to main df and calculate standard-normalized number of trips for each route
  suez_canal_or_cape_good_hope_monthly_trips_with_normalization <- suez_canal_or_cape_good_hope_monthly_trips |>
    dplyr::left_join(trips_mean_and_sd, by = "trip_location_flag") |>
    dplyr::mutate(
      number_trips_demeaned = number_trips - number_trips_mean,
      number_trips_normalized = number_trips_demeaned / number_trips_sd
    )

  # Panel B: Make a line plot of monthly standard-normalized trips through Suez Canal and around Cape of Good Hope
  trip_timeseries <- suez_canal_or_cape_good_hope_monthly_trips_with_normalization |>
    dplyr::mutate(
      trip_location_flag = ifelse(
        trip_location_flag == "suez_canal",
        "Suez Canal",
        "Cape of Good Hope"
      )
    ) |>
    ggplot(aes(
      x = departure_month,
      y = number_trips_normalized,
      color = trip_location_flag
    )) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +
    scale_x_date(
      breaks = scales::breaks_width("1 year"),
      date_labels = "%Y"
    ) +
    theme_minimal() +
    theme(
      legend.position = c(0.02, 1.15),
      legend.justification = c(0, 1),
      panel.grid.minor = element_blank(),
      legend.box.background = element_rect(fill = 'white', color = 'white'),
      legend.margin = margin(2, 4, 2, 4)
    ) +
    scale_color_brewer(palette = "Set1") +
    guides(color = guide_legend(reverse = TRUE)) +
    labs(
      x = "",
      y = "Standard-normalized\nnumber of trips\nthrough each area",
      color = NULL
    )

  # Panel C: Make a line plot of monthly percent of trips around Cape of Good Hope

  fraction_plot <- suez_canal_or_cape_good_hope_monthly_trips |>
    dplyr::select(departure_month, trip_location_flag, number_trips) |>
    tidyr::pivot_wider(
      names_from = trip_location_flag,
      values_from = number_trips
    ) |>
    dplyr::mutate(
      fraction_trips_around_cape = cape_good_hope /
        (suez_canal + cape_good_hope)
    ) |>
    ggplot(aes(x = departure_month, y = fraction_trips_around_cape)) +
    geom_line() +
    scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
    scale_x_date(
      breaks = scales::breaks_width("1 year"),
      date_labels = "%Y"
    ) +
    theme_minimal() +
    labs(
      x = "Trip departure month",
      y = "Percent of trips\naround Cape of Good Hope"
    )

  # Now put it all together
  combined_figure <- cowplot::plot_grid(
    attack_trip_timeseries,
    trip_timeseries,
    fraction_plot,
    ncol = 1,
    align = "v",
    axis = "lr",
    labels = c("a", "b", "c")
  )

  ggplot2::ggsave(
    filename = here::here(
      "figures/suez_canal_cape_good_hope_timeseries_figure.png"
    ),
    combined_figure,
    height = 7,
    width = 6,
    dpi = 300
  )

  return(combined_figure)
}

# Process wave height data
process_wave_data <- function(wave_file, pixel_size) {
  # ERA5 monthly averaged reanalysis on single levels, from the Copernicus
  # Climate Data Store, downloaded on 2025-08-05 with the wind in
  # process_wind_data():
  # https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels-monthly-means?tab=download
  # Significant height of combined wind waves and swell (swh), which we call
  # surface wave height, monthly means, at 0.5 x 0.5 degrees (the wave model's
  # grid), January 2012 to December 2023. swh only exists at sea, and
  # hyper_tibble() drops the missing land pixels, so the means below are over
  # sea pixels only.
  # In March and April 2026, this function was also used on the daily files in
  # data/raw/era5_surface_wave_height/daily (ERA5 post-processed daily
  # statistics: daily means of 6-hourly data, for UTC days), but that was
  # removed from the pipeline on 2026-04-09.

  # Load wave height
  tidync::tidync(wave_file) |>
    tidync::activate("swh") |>
    tidync::hyper_tibble() |>
    dplyr::rename(
      lon = longitude,
      lat = latitude,
      date = valid_time,
      surface_wave_height_m = swh
    ) |>
    dplyr::mutate(across(c("lon", "lat"), ~ as.numeric(.))) |>
    # Rotate from 0-360 to -180 to 180
    dplyr::mutate(lon = ifelse(lon > 180, lon - 360, lon)) |>
    # Aggregate to our pixel size
    dplyr::mutate(
      lat_bin = floor(lat / pixel_size) * pixel_size,
      lon_bin = floor(lon / pixel_size) * pixel_size
    ) |>
    dplyr::group_by(date, lat_bin, lon_bin) |>
    dplyr::summarize(
      surface_wave_height_m = mean(surface_wave_height_m, na.rm = TRUE)
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(date = lubridate::ymd(date))
}
