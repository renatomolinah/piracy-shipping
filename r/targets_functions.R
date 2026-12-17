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

#' Upload a data frame to BigQuery a chunk at a time
#'
#' @description Like upload_df_to_bq(), for data frames too big to upload in
#'   one go: bigrquery sends the whole upload as one JSON string, and R
#'   strings can't be longer than about 2 GB. The first chunk replaces the
#'   table and the rest are added to it. Like upload_df_to_bq(), numbers are
#'   rounded to 5 decimal places on the way.
#' @param df_to_upload Data frame to upload.
#' @param bq_data_project BigQuery project to save the table in.
#' @param bq_dataset BigQuery dataset to save the table in.
#' @param bq_table_name Name of the table.
#' @param chunk_rows Number of rows to upload at a time.
#' @return Table metadata, so targets can tell when the table changes.
upload_df_to_bq_in_chunks <- function(
  df_to_upload,
  bq_data_project,
  bq_dataset,
  bq_table_name,
  chunk_rows = 5e5
) {
  table <- bigrquery::bq_table(
    project = bq_data_project,
    table = bq_table_name,
    dataset = bq_dataset
  )
  fields <- bigrquery::as_bq_fields(df_to_upload)

  df_to_upload |>
    split((seq_len(nrow(df_to_upload)) - 1) %/% chunk_rows) |>
    purrr::iwalk(\(chunk, i) {
      bigrquery::bq_table_upload(
        table,
        values = chunk,
        fields = fields,
        write_disposition = if (i == "0") "WRITE_TRUNCATE" else "WRITE_APPEND"
      )
    })

  meta <- bigrquery::bq_table_meta(table)
  stopifnot(as.numeric(meta$numRows) == nrow(df_to_upload))
  meta
}

# Rings around attacks: weather ----

#' Distance between points on a sphere, in km
#'
#' @description Haversine distance, with the mean Earth radius. BigQuery's
#'   ST_DISTANCE() also measures distance on a sphere, so rings drawn with
#'   this match the rings in sql/attack_sphere_rings.sql.
#' @param lon1,lat1,lon2,lat2 Longitudes and latitudes (degrees).
#' @return Distance (km).
distance_on_sphere_km <- function(lon1, lat1, lon2, lat2) {
  earth_radius_km <- 6371.0088
  to_radians <- pi / 180
  a <- sin((lat2 - lat1) * to_radians / 2)^2 +
    cos(lat1 * to_radians) *
      cos(lat2 * to_radians) *
      sin((lon2 - lon1) * to_radians / 2)^2
  2 * earth_radius_km * asin(pmin(1, sqrt(a)))
}

#' Small cells around a set of attacks, to weight weather pixels by
#'
#' @description Splits the area within `sphere_radius_km` of any attack into
#'   small cells, with each cell's area and whether its centre is at sea (not
#'   on land in Natural Earth's 1:50m countries). make_ring_pixel_weights()
#'   adds these up to get how much of each weather pixel is inside each ring,
#'   and at sea. Cell edges are on multiples of 1 / `cells_per_degree`
#'   degrees, so each cell falls inside a single ERA5 pixel (0.25 or 0.5
#'   degree pixels, centred on multiples of 0.25 or 0.5 degrees).
#' @param attacks Data frame with attack_lon and attack_lat (degrees).
#' @param sphere_radius_km Outer radius of the last ring (km).
#' @param cells_per_degree Number of cells per degree. 40 (0.025 degree
#'   cells) is about 2.8 km.
#' @return Tibble with lon and lat (cell centres, degrees), area_km2, and
#'   at_sea.
make_ring_cells <- function(attacks, sphere_radius_km, cells_per_degree = 40) {
  # Cell edges have to include every 0.125 degrees (the edges of 0.25 degree
  # pixels)
  stopifnot(cells_per_degree %% 8 == 0)
  earth_radius_km <- 6371.0088
  to_radians <- pi / 180

  # Furthest north, south, east, and west of any attack that's within
  # sphere_radius_km, plus a margin
  angle <- sphere_radius_km / earth_radius_km
  lat_reach <- angle / to_radians
  lon_reach <- asin(sin(angle) / cos(attacks$attack_lat * to_radians)) /
    to_radians
  margin <- 0.5
  lon_range <- c(
    min(attacks$attack_lon - lon_reach),
    max(attacks$attack_lon + lon_reach)
  ) +
    c(-margin, margin)
  lat_range <- c(
    min(attacks$attack_lat) - lat_reach,
    max(attacks$attack_lat) + lat_reach
  ) +
    c(-margin, margin)

  # Cell i spans i / cells_per_degree to (i + 1) / cells_per_degree degrees
  lon_index <- seq(
    floor(lon_range[1] * cells_per_degree),
    ceiling(lon_range[2] * cells_per_degree) - 1
  )
  lat_index <- seq(
    floor(lat_range[1] * cells_per_degree),
    ceiling(lat_range[2] * cells_per_degree) - 1
  )

  cells <- tidyr::expand_grid(lat_index, lon_index) |>
    dplyr::mutate(
      lon = (lon_index + 0.5) / cells_per_degree,
      lat = (lat_index + 0.5) / cells_per_degree,
      # Area of a latitude-longitude box on a sphere
      area_km2 = earth_radius_km^2 *
        (to_radians / cells_per_degree) *
        (sin((lat_index + 1) / cells_per_degree * to_radians) -
          sin(lat_index / cells_per_degree * to_radians))
    ) |>
    dplyr::select(lon, lat, area_km2)

  land <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf") |>
    sf::st_union()
  on_land <- cells |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    sf::st_intersects(land) |>
    lengths()

  cells |>
    dplyr::mutate(at_sea = on_land == 0)
}

#' Weights for averaging weather pixels over rings around each attack
#'
#' @description For each attack and ring, the weight of each weather pixel is
#'   the area of the pixel that is both inside the ring and at sea, as a share
#'   of the ring's sea area in pixels with data, so the weights for a ring add
#'   up to 1. A ring with no sea in any pixel with data gets the pixel with
#'   sea and data nearest the attack instead, with from_nearest_pixel = TRUE.
#'   Rings have the same edges as sql/attack_sphere_rings.sql: each ring
#'   includes its inner edge but not its outer edge, except the last ring,
#'   which includes `sphere_radius_km`.
#' @param attacks Data frame with attack_id, attack_lon, and attack_lat.
#' @param ring_cells Small cells around the attacks, from make_ring_cells().
#' @param pixel_degrees Size of the weather pixels (degrees). Pixels are
#'   centred on multiples of this.
#' @param ring_inner_radii_km Inner radius of each ring (km).
#' @param sphere_radius_km Outer radius of the last ring (km).
#' @param pixels_with_data Optional data frame with lon and lat of the pixels
#'   that have data, e.g. sea pixels in a wave model. NULL means all pixels.
#' @return Tibble with attack_id, inner_radius_km, outer_radius_km, lon and
#'   lat (pixel centres), weight, and from_nearest_pixel.
make_ring_pixel_weights <- function(
  attacks,
  ring_cells,
  pixel_degrees,
  ring_inner_radii_km,
  sphere_radius_km,
  pixels_with_data = NULL
) {
  rings <- tibble::tibble(
    inner_radius_km = as.integer(ring_inner_radii_km),
    outer_radius_km = as.integer(c(ring_inner_radii_km[-1], sphere_radius_km))
  )

  # Pixel each cell is in. Cell centres are never on a pixel edge.
  cells <- ring_cells |>
    dplyr::mutate(
      pixel_lon = round(lon / pixel_degrees) * pixel_degrees,
      pixel_lat = round(lat / pixel_degrees) * pixel_degrees
    )
  pixels <- cells |>
    dplyr::summarize(
      has_sea = any(at_sea),
      .by = c(pixel_lon, pixel_lat)
    ) |>
    dplyr::mutate(has_data = TRUE)
  if (!is.null(pixels_with_data)) {
    pixels <- pixels |>
      dplyr::mutate(
        has_data = paste(pixel_lon, pixel_lat) %in%
          paste(pixels_with_data$lon, pixels_with_data$lat)
      )
  }
  cells <- cells |>
    dplyr::left_join(pixels, by = c("pixel_lon", "pixel_lat")) |>
    dplyr::filter(at_sea, has_data)
  pixels_to_fall_back_on <- pixels |>
    dplyr::filter(has_sea, has_data)

  # Cells within reach of an attack, to save working out every distance
  lat_reach <- sphere_radius_km / 6371.0088 * 180 / pi + pixel_degrees

  attacks |>
    dplyr::select(attack_id, attack_lon, attack_lat) |>
    purrr::pmap(\(attack_id, attack_lon, attack_lat) {
      lon_reach <- lat_reach / cos((abs(attack_lat) + lat_reach) * pi / 180)
      weights <- cells |>
        dplyr::filter(
          abs(lat - attack_lat) <= lat_reach,
          abs(lon - attack_lon) <= lon_reach
        ) |>
        dplyr::mutate(
          distance_km = distance_on_sphere_km(attack_lon, attack_lat, lon, lat)
        ) |>
        dplyr::filter(distance_km <= sphere_radius_km) |>
        dplyr::mutate(
          inner_radius_km = rings$inner_radius_km[
            findInterval(distance_km, rings$inner_radius_km)
          ]
        ) |>
        dplyr::summarize(
          weight = sum(area_km2),
          .by = c(inner_radius_km, pixel_lon, pixel_lat)
        ) |>
        dplyr::mutate(
          weight = weight / sum(weight),
          from_nearest_pixel = FALSE,
          .by = inner_radius_km
        )

      # Rings with no sea in any pixel with data
      nearest_pixel <- pixels_to_fall_back_on |>
        dplyr::slice_min(
          distance_on_sphere_km(attack_lon, attack_lat, pixel_lon, pixel_lat),
          n = 1,
          with_ties = FALSE
        )
      fallback <- rings |>
        dplyr::filter(!inner_radius_km %in% weights$inner_radius_km) |>
        dplyr::select(inner_radius_km) |>
        dplyr::mutate(
          pixel_lon = nearest_pixel$pixel_lon,
          pixel_lat = nearest_pixel$pixel_lat,
          weight = 1,
          from_nearest_pixel = TRUE
        )

      dplyr::bind_rows(weights, fallback) |>
        dplyr::mutate(attack_id = attack_id, .before = 1)
    }) |>
    dplyr::bind_rows() |>
    dplyr::left_join(rings, by = "inner_radius_km") |>
    dplyr::select(
      attack_id,
      inner_radius_km,
      outer_radius_km,
      lon = pixel_lon,
      lat = pixel_lat,
      weight,
      from_nearest_pixel
    )
}

#' Read one year of a daily ERA5 variable for a set of pixels
#'
#' @param file Path to a daily ERA5 netCDF file, with longitudes from 0 to
#'   360 and dimensions longitude, latitude, and valid_time.
#' @param variable Variable to read, e.g. "u10".
#' @param pixels Data frame with lon (-180 to 180) and lat of the pixel
#'   centres to read.
#' @param pixel_degrees Grid spacing of the file (degrees).
#' @return Matrix with a row for each pixel, in the order of `pixels`, and a
#'   column for each day. The dates are in its "dates" attribute.
read_era5_daily_pixels <- function(file, variable, pixels, pixel_degrees) {
  nc <- tidync::tidync(file) |>
    tidync::activate(variable)

  units <- nc$attribute |>
    dplyr::filter(.data$variable == "valid_time", .data$name == "units") |>
    dplyr::pull(value) |>
    unlist()
  stopifnot(grepl("^days since ", units))
  first_date <- as.Date(sub("^days since ", "", units))

  # Longitudes in the file run from 0 to 360, so pixels east and west of 0
  # degrees are read as two blocks
  lat_range <- range(pixels$lat) + c(-1, 1) * pixel_degrees / 2
  blocks <- split(pixels$lon %% 360, pixels$lon < 0) |>
    purrr::map(\(lon_360) {
      lon_range <- range(lon_360) + c(-1, 1) * pixel_degrees / 2
      block <- nc |>
        tidync::hyper_filter(
          longitude = longitude >= lon_range[1] & longitude <= lon_range[2],
          latitude = latitude >= lat_range[1] & latitude <= lat_range[2]
        )
      axes <- tidync::hyper_transforms(block)
      values <- tidync::hyper_array(block, select_var = variable)[[variable]]
      # Longitude varies fastest, then latitude, then day
      dim(values) <- c(prod(dim(values)[1:2]), dim(values)[3])
      list(
        pixels = tidyr::expand_grid(
          lat = axes$latitude$latitude[axes$latitude$selected],
          lon = axes$longitude$longitude[axes$longitude$selected]
        ),
        values = values,
        days = axes$valid_time$valid_time[axes$valid_time$selected]
      )
    })
  stopifnot(length(unique(purrr::map(blocks, "days"))) == 1)

  read_pixels <- purrr::map(blocks, "pixels") |>
    dplyr::bind_rows() |>
    dplyr::mutate(lon = ifelse(lon > 180, lon - 360, lon))
  rows <- match(
    paste(
      round(pixels$lon / pixel_degrees),
      round(pixels$lat / pixel_degrees)
    ),
    paste(
      round(read_pixels$lon / pixel_degrees),
      round(read_pixels$lat / pixel_degrees)
    )
  )
  stopifnot(!anyNA(rows))

  values <- purrr::map(blocks, "values") |>
    purrr::reduce(rbind)
  values <- values[rows, , drop = FALSE]
  attr(values, "dates") <- first_date + blocks[[1]]$days
  values
}

#' Pixels with data on every day of a daily ERA5 file
#'
#' @description For variables that only exist at sea, like wave height, to
#'   pass to make_ring_pixel_weights().
#' @param file Path to a daily ERA5 netCDF file.
#' @param variable Variable to check, e.g. "swh".
#' @param ring_cells Small cells around the attacks, from make_ring_cells().
#' @param pixel_degrees Grid spacing of the file (degrees).
#' @return Tibble with lon and lat of the pixels with data on every day.
find_era5_pixels_with_data <- function(
  file,
  variable,
  ring_cells,
  pixel_degrees
) {
  pixels <- ring_cells |>
    dplyr::distinct(
      lon = round(lon / pixel_degrees) * pixel_degrees,
      lat = round(lat / pixel_degrees) * pixel_degrees
    )
  values <- read_era5_daily_pixels(file, variable, pixels, pixel_degrees)
  missing_days <- rowSums(is.na(values))
  # A pixel should have data on every day or none
  stopifnot(all(missing_days %in% c(0, ncol(values))))
  pixels[missing_days == 0, ]
}

#' Daily wind and wave height averaged over rings around each attack
#'
#' @description For one year, averages daily ERA5 wind (u and v at 10 m) and
#'   significant wave height over each ring, using pixel weights from
#'   make_ring_pixel_weights(). Wind is a vector mean, as in
#'   process_wind_data(): u and v are averaged first, and speed and direction
#'   come from the averages.
#'
#'   The daily files are ERA5 post-processed daily statistics on single
#'   levels, from the Copernicus Climate Data Store
#'   (https://cds.climate.copernicus.eu/datasets/derived-era5-single-levels-daily-statistics),
#'   downloaded between 2026-03-23 and 2026-03-29 (the dates in the files'
#'   history attributes), except the 2017 v10 file (see below). They're
#'   daily means for UTC days: u10 and v10 at
#'   0.25 degrees, and swh at 0.5 degrees, one file per variable and year.
#'   The wave files were noted as daily means of 6-hourly data when they were
#'   downloaded. The wind files don't say, but their monthly averages differ
#'   from ERA5's monthly means (the file process_wind_data() reads) by 0.03
#'   m/s on average around the Gulf of Guinea, so they weren't made from
#'   hourly data either.
#'
#'   The function stops if a file's dates aren't all in `year`. That's how we
#'   found, on 2026-12-14, that the 2017 v10 file on Box was a copy of the
#'   2021 file. We downloaded 2017 v10 again the same day and checked it: same
#'   grid and processing as the other years, every day of 2017 once, and
#'   monthly averages 0.03 m/s from ERA5's 2017 monthly means on average,
#'   the same as for 2016 and 2018.
#' @param year Year to average.
#' @param wind_u_file,wind_v_file,wave_file Paths to that year's daily ERA5
#'   files, for u10, v10, and swh.
#' @param wind_weights,wave_weights Pixel weights for the wind (0.25 degree)
#'   and wave (0.5 degree) grids, from make_ring_pixel_weights().
#' @return Tibble with a row for each attack, ring, and day of the year:
#'   attack_id, date, inner_radius_km, outer_radius_km, wind_speed_ms,
#'   wind_direction_degrees (the direction the wind blows toward, clockwise
#'   from north, as in process_wind_data()), surface_wave_height_m,
#'   wind_from_nearest_pixel, and wave_from_nearest_pixel.
make_ring_weather <- function(
  year,
  wind_u_file,
  wind_v_file,
  wave_file,
  wind_weights,
  wave_weights
) {
  # Weighted mean of each ring, for each day
  ring_means <- function(weights, file, variable, pixel_degrees) {
    pixels <- dplyr::distinct(weights, lon, lat)
    rings <- dplyr::distinct(weights, attack_id, inner_radius_km)
    values <- read_era5_daily_pixels(file, variable, pixels, pixel_degrees)
    dates <- attr(values, "dates")
    # Pixels with weight should have data every day
    stopifnot(
      !anyNA(values),
      all(lubridate::year(dates) == year),
      !anyDuplicated(dates)
    )

    weight_matrix <- matrix(0, nrow(rings), nrow(pixels))
    weight_matrix[cbind(
      match(
        paste(weights$attack_id, weights$inner_radius_km),
        paste(rings$attack_id, rings$inner_radius_km)
      ),
      match(
        paste(weights$lon, weights$lat),
        paste(pixels$lon, pixels$lat)
      )
    )] <- weights$weight

    # Rings vary fastest, then days, as in the matrix product
    tidyr::expand_grid(date = dates, rings) |>
      dplyr::mutate(value = as.vector(weight_matrix %*% values))
  }

  wind_u <- ring_means(wind_weights, wind_u_file, "u10", 0.25)
  wind_v <- ring_means(wind_weights, wind_v_file, "v10", 0.25)
  wave <- ring_means(wave_weights, wave_file, "swh", 0.5)

  ring_info <- wind_weights |>
    dplyr::summarize(
      wind_from_nearest_pixel = any(from_nearest_pixel),
      .by = c(attack_id, inner_radius_km, outer_radius_km)
    ) |>
    dplyr::left_join(
      wave_weights |>
        dplyr::summarize(
          wave_from_nearest_pixel = any(from_nearest_pixel),
          .by = c(attack_id, inner_radius_km)
        ),
      by = c("attack_id", "inner_radius_km"),
      relationship = "one-to-one"
    )

  key <- c("attack_id", "inner_radius_km", "date")
  wind_u |>
    dplyr::rename(u_ms = value) |>
    dplyr::left_join(
      wind_v |> dplyr::rename(v_ms = value),
      by = key,
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      wave |> dplyr::rename(surface_wave_height_m = value),
      by = key,
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      ring_info,
      by = c("attack_id", "inner_radius_km"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      wind_speed_ms = sqrt(u_ms^2 + v_ms^2),
      # Same formula as process_wind_data(): the direction the wind blows
      # toward, in degrees clockwise from north
      wind_direction_degrees = (270 - atan2(v_ms, u_ms) * 180 / pi + 180) %%
        360
    ) |>
    dplyr::select(
      attack_id,
      date,
      inner_radius_km,
      outer_radius_km,
      wind_speed_ms,
      wind_direction_degrees,
      surface_wave_height_m,
      wind_from_nearest_pixel,
      wave_from_nearest_pixel
    ) |>
    dplyr::arrange(attack_id, inner_radius_km, date)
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
