-- Description:
-- Daily shipping activity, costs, and emissions in rings around each attack in a hotspot
-- (e.g., 0-80 km, 80-160 km), by vessel class and size. Each row is an attack by ring by
-- date by vessel class by tonnage decile. Summed over tonnage deciles, it gives
-- sql/attack_sphere_rings.sql. Every vessel class and tonnage decile combination that
-- exists in vessel_info is included for every attack, ring, and date, with 0s where
-- there are no trips.
-- Tonnage deciles:
-- The same as tonnage_decile = ntile(tonnage, 10) in code/0.0_data_set_up.R, which splits
-- voyages (not vessels) into 10 groups of the same size, using the same filters as that
-- script. ntile() splits voyages with a tonnage right at a cutoff between two deciles;
-- here, each vessel with that tonnage goes in the lower decile.
-- Inputs:
-- {asam_data_table}: piracy attacks, with their date and location
-- {ungridded_data_table}: AIS positions for each trip, with hours, distance, and fuel use
-- {keep_these_trips_table}: trips to keep (from sql/keep_these_trips.sql)
-- {vessel_info_table}: vessel class, tonnage, crew size, and design speed for each vessel
-- {voyage_data_table}: voyages, to set the tonnage decile cutoffs (from sql/voyage_data.sql)
-- {fuel_price_table}: daily fuel prices (USD per metric ton)
-- {lon_min}, {lon_max}, {lat_min}, {lat_max}: hotspot bounding box (degrees), to select attacks
-- {ring_inner_radii_km}: inner radius of each ring (km), e.g. 0, 80, 160, 300
-- {sphere_radius_km}: outer radius of the last ring (km), e.g. 450
-- {study_period_starting_date}, {study_period_ending_date}: first and last dates
-- Ring boundaries:
-- Distance is from each AIS position to the attack, on a sphere (BigQuery's default).
-- Each ring includes its inner edge but not its outer edge: inner_radius_km <= distance < outer_radius_km.
-- So a position exactly 80 km from the attack is in the 80-160 km ring.
-- The last ring includes both edges (300 <= distance <= 450 km), since ST_DWITHIN includes 450 km.
WITH
  attack_spheres AS(
  SELECT
    reference attack_id,
    DATE(date) attack_date,
    ST_GEOGPOINT(lon, lat) attack_position
  FROM
    `emlab-gcp.piracy.{asam_data_table}`
  -- Same hotspot bounding box as generate_asam_with_hotspots(), edges included. This
  -- only selects attacks; the rings count all traffic, inside or outside the hotspot.
  WHERE
    lon BETWEEN {lon_min} AND {lon_max}
    AND lat BETWEEN {lat_min} AND {lat_max}),
  rings AS(
  SELECT
    inner_radius_km,
    LEAD(inner_radius_km, 1, {sphere_radius_km}) OVER(ORDER BY inner_radius_km) outer_radius_km
  FROM
    UNNEST([{ring_inner_radii_km}]) inner_radius_km),
  -- Same filters as code/0.0_data_set_up.R. ntile() leaves out missing tonnage.
  voyage_tonnage AS(
  SELECT
    tonnage,
    COUNT(*) number_voyages
  FROM
    `emlab-gcp.piracy.{voyage_data_table}`
  WHERE
    from_country != ""
    AND to_country != ""
    AND design_speed >= 10
    AND tonnage IS NOT NULL
  GROUP BY
    tonnage),
  -- Rank of the last voyage with each tonnage, with voyages sorted by tonnage
  voyage_tonnage_ranks AS(
  SELECT
    tonnage,
    SUM(number_voyages) OVER(ORDER BY tonnage) last_rank,
    SUM(number_voyages) OVER() total_voyages
  FROM
    voyage_tonnage),
  -- Largest tonnage in each of the first 9 deciles. Like ntile(), the first
  -- (total_voyages MOD 10) deciles get one more voyage than the rest.
  tonnage_cutoffs AS(
  SELECT
    ARRAY_AGG(max_tonnage) cutoffs
  FROM(
    SELECT
      tonnage_decile,
      MIN(tonnage) max_tonnage
    FROM
      voyage_tonnage_ranks
    CROSS JOIN
      UNNEST(GENERATE_ARRAY(1, 9)) tonnage_decile
    WHERE
      last_rank >= tonnage_decile * DIV(total_voyages, 10) + LEAST(tonnage_decile, MOD(total_voyages, 10))
    GROUP BY
      tonnage_decile)),
  -- Same design speed filter as code/0.0_data_set_up.R
  -- Without it, negative design speeds give negative fuel consumption
  vessel_info AS(
  SELECT
    mmsi,
    crew,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    -- A tonnage equal to a cutoff goes in the lower decile
    IF(tonnage IS NULL, NULL, 1 + (SELECT COUNTIF(tonnage > cutoff) FROM UNNEST(cutoffs) cutoff)) tonnage_decile
  FROM
    `emlab-gcp.piracy.{vessel_info_table}`
  CROSS JOIN
    tonnage_cutoffs
  WHERE
    design_speed >= 10),
  fuel_prices AS(
  SELECT
    date departure_date,
    price_usd_mt
  FROM
    `emlab-gcp.piracy.{fuel_price_table}`),
  ungridded_data AS(
  SELECT
    mmsi,
    trip_id,
    DATE(departure_timestamp) departure_date,
    DATE(timestamp) date,
    ST_GEOGPOINT(lon, lat) ais_position,
    hours,
    distance_km,
    -- This can be NULL when hours is 0, but no fuel is used
    IF(hours = 0,0,main_fuel_consumption_mt_inst) main_fuel_mt,
    aux_fuel_consumption_mt_inst aux_fuel_mt
  FROM
    `emlab-gcp.piracy.{ungridded_data_table}`
    -- Only keep data from list of filtered trips
  JOIN(SELECT trip_id FROM `emlab-gcp.piracy.{keep_these_trips_table}`) USING(trip_id)),
  -- Fuel costs and emissions are the same as the _inst versions in voyage_data.sql
  -- Labor costs are the same as code/4.1_cost_regressions.R (5.55 USD per hour, fixed 2018 ITF wage rate)
  ais_positions AS(
  SELECT
    * EXCEPT(mmsi, departure_date, crew, hours, main_fuel_mt, aux_fuel_mt, price_usd_mt),
    price_usd_mt * (main_fuel_mt + aux_fuel_mt) fuel_cost_usd,
    crew * hours * 5.55 labor_cost_usd,
    3.17 * (main_fuel_mt + aux_fuel_mt) emissions_co2_mt,
    87 * main_fuel_mt + 57 * aux_fuel_mt emissions_nox_kg,
    20 * 3.3 * (main_fuel_mt + aux_fuel_mt) emissions_sox_kg
  FROM
    ungridded_data
  JOIN
    vessel_info
  USING
    (mmsi)
  LEFT JOIN
    fuel_prices
  USING
    (departure_date)),
  -- Aggregate by trip first, so BigQuery doesn't have to count distinct trips across all pings
  by_attack_date_trip AS(
  SELECT
    attack_id,
    -- Inner radius of the ring the distance falls in, e.g. 80 or 100 km is in the 80-160 km ring
    [{ring_inner_radii_km}][OFFSET(RANGE_BUCKET(ST_DISTANCE(ais_position, attack_position) / 1000, ARRAY<FLOAT64>[{ring_inner_radii_km}]) - 1)] inner_radius_km,
    date,
    trip_id,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    tonnage_decile,
    SUM(distance_km) distance_km,
    SUM(fuel_cost_usd) fuel_cost_usd,
    SUM(labor_cost_usd) labor_cost_usd,
    SUM(emissions_co2_mt) emissions_co2_mt,
    SUM(emissions_nox_kg) emissions_nox_kg,
    SUM(emissions_sox_kg) emissions_sox_kg
  FROM
    ais_positions
  JOIN
    attack_spheres
  ON
    ST_DWITHIN(ais_position, attack_position, {sphere_radius_km} * 1000)
  GROUP BY ALL),
  by_attack_date_class AS(
  SELECT
    attack_id,
    inner_radius_km,
    date,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    tonnage_decile,
    -- Each row is a trip
    COUNT(*) number_trips,
    -- These trips are not included in total_cost_usd
    COUNTIF(fuel_cost_usd + labor_cost_usd IS NULL) number_trips_missing_cost,
    SUM(distance_km) total_distance_km,
    SUM(fuel_cost_usd) total_fuel_cost_usd,
    SUM(labor_cost_usd) total_labor_cost_usd,
    SUM(fuel_cost_usd + labor_cost_usd) total_cost_usd,
    SUM(emissions_co2_mt) total_emissions_co2_mt,
    SUM(emissions_nox_kg) total_emissions_nox_kg,
    SUM(emissions_sox_kg) total_emissions_sox_kg
  FROM
    by_attack_date_trip
  GROUP BY ALL),
  all_combinations AS(
  SELECT
    attack_id,
    inner_radius_km,
    outer_radius_km,
    date,
    date = attack_date date_has_attack,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    tonnage_decile
  FROM
    attack_spheres
  CROSS JOIN
    UNNEST(GENERATE_DATE_ARRAY('{study_period_starting_date}', '{study_period_ending_date}')) AS date
  CROSS JOIN
    rings
  CROSS JOIN
    (SELECT DISTINCT * EXCEPT(mmsi, crew) FROM vessel_info))
SELECT
  all_combinations.*,
  IFNULL(number_trips,0) number_trips,
  IFNULL(number_trips_missing_cost,0) number_trips_missing_cost,
  IFNULL(total_distance_km,0) total_distance_km,
  -- Keep these as NULL if there are trips, but they are all missing data
  IF(number_trips IS NULL,0,total_fuel_cost_usd) total_fuel_cost_usd,
  IF(number_trips IS NULL,0,total_labor_cost_usd) total_labor_cost_usd,
  IF(number_trips IS NULL,0,total_cost_usd) total_cost_usd,
  IF(number_trips IS NULL,0,total_emissions_co2_mt) total_emissions_co2_mt,
  IF(number_trips IS NULL,0,total_emissions_nox_kg) total_emissions_nox_kg,
  IF(number_trips IS NULL,0,total_emissions_sox_kg) total_emissions_sox_kg
FROM
  all_combinations
LEFT JOIN
  by_attack_date_class
ON
  all_combinations.attack_id = by_attack_date_class.attack_id
  AND all_combinations.inner_radius_km = by_attack_date_class.inner_radius_km
  AND all_combinations.date = by_attack_date_class.date
  -- best_vessel_type can be NULL, which = doesn't match
  AND all_combinations.best_vessel_type IS NOT DISTINCT FROM by_attack_date_class.best_vessel_type
  AND all_combinations.best_vessel_type_cargo = by_attack_date_class.best_vessel_type_cargo
  AND all_combinations.registry_vessel_type_any_cargo = by_attack_date_class.registry_vessel_type_any_cargo
  AND all_combinations.registry_vessel_type_always_cargo = by_attack_date_class.registry_vessel_type_always_cargo
  -- tonnage_decile is never NULL, since design_speed needs tonnage, but just in case
  AND all_combinations.tonnage_decile IS NOT DISTINCT FROM by_attack_date_class.tonnage_decile
