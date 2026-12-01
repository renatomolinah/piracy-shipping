-- Description:
-- Here we aggregate shipping activity, costs, and emissions inside a sphere around each attack.
-- Only the portion of each voyage that is inside the sphere is included.
-- Each row is an attack sphere (attack_id) by date by vessel class. Vessel class is the combination of
-- best_vessel_type, best_vessel_type_cargo, registry_vessel_type_any_cargo, and registry_vessel_type_always_cargo.
-- For each sphere, we include every date in the study period for each vessel class that is ever in the sphere.
-- Vessel classes that are never in the sphere are not included.
-- If a sphere never has any trips, it has one row per date, and all four vessel class columns are NULL.
-- best_vessel_type can also be NULL when there are trips, but the other three columns can't be.
-- This includes all vessels in vessel_info, and not just the main sample. Filter to
-- best_vessel_type_cargo to get the same vessels as the main voyage-level analysis.
-- A trip is counted on every date it has a ping inside the sphere, so summing
-- number_trips across dates does not give the number of unique trips.
-- Spheres overlap, so the same ping can count towards more than one attack_id.
#standardSQL
WITH
  -- Make one sphere per attack, centered on the attack location
  -- Each row in the ASAM data is a unique reference
  attack_spheres AS(
  SELECT
    reference attack_id,
    DATE(date) attack_date,
    ST_GEOGPOINT(lon, lat) attack_position
  FROM
    `emlab-gcp.piracy.{asam_data_table}`),
  -- Get the vessel class columns, so that the data can be filtered to the same samples as the
  -- voyage-level analysis (main sample, any cargo, and always cargo)
  -- We can't filter by design speed after aggregating across trips, so do it here
  -- design_speed >= 10 is from code/0.0_data_set_up.R, and is used for all of those samples
  -- (this also removes vessels missing design_speed)
  vessel_info AS(
  SELECT
    mmsi,
    crew,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo
  FROM
    `emlab-gcp.piracy.{vessel_info_table}`
  WHERE
    design_speed >= 10),
  -- As in voyage_data.sql, we will add fuel prices based on the voyage departure date
  fuel_prices AS(
  SELECT
    date departure_date,
    price_usd_mt
  FROM
    `emlab-gcp.piracy.{fuel_price_table}`),
  -- Pull AIS positions from ungridded_data
  ais_positions AS(
  SELECT
    trip_id,
    crew,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    DATE(departure_timestamp) departure_date,
    DATE(timestamp) date,
    hours,
    distance_km,
    -- Some pings with 0 hours are missing implied speed, so their main fuel consumption is NULL
    -- They don't use any fuel, so set this to 0. Otherwise, a trip that only has
    -- these pings inside a sphere on a given date would have a missing cost
    IF(hours = 0, 0, main_fuel_consumption_mt_inst) main_fuel_consumption_mt_inst,
    aux_fuel_consumption_mt_inst,
    ST_GEOGPOINT(lon, lat) ais_position
  FROM
    `emlab-gcp.piracy.{ungridded_data_table}`
    -- Only keep data from list of filtered trips
  JOIN(SELECT trip_id FROM `emlab-gcp.piracy.{keep_these_trips_table}`) USING(trip_id)
  JOIN
    vessel_info
  USING
    (mmsi)),
  -- Only keep AIS positions that are inside each sphere
  -- Then summarize by sphere-by-trip-by-date
  by_sphere_trip_date AS(
  SELECT
    attack_id,
    trip_id,
    date,
    departure_date,
    crew,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    SUM(hours) hours,
    SUM(distance_km) distance_km,
    SUM(main_fuel_consumption_mt_inst) main_fuel_consumption_mt_inst,
    SUM(aux_fuel_consumption_mt_inst) aux_fuel_consumption_mt_inst
  FROM
    ais_positions
  JOIN
    attack_spheres
  ON
    -- Distance is in meters
    ST_DWITHIN(ais_position, attack_position, {sphere_radius_km} * 1000)
  GROUP BY
    attack_id,
    trip_id,
    date,
    departure_date,
    crew,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo),
  by_sphere_trip_date_with_costs_and_emissions AS(
  SELECT
    attack_id,
    trip_id,
    date,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    distance_km,
    -- Same as total_fuel_cost_usd_inst in voyage_data.sql
    price_usd_mt * (main_fuel_consumption_mt_inst + aux_fuel_consumption_mt_inst) fuel_cost_usd,
    -- Same as labor_cost in code/4.1_cost_regressions.R, but in USD rather than thousands of USD
    -- 5.55 is the fixed 2018 ITF wage rate used there (USD per crew member per hour)
    crew * hours * 5.55 labor_cost_usd,
    -- Same as emissions_co2_mt_inst, emissions_nox_kg_inst, and emissions_sox_kg_inst in voyage_data.sql
    3.17 * (main_fuel_consumption_mt_inst + aux_fuel_consumption_mt_inst) emissions_co2_mt,
    87 * main_fuel_consumption_mt_inst + 57 * aux_fuel_consumption_mt_inst emissions_nox_kg,
    20 * 3.3 * (main_fuel_consumption_mt_inst + aux_fuel_consumption_mt_inst) emissions_sox_kg
  FROM
    by_sphere_trip_date
  LEFT JOIN
    fuel_prices
  USING
    (departure_date)),
  -- Now summarize by sphere-by-date-by-vessel class
  -- Each trip is by one vessel, so it can only be in one vessel class
  by_sphere_date_class AS(
  SELECT
    attack_id,
    date,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo,
    COUNT(DISTINCT trip_id) number_trips,
    -- Trips missing fuel or labor cost count towards number_trips and total_distance_km,
    -- but not towards total_cost_usd
    COUNT(DISTINCT
    IF
      (fuel_cost_usd + labor_cost_usd IS NULL,trip_id,NULL)) number_trips_missing_cost,
    SUM(distance_km) total_distance_km,
    SUM(fuel_cost_usd) total_fuel_cost_usd,
    SUM(labor_cost_usd) total_labor_cost_usd,
    SUM(fuel_cost_usd + labor_cost_usd) total_cost_usd,
    SUM(emissions_co2_mt) total_emissions_co2_mt,
    SUM(emissions_nox_kg) total_emissions_nox_kg,
    SUM(emissions_sox_kg) total_emissions_sox_kg
  FROM
    by_sphere_trip_date_with_costs_and_emissions
  GROUP BY
    attack_id,
    date,
    best_vessel_type,
    best_vessel_type_cargo,
    registry_vessel_type_any_cargo,
    registry_vessel_type_always_cargo),
  -- by_sphere_date_class only has dates with trips. For each one, find the range of dates it should fill:
  -- from that date until the day before the next date with trips (or the end of the study period).
  -- The first date also fills back to the start of the study period.
  -- Do this with window functions rather than joining to all dates, since a join wouldn't match
  -- NULL best_vessel_type, and BigQuery could run everything above twice
  fill_dates AS(
  SELECT
    * EXCEPT(date),
    date trip_date,
  IF
    (LAG(date) OVER sphere_class IS NULL,DATE '{study_period_starting_date}',date) fill_start_date,
    IFNULL(DATE_SUB(LEAD(date) OVER sphere_class, INTERVAL 1 DAY),DATE '{study_period_ending_date}') fill_end_date
  FROM
    by_sphere_date_class
  WINDOW
    sphere_class AS (
    PARTITION BY
      attack_id,
      best_vessel_type,
      best_vessel_type_cargo,
      registry_vessel_type_any_cargo,
      registry_vessel_type_always_cargo
    ORDER BY
      date))
-- Start with all spheres, so that we include spheres that never have any trips
SELECT
  attack_id,
  date,
  -- This is only TRUE on the date of the attack that defines the sphere,
  -- and not for other attacks that happen inside the sphere.
  -- It is TRUE for every vessel class on that date, so count distinct attack_id and not rows
  date = attack_date date_has_attack,
  best_vessel_type,
  best_vessel_type_cargo,
  registry_vessel_type_any_cargo,
  registry_vessel_type_always_cargo,
  -- Everything is 0 on dates that don't have trips (trip_date is NULL if a sphere never has any trips).
  -- If there are trips, but they are all missing a cost or emission, leave it as NULL
  IF(date = trip_date,number_trips,0) number_trips,
  IF(date = trip_date,number_trips_missing_cost,0) number_trips_missing_cost,
  IF(date = trip_date,total_distance_km,0) total_distance_km,
  IF(date = trip_date,total_fuel_cost_usd,0) total_fuel_cost_usd,
  IF(date = trip_date,total_labor_cost_usd,0) total_labor_cost_usd,
  IF(date = trip_date,total_cost_usd,0) total_cost_usd,
  IF(date = trip_date,total_emissions_co2_mt,0) total_emissions_co2_mt,
  IF(date = trip_date,total_emissions_nox_kg,0) total_emissions_nox_kg,
  IF(date = trip_date,total_emissions_sox_kg,0) total_emissions_sox_kg
FROM
  attack_spheres
LEFT JOIN
  fill_dates
USING
  (attack_id)
CROSS JOIN
  UNNEST(GENERATE_DATE_ARRAY(IFNULL(fill_start_date,DATE '{study_period_starting_date}'), IFNULL(fill_end_date,DATE '{study_period_ending_date}'), INTERVAL 1 DAY)) AS date
