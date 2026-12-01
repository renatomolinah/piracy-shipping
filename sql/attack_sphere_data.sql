-- Description:
-- Here we aggregate shipping activity, costs, and emissions inside a sphere around each attack.
-- Only the portion of each voyage that is inside the sphere is included.
-- Each row is an attack sphere (attack_id) by date, for every date in the study period.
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
  -- Create table with all dates in our study period
  all_dates AS(
  SELECT
    date
  FROM
    UNNEST(GENERATE_DATE_ARRAY('{study_period_starting_date}', '{study_period_ending_date}', INTERVAL 1 DAY)) AS date ),
  -- We can't filter vessels after aggregating across trips, so do it here
  -- These are the vessel filters from the voyage-level analysis:
  -- best_vessel_type_cargo is from code/4.1_cost_regressions.R
  -- design_speed >= 10 is from code/0.0_data_set_up.R (this also removes vessels missing design_speed)
  vessel_info AS(
  SELECT
    mmsi,
    crew
  FROM
    `emlab-gcp.piracy.{vessel_info_table}`
  WHERE
    best_vessel_type_cargo
    AND design_speed >= 10),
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
    crew),
  by_sphere_trip_date_with_costs_and_emissions AS(
  SELECT
    attack_id,
    trip_id,
    date,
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
  -- Now summarize by sphere-by-date
  by_sphere_date AS(
  SELECT
    attack_id,
    date,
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
    date)
-- Start with all sphere/date combos, so that we include dates that don't have any trips
SELECT
  attack_id,
  date,
  -- This is only TRUE on the date of the attack that defines the sphere,
  -- and not for other attacks that happen inside the sphere
  date = attack_date date_has_attack,
  IFNULL(number_trips,0) number_trips,
  IFNULL(number_trips_missing_cost,0) number_trips_missing_cost,
  IFNULL(total_distance_km,0) total_distance_km,
  -- Costs and emissions are only set to 0 if there are no trips. If there are trips,
  -- but they are all missing a cost or emission, leave it as NULL
  IF(number_trips IS NULL,0,total_fuel_cost_usd) total_fuel_cost_usd,
  IF(number_trips IS NULL,0,total_labor_cost_usd) total_labor_cost_usd,
  IF(number_trips IS NULL,0,total_cost_usd) total_cost_usd,
  IF(number_trips IS NULL,0,total_emissions_co2_mt) total_emissions_co2_mt,
  IF(number_trips IS NULL,0,total_emissions_nox_kg) total_emissions_nox_kg,
  IF(number_trips IS NULL,0,total_emissions_sox_kg) total_emissions_sox_kg
FROM
  attack_spheres
CROSS JOIN
  all_dates
LEFT JOIN
  by_sphere_date
USING
  (attack_id,
    date)
