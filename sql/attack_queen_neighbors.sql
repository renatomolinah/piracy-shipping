-- Description:
-- For each attack, the pixels within two pixels of the attack pixel (second-order queen neighbors).
-- Each row is an attack and neighboring pixel. The attack pixel itself is not included.
#standardSQL
-- Same pixels as the gridded data
CREATE TEMP FUNCTION
  bin(x FLOAT64) AS (FLOOR(x/{pixel_size}) * {pixel_size});
CREATE TEMP FUNCTION
  wrap_around_dateline(lon FLOAT64) AS (lon - 360 * FLOOR((lon + 180) / 360));
WITH
  neighbors AS(
  SELECT
    reference attack_id,
    bin(lon) lon_bin_attacked,
    bin(lat) lat_bin_attacked,
    -- Center of each neighboring pixel
    bin(lon) + (lon_step + 0.5) * {pixel_size} lon_center,
    bin(lat) + (lat_step + 0.5) * {pixel_size} lat_center,
    GREATEST(ABS(lon_step), ABS(lat_step)) pixels_away
  FROM
    `emlab-gcp.piracy.{asam_data_table}`
  CROSS JOIN
    UNNEST(GENERATE_ARRAY(-2, 2)) lon_step
  CROSS JOIN
    UNNEST(GENERATE_ARRAY(-2, 2)) lat_step)
SELECT
  attack_id,
  lon_bin_attacked,
  lat_bin_attacked,
  bin(wrap_around_dateline(lon_center)) lon_bin_around,
  bin(lat_center) lat_bin_around,
  -- The 8 pixels touching the attack pixel
  pixels_away = 1 queen_8,
  -- All 24 pixels within two pixels of the attack pixel
  pixels_away <= 2 queen_16
FROM
  neighbors
WHERE
  -- Not the attack pixel itself
  pixels_away > 0
  -- Pixels past the poles don't exist
  AND ABS(lat_center) < 90
