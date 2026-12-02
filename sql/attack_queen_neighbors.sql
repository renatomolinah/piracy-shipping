-- Description:
-- For each attack, the pixels within two pixels of the attack pixel (second-order queen neighbors).
-- Each row is an attack and neighboring pixel. The attack pixel itself is not included.
#standardSQL
WITH
  attack_pixels AS(
  SELECT
    reference attack_id,
    -- Same pixels as the gridded data
    FLOOR(lon/{pixel_size}) * {pixel_size} lon_bin_attacked,
    FLOOR(lat/{pixel_size}) * {pixel_size} lat_bin_attacked
  FROM
    `emlab-gcp.piracy.{asam_data_table}`),
  neighbor_centers AS(
  SELECT
    attack_id,
    lon_bin_attacked,
    lat_bin_attacked,
    lon_bin_attacked + (lon_step + 0.5) * {pixel_size} lon_center,
    lat_bin_attacked + (lat_step + 0.5) * {pixel_size} lat_center,
    GREATEST(ABS(lon_step), ABS(lat_step)) pixels_away
  FROM
    attack_pixels
  CROSS JOIN
    UNNEST(GENERATE_ARRAY(-2, 2)) lon_step
  CROSS JOIN
    UNNEST(GENERATE_ARRAY(-2, 2)) lat_step
  WHERE
    NOT (lon_step = 0
      AND lat_step = 0))
SELECT
  attack_id,
  lon_bin_attacked,
  lat_bin_attacked,
  -- Bin each neighboring pixel's center the same way as the gridded data,
  -- after wrapping it around the dateline
  FLOOR((lon_center - 360 * FLOOR((lon_center + 180) / 360))/{pixel_size}) * {pixel_size} lon_bin_around,
  FLOOR(lat_center/{pixel_size}) * {pixel_size} lat_bin_around,
  -- The 8 pixels touching the attack pixel
  pixels_away = 1 queen_8,
  -- All 24 pixels within two pixels of the attack pixel
  pixels_away <= 2 queen_16
FROM
  neighbor_centers
WHERE
  -- Pixels past the poles don't exist
  ABS(lat_center) < 90
