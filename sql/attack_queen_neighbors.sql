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
    `emlab-gcp.piracy.{asam_data_table}`)
SELECT
  attack_id,
  lon_bin_attacked,
  lat_bin_attacked,
  lon_bin_attacked + lon_step * {pixel_size} lon_bin_around,
  lat_bin_attacked + lat_step * {pixel_size} lat_bin_around,
  -- The 8 pixels touching the attack pixel
  GREATEST(ABS(lon_step), ABS(lat_step)) = 1 queen_8,
  -- All 24 pixels within two pixels of the attack pixel
  GREATEST(ABS(lon_step), ABS(lat_step)) <= 2 queen_16
FROM
  attack_pixels
CROSS JOIN
  UNNEST(GENERATE_ARRAY(-2, 2)) lon_step
CROSS JOIN
  UNNEST(GENERATE_ARRAY(-2, 2)) lat_step
WHERE
  NOT (lon_step = 0
    AND lat_step = 0)
