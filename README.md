# piracy-shipping

Replication code for **The Economic and Environmental Impact of Modern Piracy on Global Shipping**.

A draft working copy of the manuscript is available here: [The Economic and Environmental Impact of Modern Piracy on Global Shipping](https://renatomolinah.com/assets/docs/piracy.pdf).

## Overview

The pipeline links piracy-attack records with vessel-tracking, wind, and fuel data to estimate how modern piracy affects shipping routes, voyage costs, and emissions. It then constructs counterfactual maps and tables. Analysis is implemented in R, with data-preparation queries in BigQuery SQL.

## Repository structure

```
piracy-shipping
  |__ code      # Numbered analysis scripts (0.x -> 4.x); run in order
  |__ r         # Helper functions and data-processing utilities
  |__ sql       # BigQuery SQL for voyage- and grid-cell-level datasets
  |__ figures   # Static figures used in the manuscript
  |__ results   # Generated figures and tables
  |__ renv      # renv package management
  |__ data      # Local data store (gitignored; not distributed in this repo)
```

The `code/` directory uses a numbered naming convention indicating execution order:

- `0.x` — data setup
- `1.x` — summary statistics
- `2.x` — grid-cell analysis (event study, `did_multiplegt_dyn`)
- `3.x` — voyage-level main estimation and robustness
- `4.x` — cost and emissions regressions, counterfactual maps and tables

## Reproducibility

### Software environment

Package dependencies are managed with [`renv`](https://rstudio.github.io/renv/articles/renv.html). After cloning the repository, run `renv::restore()` to install the recorded package versions into the project library.

### Analysis pipeline

The data-processing and analysis pipeline is orchestrated with the [`targets`](https://docs.ropensci.org/targets/) package, a Make-like tool that re-runs only the parts of the pipeline affected by upstream changes. Run `targets::tar_make()` to execute the pipeline, and `targets::tar_manifest()` or `targets::tar_visnetwork()` to inspect its structure and status.

Before the first run, point `targets` at a local cache directory with `targets::tar_config_set(store = "<path>/data/_targets")`. The same data directory provides the pointer to the input data.

In overview, the pipeline:

1. Processes the raw piracy-attack, weather, and fuel data in R. Weather is ERA5 from the Copernicus Climate Data Store: monthly means of 10 m wind and wave height (2012–2023, downloaded 2025-08-05) for the gridded and voyage-level data, and daily means (downloaded March 2026) for the attack-sphere rings. Wind direction is the direction the wind blows toward, clockwise from north.
2. Runs BigQuery SQL queries to build ungridded, gridded, and voyage-level datasets with the piracy-attack, wind, and fuel covariates. It also builds an attack-sphere dataset, with daily trips, distance, costs, and emissions by vessel class in 0–80, 80–160, 160–300, and 300–450 km rings around each attack in the Gulf of Guinea hotspot, plus a table of the `0.5°` pixels around each attack. A second version of the rings also splits each vessel class by size, using the same tonnage deciles as the voyage-level analysis, with 0s for every vessel class and decile combination with no trips. Summed over deciles, it gives the first. Daily wind and wave height for the same attacks, dates, and rings are in a separate table, to join to either version by `attack_id`, `date`, `inner_radius_km`, and `outer_radius_km`. They come from daily ERA5 data (wind at `0.25°`, wave height at `0.5°`), averaged over each ring with each pixel weighted by its area inside the ring and at sea (sea is anywhere outside Natural Earth's 1:50m countries, worked out on a `0.025°` grid). Wind speed and direction come from the mean u and v wind components, as in the voyage-level data. A ring with no sea in any pixel with data gets the nearest pixel that has both. Interim datasets (e.g., the `0.5°` gridded dataset) are materialized in BigQuery; the voyage-level and attack-sphere datasets are pulled locally as yearly parquet files.
3. Estimates the grid-cell and voyage-level models, including robustness checks.
4. Generates the final figures and tables.

### Data availability

Some of the input data are **proprietary** and cannot be redistributed in this repository. In particular, the vessel-tracking and fuel data are accessed under data-use agreements and require separate credentials; the wind data are too large to host on GitHub. Scripts that depend on restricted inputs note this at the top of the file.

A self-contained replication package that bundles the processed, redistributable data is in preparation. We are currently securing a hosting service for it; this README will be updated with access instructions once that is finalized. In the meantime, researchers who need access to the restricted inputs for replication should contact the corresponding author of the manuscript.

## AI use disclosure

Claude Code (Anthropic) was used to help write the attack-sphere ring and queen-neighbor queries (`sql/attack_sphere_rings.sql`, `sql/attack_sphere_rings_tonnage_decile.sql`, and `sql/attack_queen_neighbors.sql`), their targets in `_targets.R`, and the attack-sphere query, download, and ring weather functions (`run_gfw_query_partitioned()`, `download_year_of_bq_table()`, `download_year_of_zero_filled_bq_table()`, `upload_df_to_bq_in_chunks()`, and `make_ring_cells()` through `make_ring_weather()` in `r/targets_functions.R`).

## License

The code in this repository is released under the MIT License. See [`LICENSE`](LICENSE). Note that the underlying data are subject to separate terms and are not covered by this license.
