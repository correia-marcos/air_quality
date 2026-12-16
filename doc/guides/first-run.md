# First run: three stations, three distances

Navigation:

- Need to install R 4.6.1, launch Docker RStudio, or check inputs first? Read [setup and data acquisition](setup-and-acquisition.md)
- Ready to follow all 36 manuscript scripts in order? Open [run order](run-order.md)
- Want to check the core math by hand? See the [IDW](../tutorials/idw_golden_test.md), [outlier-cleaning](../tutorials/outlier_cleaning.md), and [variance-decomposition](../tutorials/variance_decomposition.md) tutorials
- Unsure about a repository term? Check the [glossary](../reference/glossary.md)
- Feeling lost? Go back to the [documentation index](../README.md)

**Why start here.** This hands-on tutorial takes about one minute and needs no city data.
You will create three stations on a 3–4–5 km triangle, call the project's actual distance
function, and inspect the saved Parquet checkpoint — confirming your R environment and
learning how scripts separate computing from saving before opening the four-city pipeline.

**How to prepare.** Start at the repository root. Either start interactive Docker RStudio
(`cp .env.example .env`, then `docker compose up --build`, and open
`http://localhost:8787` in your browser) or restore the project packages locally with R
4.6.1 and `renv::restore()` before opening `Coding.Rproj`. The local route also needs the
system libraries used by `sf`/`terra` and Arrow;
[Setup and data acquisition](setup-and-acquisition.md) explains both routes in detail.
Analysis scripts load installed packages; they do not install missing dependencies.

Open `Coding.Rproj` in RStudio with the restored project environment.

## Read the definitions and create the stations

```r
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "process_data", "distances.R"))

crs <- aeqd_crs(0, 0)
stations <- sf::st_as_sf(
  data.frame(station = c("A", "B", "C"),
             x = c(0, 3000, 0), y = c(0, 0, 4000)),
  coords = c("x", "y"), crs = crs
)
```

The coordinates are metres on this projected grid. A is at the origin; B is 3 km
away horizontally and C is 4 km away vertically. Their separation is
`sqrt(3^2 + 4^2) = 5` km. Inspect `stations` in RStudio.

## Compute the distances

```r
distances <- compute_distance_matrices(
  stations_sf = stations,
  station_id_col = "station",
  distance_metric = "aeqd",
  evaluation_crs = crs
)
distances$station_matrix
stopifnot(nrow(distances$station_matrix) == 9L)
```

The table contains every ordered pair: A–B and B–A both have distance 3; A–C and
C–A have distance 4; B–C and C–B have distance 5. A station's distance to itself
is zero. `geo_station_matrix` is NULL because we supplied no geographic polygons.
The function has not saved an analytical output.

## Save the result

```r
files <- write_distance_matrices(
  result = distances,
  out_dir = here::here("data", "interim", "distance_example")
)
saved_distances <- arrow::read_parquet(files[["stations"]])
```

`saved_distances` is the same table, read from its Parquet checkpoint.
[The synthetic check](../../tests/testthat/test-distance-matrices.R) tests this triangle
and the computation/saving contract. It is a small calculation, not a manuscript run.

For real data, open
[generate_distance_matrices.R](../../scripts/process_data/inputs/generate_distance_matrices.R).
Its first section reads the station and geographic files. Its second section calls the
same function four times, once per city. Its third section
saves the results in matching order. The geographic matrix connects each geographic unit
to stations; the [IDW example worked by hand](../tutorials/idw_golden_test.md) shows how
those distances become exposure estimates.

Use [HOW_TO_RUN](../HOW_TO_RUN.md) for environment setup, the complete analysis, and
verification. You do not need to learn targets to follow the individual script.
