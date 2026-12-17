
# seafisheries

<!-- badges: start -->
<!-- badges: end -->

`seafisheries` turns raw Pacific tuna fisheries data (catch-effort and
length-frequency) into the fisheries input files of the SEAPODYM model.

It provides:

- **Cleaning**: coordinate conversion to decimal degrees, removal of invalid,
  duplicated, zero-catch, zero-effort and outlying records, Pacific and
  temperature masks, gear-specific checks (hooks between floats for longline,
  school association for purse seine), length code standardisation.
- **Fisheries definition**: assignment of longline records to fisheries from a
  clustering made with [longlineTypology](https://github.com/PacificCommunity/longlineTypology),
  including records with missing variables and the difference between raised
  and operational data.
- **Outlier filtering**: Hampel filters on catch-effort and length-frequency data.
- **SEAPODYM formatting**: model grid and mask, catch-effort (`format_EC()`)
  and length-frequency (`format_LF()`) text files, and PDF reports to check
  the processing and the final files.

Data handling for each species and gear is written as Quarto workflows in
`workflows/`, which call the package functions.

## Installation

```r
# install.packages("remotes")
remotes::install_github("PacificCommunity/seafisheries")
```

`longlineTypology` is installed with it (`Remotes` field of `DESCRIPTION`).
The PDF reports need `rmarkdown` and a LaTeX installation. Downloading the raw
data needs `DBI`, `odbc` and access to the SPC SQL Server database.

## Vignettes

They run on simulated data (`mock_fisheries_data()`), without access to the SPC
database. Install the package with `build_vignettes = TRUE` to read them in R.

- `vignette("seafisheries")`: from raw data to a SEAPODYM file, how the albacore
  workflow is organised and how to write one for another species.
- `vignette("cleaning")`: the cleaning steps, for effort and catch and for lengths.
- `vignette("fisheries")`: the longline fisheries and the raised data.
- `vignette("seapodym")`: outlier filter, model grid and SEAPODYM files.

## Example: albacore workflow

The albacore workflow is in `workflows/alb/`, with its parameters in
`workflows/config/config_alb.R` (stock domain, thresholds, file paths,
clustering scenario, SEAPODYM grid). Run every step from the package root:
paths are built with `here::here()`. Data are written to `data-raw/`, which is
not tracked by git.

1. **Download the raw data**: `workflows/sql_queries.R` writes one RDS file
   per query to `data-raw/sql/<request_tag>/`. Set `request_tag` in
   `config_alb.R` to that folder.
2. **Process the longline data**: render `workflows/alb/longline.qmd`
   (cleaning, matching of length samples to catch-effort records).
3. **Cluster the longline records** with `longlineTypology`, then copy its
   `cluster_diagnostics.RDS` to the path set by `cluster_file` in the config.
4. **Define the longline fisheries**: render `workflows/alb/LL_fisheries.qmd`.
5. **Process the other gears**: render `workflows/alb/other.qmd`.
6. **Write the SEAPODYM files**: render `workflows/alb/format_seapodym.qmd`.

```bash
quarto render workflows/alb/longline.qmd
quarto render workflows/alb/LL_fisheries.qmd
quarto render workflows/alb/other.qmd
quarto render workflows/alb/format_seapodym.qmd
```

Each workflow renders a PDF that reports how many records every step removed.

The package functions can also be used alone, for example:

```r
library(seafisheries)

df <- data.frame(latitude  = c("4530S", "1000S"),
                 longitude = c("17025E", "15030.000W"),
                 E = c(2000, 0), alb_n = c(15, 3))

df <- convert_coordinates_df(df)              # decimal degrees, 0-360 longitudes
df <- remove_dummy_fisheries(df, "alb_n", "E") # catch without effort
df$latCent <- roundTo.5(df$latitude)          # 1 deg cell centres
df$lonCent <- roundTo.5(df$longitude)
```

