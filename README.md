
# seafisheries

<!-- badges: start -->
[![R-CMD-check](https://github.com/PacificCommunity/seafisheries/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/PacificCommunity/seafisheries/actions/workflows/R-CMD-check.yaml)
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
remotes::install_github("PacificCommunity/seafisheries", dependencies = TRUE, build_vignettes = TRUE)
```

[longlineTypology](https://github.com/PacificCommunity/longlineTypology) is
installed with it. Some parts need more:

| To | Needed |
|---|---|
| use the functions and read the vignettes | nothing else |
| make the PDF reports | LaTeX, e.g. `tinytex::install_tinytex()` |
| render the documents of `workflows/` | a copy of the repository, [Quarto](https://quarto.org/docs/get-started/), LaTeX and the R package `here` |
| download the raw data | the R packages `DBI` and `odbc`, and access to the SPC database |

## Vignettes

They run on simulated data (`mock_fisheries_data()`), without access to the SPC
database. If R does not find them, the package was installed without
`build_vignettes = TRUE`.

- `vignette("seafisheries")`: from raw data to a SEAPODYM file, how the albacore
  workflow is organised and how to write one for another species.
- `vignette("cleaning")`: the cleaning steps, for effort and catch and for lengths.
- `vignette("fisheries")`: the longline fisheries and the raised data.
- `vignette("seapodym")`: outlier filter, model grid and SEAPODYM files.

To try the whole workflow without the SPC data, follow "Running it on the mock
data" in `vignette("seafisheries")`.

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
3. **Cluster the longline records** with
   [longlineTypology](https://github.com/PacificCommunity/longlineTypology). The
   folder `outdir` is the one of `cluster_file` in the config:

   ```r
   longlineTypology::runClustering(
     "data-raw/processed/alb/LL_EC_LF_mm.RDS", "sp_hbf_latabs",
     species = "alb", outdir = "data-raw/clusters/sp_hbf_latabs_pc4")
   ```

   Then choose the number of clusters (`k_opr` in the config) among those kept in
   the result.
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

`workflows/alb/monofilament.qmd` can replace step 4. It makes separate fisheries
before, during and after the change to monofilament lines, with change years per
flag. The steps are at the top of the file.

The yellowfin workflow, in `workflows/yft/` with `config_yft.R`, has the same
steps, plus purse seine and pole-and-line. See its README.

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

