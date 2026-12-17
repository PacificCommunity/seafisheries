# Yellowfin workflow

Run everything from the root of the repository. Parameters are in
`workflows/config/config_yft.R`. Data are read and written in `data-raw/`.

## Config: what to check first

| Parameter | What to set |
|---|---|
| `request_tag` | folder of the raw data, in `data-raw/sql/` |
| `stock_domain`, `seapodym_res`, `seapodym_mask_file` | domain, resolution and mask of the SEAPODYM configuration. The three must match |
| `cluster_file`, `k_opr`, `merge_clusters` | clustering file, number of clusters, clusters to merge |
| `fisheries_tag` | output folder of the longline fisheries. **New name for each clustering**, or the previous results are overwritten |
| `seapodym_version` | output folder of the SEAPODYM files. **New name for each version** |
| `seapodym_years` | first and last year written |
| `iattc_folder` | folder of the IATTC length files (purse seine, EPO) |
| `min_len`, `max_len` | length classes of the SEAPODYM configuration |

After an update of the seafisheries package, reinstall it: the documents use the
installed version.

## Pipeline

Raw data: run `workflows/sql_queries.R` (access to the SPC database needed), or
copy an existing `data-raw/sql/<request_tag>/`. To add the purse seine and
pole-and-line tables to an existing folder, set `request_tag` in the script to its
name: the files already there are not downloaded again.

IATTC length files, in `data-raw/iattc/`:

```
IATTC_2009/regions_IATTC_fix4.csv
IATTC_2012/PDSizeFreqTunas.txt
IATTC_2025/YFT/YFTLengths2012-2025.txt
IATTC_2025/YFT/WellSampleData2012-2025.txt
```

**1. Clean the data**

```bash
quarto render workflows/yft/longline.qmd
quarto render workflows/yft/purse_seine.qmd
quarto render workflows/yft/pole_line.qmd
quarto render workflows/yft/other.qmd
```

**2. Cluster the longline records** (in R)

```r
longlineTypology::runClustering(
  "data-raw/processed/yft/LL_EC_LF_mm.RDS", "sp_hbf_latabs",
  species = "yft", outdir = "data-raw/clusters/yft_sp_hbf_latabs_pc4")

# numbers of clusters available
readRDS("data-raw/clusters/yft_sp_hbf_latabs_pc4/cluster_diagnostics.RDS")$freq_df
```

- In: `LL_EC_LF_mm.RDS`, written by `longline.qmd`
- Out: `cluster_diagnostics.RDS`, in `outdir`
- Then, in the config: `cluster_file` = this file, `k_opr` = one of the `n_clusters` listed

**3. Define the fisheries and write the SEAPODYM files**

```bash
quarto render workflows/yft/LL_fisheries.qmd
quarto render workflows/yft/format_seapodym.qmd
```

The files are in `data-raw/seapodym/yft/<seapodym_version>/`: effort and catch,
length frequencies, regions, readme, PDF report, and
`yft_fisheries_*.csv`, which gives the cluster of each fishery.
