# Albacore workflow

Run everything from the root of the repository. Parameters are in
`workflows/config/config_alb.R`. Data are read and written in `data-raw/`.

## Config: what to check first

| Parameter | What to set |
|---|---|
| `request_tag` | folder of the raw data, in `data-raw/sql/` |
| `stock_domain`, `seapodym_res`, `seapodym_mask_file` | domain, resolution and mask of the SEAPODYM configuration. The three must match |
| `cluster_file`, `k_opr`, `merge_clusters` | clustering file, number of clusters, clusters to merge |
| `fisheries_tag` | output folder of the longline fisheries. **New name for each clustering**, or the previous results are overwritten |
| `seapodym_version` | output folder of the SEAPODYM files. **New name for each version** |
| `seapodym_years` | first and last year written |
| `min_len`, `max_len` | length classes of the SEAPODYM configuration |

After an update of the seafisheries package, reinstall it: the documents use the
installed version.

## Pipeline

Raw data: run `workflows/sql_queries.R` (access to the SPC database needed), or
copy an existing `data-raw/sql/<request_tag>/`.

**1. Clean the data**

```bash
quarto render workflows/alb/longline.qmd
quarto render workflows/alb/other.qmd
```

**2. Cluster the longline records** (in R)

```r
longlineTypology::runClustering(
  "data-raw/processed/alb/LL_EC_LF_mm.RDS", "sp_hbf_latabs",
  species = "alb", outdir = "data-raw/clusters/sp_hbf_latabs_pc4")

# numbers of clusters available
readRDS("data-raw/clusters/sp_hbf_latabs_pc4/cluster_diagnostics.RDS")$freq_df
```

- In: `LL_EC_LF_mm.RDS`, written by `longline.qmd`
- Out: `cluster_diagnostics.RDS`, in `outdir`
- Then, in the config: `cluster_file` = this file, `k_opr` = one of the `n_clusters` listed

**3. Define the fisheries and write the SEAPODYM files**

```bash
quarto render workflows/alb/LL_fisheries.qmd
quarto render workflows/alb/format_seapodym.qmd
```

The files are in `data-raw/seapodym/alb/<seapodym_version>/`: effort and catch,
length frequencies, regions, readme, PDF report, and
`alb_fisheries_*.csv`, which gives the cluster of each fishery.

## Pipeline with the monofilament periods

Same step 1. `monofilament.qmd` then replaces `LL_fisheries.qmd`: each cluster is
split into three fisheries, before, during and after the change to monofilament.
Its settings are in its first chunk, not in the config.

**1. Set the periods**, in `monofilament.qmd`:

- `mono_cutoffs`: start and end year of the change, per flag
- `mono_cluster_file`: where the clustering will be, in a **new folder**
- `mono_tag`: output folder, **new name for each test**

**2. Split the data**

```bash
quarto render workflows/alb/monofilament.qmd
```

It stops after writing the data of each period, as there is no clustering yet.

**3. Cluster the post period** (in R)

```r
longlineTypology::runClustering(
  "data-raw/processed/alb/monofilament/LL_EC_LF_mm_post.RDS", "sp_hbf_latabs",
  species = "alb", outdir = "data-raw/cluster_mono/<new folder>")
```

- In: `LL_EC_LF_mm_post.RDS`, written by step 2
- Out: `cluster_diagnostics.RDS`, in `outdir`
- Then, in `monofilament.qmd`: `mono_cluster_file` = this file, `mono_k` = number of clusters

**4. Define the fisheries**: same command as step 2, which now runs to the end.

**5. Write the SEAPODYM files**: in the config, set `fisheries_tag` = `mono_tag`,
`cluster_file`, `k_opr` and `merge_clusters` as in `monofilament.qmd`, and a new
`seapodym_version`. Then:

```bash
quarto render workflows/alb/format_seapodym.qmd
```

**To test other years, start again from step 1.** A clustering is only valid for
the years it was made with: the PDF shows a warning if they do not match.
