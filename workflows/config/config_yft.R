# ==============================================================================
# Yellowfin (YFT) configuration, sourced by workflows/yft/*.qmd
# Parameters only: libraries are loaded in the qmd files.
# ==============================================================================

species     <- "YFT"                       # species code as in the SQL tables
species_all <- c("yft", "skj", "bet", "alb", "oth")  # catch columns from sql_queries.R

# ---- Data ---------------------------------------------------------------------
request_tag <- "2026-11-24"                # folder written by workflows/sql_queries.R
sql_folder  <- here::here("data-raw", "sql", request_tag)
save_folder <- here::here("data-raw", "processed", tolower(species))
save_it     <- TRUE                        # save intermediate objects to RDS
verbose     <- FALSE                       # TRUE prints each cleaning step's console
                                           # output in the rendered document

# ---- Spatial ------------------------------------------------------------------
# Stock domain: the SEAPODYM model domain of the stock, as cell EDGES (parfile
# latitudeMin/Max, longitudeMin/Max). Records whose cell centre lies outside are
# removed (1 deg operational cells, 5 deg raised cells, length samples); land
# cells are still removed with the package 1 deg Pacific mask.
# Whole Pacific (1 deg ERA5 grid):
stock_domain <- list(lat = c(-55, 65), lon = c(89, 289))

# 1 deg cell-centre bounds of the domain, used by the range filters
lat_range <- c(stock_domain$lat[1] + 0.5, stock_domain$lat[2] - 0.5)
lon_range <- c(stock_domain$lon[1] + 0.5, stock_domain$lon[2] - 0.5)

# ---- Masks --------------------------------------------------------------------
use_temperature_mask <- TRUE               # TRUE removes records in cells colder than min_temp
temperature_mask_file <- system.file("extdata/masks/temp_mask.RDS", package = "seafisheries")
min_temp <- 10                             # degrees C, records in colder cells removed

# ---- Clustering variables -------------------------------------------------------
# Bathymetry regions of the 1 deg cells (columns lat, lon, region) and the
# value given to each region in bat_cat
bathymetry_file   <- system.file("extdata/masks/ocean_region.RDS", package = "seafisheries")
bathymetry_values <- c("1" = 0, "2" = 0.5, "3" = 1)
# HBF categories: (-Inf, 10], (10, 19], (19, 29], (29, Inf] -> 0, 1/3, 2/3, 1
hbf_cat_breaks    <- c(10, 19, 29)

# ---- Longline -----------------------------------------------------------------
hbf_threshold_cap <- 50                    # captain logbooks, max HBF = 49 in the data
hbf_threshold_obs <- 55                    # observers, see plot_hbf_histogram()
trip_gap_days     <- 3                     # days without sets that start a new trip

# ---- Raised data ----------------------------------------------------------------
# Missing weights of raised records reported in numbers: number x mean weight
# per fish of the species, from raised records with both, finest tier first;
# a tier is used when its reference has at least rai_w_min_fish fish.
rai_w_tiers    <- list(c("flag", "yr", "latCent", "lonCent"), c("flag", "yr"), "yr")
rai_w_min_fish <- 30

# ---- Length frequency ---------------------------------------------------------
# Conversion of other length codes to UF (upper jaw to caudal fork):
# UF = a * len^b. Codes not listed here and not UF are dropped.
# Factors: Macdonald et al. 2020, SC16/ST-IP-06, Table A2 (US treated as SD).
len_conversion <- list(
	SD = c(a = 3.951,  b = 0.8369),
	US = c(a = 3.951,  b = 0.8369),
	PS = c(a = 11.385, b = 0.6619)
)
# Plausible yellowfin lengths (cm UF): outside, lengths are removed as errors.
lf_len_range      <- c(20, 250)
lf_min_bins       <- 3                     # min distinct length bins per aggregated sample

# ---- Fisheries (LL_fisheries.qmd) -----------------------------------------------
# longlineTypology output, copied from the clustering run (gitignored)
cluster_file   <- here::here("data-raw", "clusters", "yft_sp_hbf_latabs_pc4", "cluster_diagnostics.RDS")
k_opr          <- 7
merge_clusters <- NULL                     # e.g. list("3" = c(3, 5)) merges 5 into 3 (saved numbering)
fisheries_tag  <- "sp_hbf_latabs_pc4_k7"   # output folder: <save_folder>/LL_fisheries/<tag>

# Assignment of records without every clustering variable (no valid HBF, raised)
assign_method      <- "lda"                # "lda" or "centroid"
assign_prior       <- "tiered"             # "tiered", "global" or "equal"
assign_prior_tiers <- list(c("flag", "year"), "flag")
assign_prior_min_n <- 30
assign_fit_years   <- NULL                 # NULL = fit years of the clustering
# Clustering variables that can be missing in a record (operation-level
# information, absent from some logbooks and from the raised data). Only those
# used by the scenario count; the species fractions and latitude are computed
# from the catch and position of every record.
assign_missing_vars <- c("mean_hbf", "hbf_cat", "mean_len")

# Delta (raised - operational)
assign_delta_group    <- c("flag", "year") # reconciliation: operational + delta = raised per group
assign_delta_coverage <- 0.2               # min logbook share of a cell's raised effort to split
                                           # its delta like the logbook fisheries
thr_E <- 1                                 # delta cells with effort <= thr_E set aside as dummy

# Length frequency outputs: lengths outside are capped to the bounds, and the
# length bins of the SEAPODYM files will be min_len:max_len.
min_len <- 20
max_len <- 250

# Figures of LL_fisheries.qmd (CPUE maps and time series): years shown.
# Does not filter the data or the outputs.
plot_years <- c(1980, 2022)

# Hampel filter
hampel_EC <- list(year_window = 5, radius_km = 250, k = 7)
hampel_LF <- list(month_window = 6, k = 7)
# FALSE: LL_fisheries.qmd reuses LL_EC_hampel_opr.RDS of a previous run instead
# of rerunning the (slow) Hampel filter on the operational records. For
# testing only: the file must come from a run with the same fisheries.
rerun_hampel_opr <- TRUE

# ---- Other gears (other.qmd) ------------------------------------------------------
# Gears other than longline (L), purse seine (S) and pole-and-line (P).
oth_gears     <- NULL   # gear codes kept, e.g. c("T", "G"); NULL = all of them
# Fisheries of the other gears: name = gear code written for SEAPODYM (gr
# column), value = gear codes it holds, "all" = every gear. Gears not listed go
# to the dummy fishery D (catch removal only). NULL = one fishery per gear.
# Separate fisheries, e.g.: list(G = c("G", "H"), T = "T")
oth_fisheries <- list(O = "all")

# ---- Purse seine (purse_seine.qmd) ------------------------------------------------
# TRUE keeps only the SPC length samples of the WCPFC area
ps_lf_wcpfc_only <- TRUE
# IATTC length data, used for the purse seine fisheries of the EPO
iattc_folder  <- here::here("data-raw", "iattc")
iattc_regions <- file.path(iattc_folder, "IATTC_2009", "regions_IATTC_fix4.csv")
iattc_raised  <- file.path(iattc_folder, "IATTC_2012", "PDSizeFreqTunas.txt")          # 1961-2011, raised
iattc_lengths <- file.path(iattc_folder, "IATTC_2025", "YFT", "YFTLengths2012-2025.txt")   # 2012-2025, raw
iattc_wells   <- file.path(iattc_folder, "IATTC_2025", "YFT", "WellSampleData2012-2025.txt")
# last year of the raw samples: they are raised with the SPC catch, incomplete after
iattc_last_year <- 2020

# ---- SEAPODYM formatting (format_seapodym.qmd) -------------------------------------
seapodym_version <- "v1"
# SEAPODYM grid: domain = stock_domain (cell edges, as latitudeMin/Max and
# longitudeMin/Max of the parfile), resolution in degrees (parfile deltaX / 60)
seapodym_res       <- 1
# mask of the SEAPODYM configuration (0 = land), one row per latitude, north first
seapodym_mask_file <- system.file("extdata/masks/mask_era5_np_1deg_po_cor_noIO.txt",
								  package = "seafisheries")
dest_folder_seapodym <- here::here("data-raw", "seapodym", tolower(species), seapodym_version)
seapodym_years <- c(NA, 2025)            # first and last year written; NA = no limit, NULL = all years
hampel_adjusted_effort <- TRUE           # TRUE: effort adjusted by the Hampel filter
lf_max_fish <- 500                       # LF samples (fishery x year x quarter x region) capped to this
lf_region_res <- 2                       # LF regions smaller than this (deg) are expanded to the
                                         # cell containing them; NULL = model resolution
bin_len     <- 1
length_bins <- as.character(seq(min_len, max_len, by = bin_len))

# Gear outputs, in fishery order. Missing files are skipped (with a message).
# Fishery labels: gear code of the records (gr) + number, numbered across the
# groups in this order.
seapodym_inputs <- list(
	S = list(ec = file.path(save_folder, "PS", "PS_EC_hampel.RDS"),
			 lf = file.path(save_folder, "PS", "PS_LF_hampel.RDS")),
	P = list(ec = file.path(save_folder, "PL", "PL_EC_hampel.RDS"),
			 lf = file.path(save_folder, "PL", "PL_LF_hampel.RDS")),
	O = list(ec = file.path(save_folder, "OTH", "OTH_EC_hampel.RDS"),
			 lf = file.path(save_folder, "OTH", "OTH_LF_hampel.RDS")),
	L = list(ec = file.path(save_folder, "LL_fisheries", fisheries_tag,
							c("LL_EC_hampel_opr.RDS", "LL_EC_hampel_raidelta.RDS")),
			 lf = file.path(save_folder, "LL_fisheries", fisheries_tag,
			 			   c("LL_LF_hampel_opr.RDS", "LL_LF_hampel_rai.RDS")))
)
# Catch without effort and catch without a fishery -> one dummy fishery, last
# (gear D, catch removal only, no Hampel filter, no LF). Purse seine catch
# without effort is in purse seine fishery 9.
# Raised longline records without effort (LL_rai_dummy.RDS) are not included:
# their catch may already be in the logbook dummies.
seapodym_dummy <- c(
	LL_captain    = file.path(save_folder, "LL_cap_dummy.RDS"),
	LL_observer   = file.path(save_folder, "LL_obs_dummy.RDS"),
	LL_delta      = file.path(save_folder, "LL_fisheries", fisheries_tag, "LL_EC_raidelta_dummy.RDS"),
	LL_unassigned = file.path(save_folder, "LL_fisheries", fisheries_tag, "LL_EC_raidelta_unassigned.RDS"),
	OTH           = file.path(save_folder, "OTH", "OTH_EC_dummy.RDS"),
	PL            = file.path(save_folder, "PL", "PL_EC_dummy.RDS"),
	PS_unassigned = file.path(save_folder, "PS", "PS_EC_unassigned.RDS")
)

