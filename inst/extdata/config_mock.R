# ==============================================================================
# Configuration for the simulated data of mock_fisheries_data(), used by the
# vignettes. It has the same parameters as workflows/config/config_alb.R, and
# can replace it to run the workflow documents on the simulated data.
# ==============================================================================

species     <- "ALB"                       # species code as in the SQL tables
species_all <- c("yft", "skj", "bet", "alb", "oth")

# ---- Data ---------------------------------------------------------------------
request_tag <- "mock"
sql_folder  <- here::here("data-raw", "sql", request_tag)
save_folder <- here::here("data-raw", "processed", "mock")
save_it     <- TRUE                        # save intermediate objects to RDS
verbose     <- FALSE                       # TRUE prints the messages of each step

# ---- Spatial ------------------------------------------------------------------
# Domain as cell edges: the whole Pacific, domain of the 1 degree package mask
stock_domain <- list(lat = c(-55, 65), lon = c(89, 289))
# limits of the 1 degree cell centres
lat_range <- c(stock_domain$lat[1] + 0.5, stock_domain$lat[2] - 0.5)
lon_range <- c(stock_domain$lon[1] + 0.5, stock_domain$lon[2] - 0.5)

use_temperature_mask  <- FALSE
temperature_mask_file <- system.file("extdata/masks/temp_mask.RDS", package = "seafisheries")
min_temp              <- 10                # degrees C

# ---- Longline -----------------------------------------------------------------
hbf_threshold_cap <- 50                    # maximum HBF, captain logbooks
hbf_threshold_obs <- 55                    # maximum HBF, observers
trip_gap_days     <- 3                     # days without sets that start a new trip
bathymetry_file   <- system.file("extdata/masks/ocean_region.RDS", package = "seafisheries")
bathymetry_values <- c("1" = 0, "2" = 0.5, "3" = 1)
hbf_cat_breaks    <- c(10, 19, 29)
rai_w_tiers       <- list(c("flag", "yr", "latCent", "lonCent"), c("flag", "yr"), "yr")
rai_w_min_fish    <- 30

# ---- Length frequency ---------------------------------------------------------
len_conversion <- list()                   # coefficients of standardize_length_code(),
                                           # e.g. list(SD = c(a = , b = )); none for albacore
lf_len_range   <- c(30, 140)               # plausible lengths (cm)
lf_min_bins    <- 3                        # minimum length classes per aggregated sample

# ---- Fisheries ----------------------------------------------------------------
cluster_file   <- here::here("data-raw", "clusters", "mock", "cluster_diagnostics.RDS")
k_opr          <- 4                        # number of clusters
merge_clusters <- NULL                     # e.g. list("1" = c(1, 2)) merges 2 into 1
fisheries_tag  <- "sp_hbf_latabs_k4"       # output folder

assign_method       <- "lda"
assign_prior        <- "tiered"
assign_prior_tiers  <- list(c("flag", "year"), "flag")
assign_prior_min_n  <- 30
assign_fit_years    <- NULL                # NULL = fit years of the clustering
assign_missing_vars <- c("mean_hbf", "hbf_cat", "mean_len")

assign_delta_group    <- c("flag", "year")
assign_delta_coverage <- 0.2
thr_E                 <- 1                 # minimum effort of a delta cell

min_len    <- 40                           # length classes of the SEAPODYM files (cm)
max_len    <- 130
plot_years <- c(2001, 2008)

hampel_EC        <- list(year_window = 5, radius_km = 500, k = 7)
hampel_LF        <- list(month_window = 12, k = 7)
rerun_hampel_opr <- TRUE

# ---- Other gears --------------------------------------------------------------
oth_gears     <- NULL                      # NULL = all of them
oth_fisheries <- list(G = "G", T = "T")    # the others go to the dummy fishery

# ---- SEAPODYM files -----------------------------------------------------------
seapodym_version       <- "v1"
seapodym_res           <- 1                # degrees
seapodym_mask_file     <- system.file("extdata/masks/mask_era5_np_1deg_po_cor_noIO.txt",
									  package = "seafisheries")
dest_folder_seapodym   <- here::here("data-raw", "seapodym", "mock", seapodym_version)
seapodym_years         <- NULL             # NULL = all years
hampel_adjusted_effort <- TRUE
lf_max_fish            <- 500              # maximum number of fish of a length sample
lf_region_res          <- 5                # length regions enlarged to this size (degrees)
bin_len                <- 1
length_bins            <- as.character(seq(min_len, max_len, by = bin_len))

ll_folder <- file.path(save_folder, "LL_fisheries", fisheries_tag)
seapodym_inputs <- list(
	L = list(ec = file.path(ll_folder, c("LL_EC_hampel_opr.RDS", "LL_EC_hampel_raidelta.RDS")),
			 lf = file.path(ll_folder, c("LL_LF_hampel_opr.RDS", "LL_LF_hampel_rai.RDS"))),
	O = list(ec = file.path(save_folder, "OTH", "OTH_EC_hampel.RDS"),
			 lf = file.path(save_folder, "OTH", "OTH_LF_hampel.RDS"))
)
seapodym_dummy <- c(
	LL_captain    = file.path(save_folder, "LL_cap_dummy.RDS"),
	LL_observer   = file.path(save_folder, "LL_obs_dummy.RDS"),
	LL_delta      = file.path(ll_folder, "LL_EC_raidelta_dummy.RDS"),
	LL_unassigned = file.path(ll_folder, "LL_EC_raidelta_unassigned.RDS"),
	OTH           = file.path(save_folder, "OTH", "OTH_EC_dummy.RDS")
)
