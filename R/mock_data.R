# ==============================================================================
# Simulated raw tables, in the format returned by the SQL queries of
# workflows/sql_queries.R, for the vignettes, the examples and the tests.
# ==============================================================================

.MOCK_SPECIES <- c("yft", "skj", "bet", "alb", "oth")

# Longline strategies: share of each species in the catch (numbers), catch rate
# (fish per 100 hooks), hooks between floats, area and mean albacore length (cm)
.MOCK_STRATEGIES <- data.frame(
	strategy = c("alb_shallow", "alb_deep", "yft", "bet_deep"),
	yft = c(0.10, 0.22, 0.50, 0.16),
	skj = c(0.02, 0.03, 0.08, 0.02),
	bet = c(0.04, 0.10, 0.12, 0.50),
	alb = c(0.70, 0.45, 0.10, 0.10),
	oth = c(0.14, 0.20, 0.20, 0.22),
	rate = c(6.0, 4.8, 3.9, 3.3),
	hbf = c(8, 28, 10, 20),
	lat_min = c(-34, -30, -10, -12), lat_max = c(-24, -18, 2, 0),
	lon_min = c(160, 162, 150, 190), lon_max = c(205, 215, 185, 240),
	len = c(78, 92, 94, 98),
	stringsAsFactors = FALSE)

# Flags: share of their trips in each strategy, share of the trips with a
# captain logbook, length class (cm) of their aggregated length samples
.MOCK_FLEETS <- data.frame(
	flag = c("CN", "FJ", "JP", "TW", "VU"),
	alb_shallow = c(0.1, 0.0, 0.5, 0.7, 0.3),
	alb_deep    = c(0.5, 0.7, 0.0, 0.1, 0.7),
	yft         = c(0.0, 0.3, 0.4, 0.0, 0.0),
	bet_deep    = c(0.4, 0.0, 0.1, 0.2, 0.0),
	coverage    = c(0.50, 0.95, 0.80, 0.60, 0.85),
	lstrat      = c(1, 1, 2, 2, 1),
	stringsAsFactors = FALSE)

# Mean weight of a fish (kg)
.MOCK_WEIGHT <- c(yft = 28, skj = 4, bet = 38, alb = 16, oth = 20)


#' Simulated fisheries data
#'
#' Simulates the raw tables downloaded by the SQL queries of the workflows
#' (`workflows/sql_queries.R`): same table names, same column names, limited to
#' the columns that the workflows use. They can be processed with the package
#' functions, or saved as RDS files and used as the input of a workflow.
#'
#' Vessels of five flags make trips of consecutive sets in the South Pacific,
#' with one of four longline strategies that differ by species composition,
#' hooks between floats (HBF) and area. The strategies overlap: two of them
#' target albacore in neighbouring latitudes and differ mainly by their HBF.
#' Part of the trips has a captain logbook, a few have an observer or a port
#' sample. The raised tables are summed over every trip, with or without a
#' logbook, so that they exceed the logbooks, except for one flag and year.
#'
#' Errors are planted in the raw tables, each in its own rows. Their number is
#' in the `"planted"` attribute, with the function that deals with them.
#'
#' The data are made up: flags, areas and catches do not describe any real
#' fishery.
#'
#' @param processed Logical; `FALSE` (default) returns the raw tables, `TRUE`
#'   the same data after cleaning, as at the end of the cleaning vignette.
#' @param years Integer vector; years simulated.
#' @param n_vessels Number of vessels per flag.
#' @param seed Random seed. The random number state of the session is restored.
#'
#' @return With `processed = FALSE`, a named list of data frames:
#' \describe{
#'   \item{EC_LL_captain}{captain logbooks, one row per longline set. Catch in
#'     numbers and kg, effort in hooks.}
#'   \item{EC_LL_obs}{observer data, one row per longline set.}
#'   \item{EC_LL_rai}{raised longline data, one row per flag, month and 5 degree
#'     cell. Catch in numbers and metric tons, effort in hundreds of hooks.}
#'   \item{EC_OTH_rai}{raised data of other gears (troll, gillnet, handline).
#'     Catch in metric tons, effort in days.}
#'   \item{LF_tufman}{lengths measured by observers and port samplers, one row
#'     per fish.}
#'   \item{LF_agg}{aggregated length frequencies, one row per sample and length
#'     class.}
#'   \item{truth}{strategy of each logbook set (`set_uid`, `strategy`).}
#' }
#' and the attribute `"planted"`, a data frame with the number of rows of each
#' planted error.
#'
#' With `processed = TRUE`, a list with `records` (operational records per
#' vessel, month and 1 degree cell), `set_ids` (sets of each record), `raised`
#' (raised records), `lengths` (albacore lengths measured by observers, per set)
#' and `truth`.
#'
#' @examples
#' mock <- mock_fisheries_data(years = 2005:2006)
#' names(mock)
#' head(attr(mock, "planted"))
#'
#' @family mock data
#' @export
mock_fisheries_data <- function(processed = FALSE, years = 2001:2008, n_vessels = 4, seed = 1) {
	old <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
		get(".Random.seed", envir = globalenv()) else NULL
	on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
		assign(".Random.seed", old, envir = globalenv()))
	set.seed(seed)

	sets <- .mock_sets(years, n_vessels)
	cap  <- .mock_captain(sets)
	obs  <- .mock_observer(sets)
	rai  <- .mock_raised(sets)
	oth  <- .mock_other_gears(years)
	lfo  <- .mock_lf_operational(sets)
	lfa  <- .mock_lf_aggregated(sets, years)
	raw <- list(EC_LL_captain = cap$data, EC_LL_obs = obs$data, EC_LL_rai = rai$data,
				EC_OTH_rai = oth, LF_tufman = lfo$data, LF_agg = lfa$data,
				truth = data.frame(set_uid = c(paste0("cap_", sets$id[sets$logged]),
											   paste0("obs_", sets$id[sets$observed])),
								   strategy = c(sets$strategy[sets$logged], sets$strategy[sets$observed]),
								   stringsAsFactors = FALSE))
	attr(raw, "planted") <- rbind(cap$planted, obs$planted, rai$planted, lfo$planted, lfa$planted)
	if (processed) .mock_process(raw) else raw
}


# ---- True sets ---------------------------------------------------------------

# every set of every vessel, with or without a logbook
.mock_sets <- function(years, n_vessels) {
	S <- .MOCK_STRATEGIES; fleets <- .MOCK_FLEETS; sp <- .MOCK_SPECIES
	sea <- .mock_sea_cells()

	months <- seq_len(12 * length(years))
	trips <- expand.grid(v = seq_len(n_vessels), month = months, i_flag = seq_len(nrow(fleets)))
	trips <- trips[stats::runif(nrow(trips)) < 0.8, ]
	trips$s <- vapply(trips$i_flag, function(i)
		sample.int(nrow(S), 1, prob = unlist(fleets[i, S$strategy])), integer(1))

	# the vessels of a flag with the same strategy fish around the same place
	area <- unique(trips[, c("i_flag", "s", "month")])
	centre <- vapply(area$s, function(s) {
		i <- which(sea$lat > S$lat_min[s] & sea$lat < S$lat_max[s] &
				   	sea$lon > S$lon_min[s] & sea$lon < S$lon_max[s])
		i[sample.int(length(i), 1)]
	}, integer(1))
	m <- match(paste(trips$i_flag, trips$s, trips$month), paste(area$i_flag, area$s, area$month))
	trips$lat <- sea$lat[centre[m]]; trips$lon <- sea$lon[centre[m]]
	trips$day0 <- sample.int(20, nrow(trips), replace = TRUE)
	trips$trip_id <- seq_len(nrow(trips))
	trips$logged   <- stats::runif(nrow(trips)) < fleets$coverage[trips$i_flag]
	trips$observed <- trips$logged & stats::runif(nrow(trips)) < 0.12
	trips$port     <- !trips$observed & stats::runif(nrow(trips)) < 0.06

	n_sets <- 4
	d <- trips[rep(seq_len(nrow(trips)), each = n_sets), ]
	n <- nrow(d)
	d$set_no <- rep(seq_len(n_sets), length.out = n)
	lat <- d$lat + stats::rnorm(n, 0, 0.9); lon <- d$lon + stats::rnorm(n, 0, 0.9)
	on_sea <- paste(floor(lat) + 0.5, floor(lon) + 0.5) %in% paste(sea$lat, sea$lon)
	d$lat <- round(ifelse(on_sea, lat, d$lat), 3)
	d$lon <- round(ifelse(on_sea, lon, d$lon), 3)
	yr <- years[(d$month - 1) %/% 12 + 1]; mm <- (d$month - 1) %% 12 + 1
	d$date <- as.Date(sprintf("%d-%02d-01", yr, mm)) + d$day0 + d$set_no - 1
	d$yr <- yr; d$mm <- mm
	d$flag <- fleets$flag[d$i_flag]
	d$vessel <- paste0(d$flag, "_VESSEL_", d$v)
	d$strategy <- S$strategy[d$s]

	vessel_hbf <- matrix(stats::rnorm(nrow(fleets) * n_vessels, 0, 1.5), nrow(fleets))
	d$hbf <- pmax(round(S$hbf[d$s] + vessel_hbf[cbind(d$i_flag, d$v)] + stats::rnorm(n, 0, 2)), 4)
	d$hooks <- round(stats::rnorm(n, 2500, 300), -1)

	share <- as.matrix(S[d$s, sp]) * matrix(stats::rlnorm(n * length(sp), 0, 0.35), n)
	share <- share / rowSums(share)
	rate <- S$rate[d$s] * exp(0.15 * sin(2 * pi * mm / 12) + stats::rnorm(n, 0, 0.25))
	for (x in sp) {
		d[[paste0(x, "_n")]] <- stats::rnbinom(n, size = 15, mu = rate * share[, x] * d$hooks / 100)
		d[[paste0(x, "_kg")]] <- round(d[[paste0(x, "_n")]] * .MOCK_WEIGHT[[x]] * stats::rlnorm(n, 0, 0.08), 1)
	}
	d$len <- S$len[d$s] + 2 * sin(2 * pi * mm / 12)
	d <- d[order(d$date, d$vessel), ]
	d$id <- seq_len(n)
	rownames(d) <- NULL
	d
}

# sea cells of the package masks (1 degree, inside a 5 degree sea cell)
.mock_sea_cells <- function() {
	p1 <- readRDS(system.file("extdata/masks/pmask_lookup.RDS", package = "seafisheries"))
	p5 <- readRDS(system.file("extdata/masks/p5mask_lookup.RDS", package = "seafisheries"))
	in5 <- paste(floor(p1$latCent / 5) * 5 + 2.5, floor(p1$lonCent / 5) * 5 + 2.5) %in%
		paste(p5$latCent, p5$lonCent)
	data.frame(lat = p1$latCent[in5], lon = p1$lonCent[in5])
}


# ---- Raw tables --------------------------------------------------------------

# catch columns of the SQL tables: <sp>_nrec (catch rows of the species),
# <sp>_n, <sp>_n_na, <sp>_<unit>, <sp>_<unit>_na. A species without catch has
# no catch row: nrec = 0 and missing catch.
.mock_catch_cols <- function(d, unit, n_na = TRUE, numbers = TRUE, scale = 1) {
	out <- list()
	for (x in .MOCK_SPECIES) {
		n <- d[[paste0(x, "_n")]]; kg <- d[[paste0(x, "_kg")]]
		rec <- as.integer(n > 0)
		out[[paste0(x, "_nrec")]] <- rec
		if (numbers) out[[paste0(x, "_n")]] <- if (n_na) ifelse(rec > 0, n, NA) else n
		if (numbers && n_na) out[[paste0(x, "_n_na")]] <- 0L * rec
		out[[paste0(x, "_", unit)]] <- ifelse(rec > 0, kg * scale, NA)
		out[[paste0(x, "_", unit, "_na")]] <- 0L * rec
	}
	as.data.frame(out)
}

.mock_planted <- function(table, ...) {
	x <- list(...)
	data.frame(table = table, error = vapply(x, `[[`, "", 1), n = as.integer(vapply(x, `[[`, "", 2)),
			   handled_by = vapply(x, `[[`, "", 3), stringsAsFactors = FALSE)
}

.mock_captain <- function(sets) {
	s <- sets[sets$logged, ]
	d <- data.frame(log_set_id = s$id, activity_id = 1L, flag_id = s$flag, vesselname = s$vessel,
					logdate = s$date, latd = s$lat, lond = s$lon, hooks_n = s$hooks,
					hk_bt_flt_n = s$hbf, .mock_catch_cols(s, "kg"), stringsAsFactors = FALSE)
	pool <- sample.int(nrow(d))
	take <- function(n) { i <- pool[seq_len(n)]; pool <<- pool[-seq_len(n)]; i }
	n <- max(round(nrow(d) / 250), 3)
	sp_rec <- paste0(.MOCK_SPECIES, "_nrec"); sp_n <- paste0(.MOCK_SPECIES, "_n")
	sp_kg <- paste0(.MOCK_SPECIES, "_kg")

	i <- take(3 * n)
	d$latd[i[seq_len(n)]] <- NA; d$logdate[i[n + seq_len(n)]] <- NA; d$hooks_n[i[2 * n + seq_len(n)]] <- NA
	d$hooks_n[take(n)] <- 0
	i <- take(n); d$hooks_n[i] <- 0; d[i, sp_rec] <- 0L; d[i, c(sp_n, sp_kg)] <- NA
	i <- take(n); d$lond[i] <- round(stats::runif(n, 300, 340), 3)
	d$hk_bt_flt_n[take(8 * n)] <- NA
	d$hk_bt_flt_n[take(n)] <- 0
	d$hk_bt_flt_n[take(n)] <- sample(80:250, n, replace = TRUE)
	i <- take(2 * n); d$hooks_n[i] <- d$hooks_n[i] / 100
	i <- take(2 * n); i <- i[d$alb_nrec[i] > 0]; d$alb_kg[i] <- NA; d$alb_kg_na[i] <- d$alb_nrec[i]
	n_kg <- length(i)

	new_id <- function(k) max(d$log_set_id) + seq_len(k)
	typed <- d[take(n), ]; typed$log_set_id <- new_id(n)
	typed$vesselname <- paste0(typed$vesselname, "  ")
	copies <- d[take(n), ]
	d <- rbind(d, typed, copies)
	other <- d[pool[seq_len(2 * n)], ]
	other$log_set_id <- new_id(2 * n); other$activity_id <- sample(2:4, 2 * n, replace = TRUE)
	other$hooks_n <- NA; other$hk_bt_flt_n <- NA; other[sp_rec] <- 0L; other[c(sp_n, sp_kg)] <- NA
	d <- rbind(d, other)
	d <- d[order(d$log_set_id), ]; rownames(d) <- NULL

	list(data = d, planted = .mock_planted("EC_LL_captain",
		c("activity other than a fishing set", 2 * n, "filter on activity_id"),
		c("missing position, date or effort", 3 * n, "remove_invalid()"),
		c("catch without effort", n, "remove_dummy_fisheries()"),
		c("no catch and no effort", n, "remove_zero_fisheries()"),
		c("row returned twice by the query", n, "remove_duplicates()"),
		c("set typed twice, trailing spaces in the vessel name", n, "trim_vesselname(), then distinct() without the id"),
		c("position outside the Pacific", n, "apply_pacific_mask()"),
		c("HBF missing", 8 * n, "treat_hbf()"),
		c("HBF equal to 0", n, "treat_hbf()"),
		c("HBF too high", n, "treat_hbf()"),
		c("effort 100 times too low", 2 * n, "apply_hampel()"),
		c("albacore weight missing", n_kg, "mean weight per fish")))
}

# decimal degrees (0-360) to degrees and decimal minutes with a cardinal
.mock_dmm <- function(x, lon = FALSE) {
	west <- lon & x > 180
	a <- ifelse(west, 360 - x, abs(x))
	deg <- floor(a); min <- round((a - deg) * 60, 3)
	deg <- ifelse(min >= 60, deg + 1, deg); min <- ifelse(min >= 60, 0, min)
	card <- if (lon) ifelse(west, "W", "E") else ifelse(x < 0, "S", "N")
	paste0(sprintf(if (lon) "%03d" else "%02d", as.integer(deg)), sprintf("%06.3f", min), card)
}

# whole degrees with a cardinal, south-west corner of a cell
.mock_short <- function(x, lon = FALSE) {
	west <- lon & x > 180
	a <- ifelse(west, 360 - x, abs(x))
	card <- if (lon) ifelse(west, "W", "E") else ifelse(x < 0, "S", "N")
	paste0(sprintf(if (lon) "%03d" else "%02d", as.integer(a)), card)
}

.mock_observer <- function(sets) {
	s <- sets[sets$observed, ]
	d <- data.frame(l_set_id = s$id, obstrip_id = s$trip_id, vessel_flag_id = s$flag,
					vessel_name = s$vessel, set_date = s$date,
					set_start_lat = .mock_dmm(s$lat), set_start_lon = .mock_dmm(s$lon, TRUE),
					hook_set = s$hooks, hk_bt_flt = s$hbf, .mock_catch_cols(s, "kg", n_na = FALSE),
					stringsAsFactors = FALSE)
	bad <- c("2275.000S", "12.30.5S", "S", "1530.000E")
	i <- sample.int(nrow(d), length(bad))
	d$set_start_lat[i] <- bad
	rownames(d) <- NULL
	list(data = d, planted = .mock_planted("EC_LL_obs",
		c("unreadable latitude", length(bad), "convert_coordinates_df(), remove_invalid()")))
}

.mock_raised <- function(sets) {
	sp <- .MOCK_SPECIES
	num <- c("hooks", paste0(sp, "_n"), paste0(sp, "_kg"))
	s <- sets
	s$lat5 <- floor(s$lat / 5) * 5; s$lon5 <- floor(s$lon / 5) * 5
	g <- stats::aggregate(s[num], s[c("flag", "yr", "mm", "lat5", "lon5")], sum)

	# one flag and year raised below its logbooks
	low <- g$flag == "FJ" & g$yr == max(g$yr)
	g[low, num] <- g[low, num] * 0.6
	g[paste0(sp, "_n")] <- round(g[paste0(sp, "_n")])
	g <- g[order(g$flag, g$yr, g$mm), ]
	d <- data.frame(L_BEST_ID = seq_len(nrow(g)), FLAG_CODE = g$flag, FLEET_CODE = g$flag,
					YY = g$yr, MM = g$mm, LAT_SHORT = .mock_short(g$lat5), LON_SHORT = .mock_short(g$lon5, TRUE),
					HHOOKS = round(g$hooks / 100, 1), fleet_desc = paste(g$flag, "longline"),
					.mock_catch_cols(g, "mt", scale = 1 / 1000), stringsAsFactors = FALSE)
	list(data = d, planted = .mock_planted("EC_LL_rai",
		c("records of a flag and year raised below its logbooks", sum(low), "reconcile_delta()")))
}

# troll (T), gillnet (G) and handline (H) catch, 5 degree cells
.mock_other_gears <- function(years) {
	sea <- .mock_sea_cells()
	box <- list(T = c(-44, -36), G = c(-40, -31), H = c(-20, -6))
	flag <- c(T = "NZ", G = "JP", H = "FJ")
	d <- do.call(rbind, lapply(names(box), function(g) {
		x <- expand.grid(k = 1:3, mm = if (g == "T") c(1:4, 12) else 1:12, yr = years)
		cells <- sea[sea$lat > box[[g]][1] & sea$lat < box[[g]][2] & sea$lon > 165 & sea$lon < 210, ]
		i <- sample.int(nrow(cells), nrow(x), replace = TRUE)
		n <- nrow(x)
		data.frame(gear = g, flag = flag[[g]], yr = x$yr, mm = x$mm,
				   lat5 = floor(cells$lat[i] / 5) * 5, lon5 = floor(cells$lon[i] / 5) * 5,
				   days = stats::rpois(n, 20) + 1,
				   yft_n = if (g == "H") 5 else 0, skj_n = 0, bet_n = 0, alb_n = 20, oth_n = 2)
	}))
	for (x in .MOCK_SPECIES)
		d[[paste0(x, "_kg")]] <- round(d[[paste0(x, "_n")]] * d$days * .MOCK_WEIGHT[[x]] / 4 *
									   	stats::rlnorm(nrow(d), 0, 0.3), 1)
	d$days[sample.int(nrow(d), round(nrow(d) / 20))] <- 0
	data.frame(A_BEST_ID = seq_len(nrow(d)), GEAR_CODE = d$gear, FLAG_CODE = d$flag, YY = d$yr, MM = d$mm,
			   LAT_SHORT = .mock_short(d$lat5), LON_SHORT = .mock_short(d$lon5, TRUE), ASTRAT_CODE = "5",
			   DAYS = d$days, .mock_catch_cols(d, "mt", numbers = FALSE, scale = 1 / 1000),
			   stringsAsFactors = FALSE)
}

.mock_lf_operational <- function(sets) {
	fish <- function(s, sp, max_n, mean, sd) {
		k <- pmin(s[[paste0(sp, "_n")]], max_n)
		i <- rep(seq_len(nrow(s)), k)
		data.frame(row = i, sp_code = toupper(sp), len = round(stats::rnorm(length(i), mean[i], sd)),
				   stringsAsFactors = FALSE)
	}
	# observers: one sample per set
	s <- sets[sets$observed, ]
	f <- rbind(fish(s, "alb", 25, s$len, 6), fish(s, "yft", 8, rep(120, nrow(s)), 12))
	obs <- data.frame(id = paste0("OBS", s$trip_id[f$row]), set_id = as.character(s$id[f$row]),
					  data_source = "longline observer", flag_id = s$flag[f$row],
					  vesselname = s$vessel[f$row], gear = "L", sp_code = f$sp_code, len = f$len,
					  len_code = "UF", measure_date = s$date[f$row], lat_from = .mock_dmm(s$lat[f$row]),
					  lon_from = .mock_dmm(s$lon[f$row], TRUE), lat_to = NA_character_, lon_to = NA_character_,
					  all_tuna_sampled = NA, all_tuna_unloaded = NA, stringsAsFactors = FALSE)
	# port sampling: one sample per trip, after the last set
	p <- sets[sets$port, ]
	last <- p[!duplicated(p$trip_id, fromLast = TRUE), ]
	rng <- function(v, fun) as.vector(tapply(p[[v]], factor(p$trip_id, levels = last$trip_id), fun))
	last$lat1 <- rng("lat", min); last$lat2 <- rng("lat", max)
	last$lon1 <- rng("lon", min); last$lon2 <- rng("lon", max)
	last$alb_n <- 40
	f <- fish(last, "alb", 40, last$len, 6)
	port <- data.frame(id = paste0("PORT", last$trip_id[f$row]), set_id = NA_character_,
					   data_source = "port sampling", flag_id = last$flag[f$row],
					   vesselname = last$vessel[f$row], gear = "L", sp_code = f$sp_code, len = f$len,
					   len_code = "UF", measure_date = last$date[f$row] + 1,
					   lat_from = .mock_dmm(last$lat1[f$row]), lon_from = .mock_dmm(last$lon1[f$row], TRUE),
					   lat_to = .mock_dmm(last$lat2[f$row]), lon_to = .mock_dmm(last$lon2[f$row], TRUE),
					   all_tuna_sampled = NA, all_tuna_unloaded = NA, stringsAsFactors = FALSE)
	d <- rbind(obs, port)

	alb <- sample(which(d$sp_code == "ALB"))
	yft <- sample(which(d$sp_code == "YFT"))
	n_code <- round(length(alb) / 100); n_len <- max(round(length(alb) / 500), 4)
	d$len_code[alb[seq_len(n_code)]] <- "NM"
	i <- alb[n_code + seq_len(n_len)]; d$len[i] <- rep(c(0, 999), length.out = n_len)
	# albacore of one trip typed in inches: the trip of a deep albacore set with
	# the most other samples nearby (5 degrees, 12 months)
	target <- s[s$strategy == "alb_deep", ]
	near <- vapply(seq_len(nrow(target)), function(k)
		length(unique(target$trip_id[abs(target$lat - target$lat[k]) < 2.5 & abs(target$lon - target$lon[k]) < 2.5 &
									 	abs(as.numeric(target$date - target$date[k])) < 365])), integer(1))
	trip <- target$trip_id[which.max(near)]
	in_trip <- which(d$id == paste0("OBS", trip) & d$sp_code == "ALB" & d$len > 30 & d$len < 140)
	d$len[in_trip] <- round(d$len[in_trip] / 2.54)
	# yellowfin measured from the snout to the second dorsal fin
	i <- yft[seq_len(round(length(yft) / 20))]
	d$len[i] <- round((d$len[i] / 3.951)^(1 / 0.8369)); d$len_code[i] <- "SD"
	list(data = d, planted = .mock_planted("LF_tufman",
		c("albacore without a valid length code", n_code, "infer_len_code_from_trip()"),
		c("impossible albacore length", n_len, "filter on the length range"),
		c("albacore lengths of a trip typed in inches", length(in_trip), "apply_hampel()"),
		c("yellowfin with another length code", length(i), "standardize_length_code()")))
}

.mock_lf_aggregated <- function(sets, years) {
	s <- sets
	s$qtr <- (s$mm - 1) %/% 3 + 1
	s$lat5 <- floor(s$lat / 5) * 5; s$lon5 <- floor(s$lon / 5) * 5
	s$w_len <- s$len * s$alb_n
	g <- stats::aggregate(s[c("alb_n", "w_len")], s[c("flag", "yr", "qtr", "lat5", "lon5")], sum)
	g <- g[g$alb_n > 60, ]
	g <- g[sample.int(nrow(g), round(nrow(g) * 0.4)), ]
	ll <- data.frame(gr = "L", sp = "ALB", flag = g$flag, yr = g$yr, qtr = g$qtr, lat = g$lat5,
					 lon = g$lon5, mean = g$w_len / g$alb_n, school = NA_character_,
					 lstrat = .MOCK_FLEETS$lstrat[match(g$flag, .MOCK_FLEETS$flag)], stringsAsFactors = FALSE)
	troll <- expand.grid(lat = c(-45, -40), lon = c(165, 170, 180), yr = years)
	troll <- data.frame(gr = "T", sp = "ALB", flag = "NZ", yr = troll$yr, qtr = 1, lat = troll$lat,
						lon = troll$lon, mean = 64, school = NA_character_, lstrat = 1)
	seine <- expand.grid(school = c("F", "L", "U", "A", "N"), yr = years, stringsAsFactors = FALSE)
	seine <- data.frame(gr = "S", sp = "SKJ", flag = "US", yr = seine$yr, qtr = 2, lat = -5, lon = 170,
						mean = 50, school = seine$school, lstrat = 1)
	h <- rbind(ll, troll, seine)
	h$astrat <- "5"; h$id <- seq_len(nrow(h))

	is_ll <- sample(which(h$gr == "L"))
	k <- max(round(length(is_ll) / 60), 2)
	i_strat <- is_ll[seq_len(k)]; i_month <- is_ll[k + seq_len(5 * k)]
	i_out <- is_ll[6 * k + seq_len(k)]; i_few <- is_ll[7 * k + seq_len(k)]
	h$astrat[i_strat] <- "X"
	h$lon[i_out] <- 340
	h$mm <- 3 * (h$qtr - 1) + sample.int(3, nrow(h), replace = TRUE)
	h$mm[i_month] <- 0

	d <- do.call(rbind, lapply(seq_len(nrow(h)), function(i) {
		len <- floor(stats::rnorm(80, h$mean[i], 6) / h$lstrat[i]) * h$lstrat[i]
		t <- table(len)
		if (i %in% i_few) t <- t[seq_len(min(2, length(t)))]
		data.frame(i = i, len = as.numeric(names(t)), n = as.integer(t))
	}))
	out <- data.frame(STRAT_ID = h$id[d$i], YR = h$yr[d$i], QTR = h$qtr[d$i], MON = h$mm[d$i], GR = h$gr[d$i],
					  FLAG_ID = h$flag[d$i], FLEET_ID = h$flag[d$i], SP_ID = h$sp[d$i],
					  SCHTYPE_ID = h$school[d$i], ASTRAT = h$astrat[d$i], LAT_SHORT = .mock_short(h$lat[d$i]),
					  LON_SHORT = .mock_short(h$lon[d$i], TRUE), LSTRAT = h$lstrat[d$i], LEN = d$len,
					  FREQ = d$n, stringsAsFactors = FALSE)
	clean <- which(d$i %in% setdiff(is_ll, c(i_strat, i_month, i_out, i_few)))
	i <- sample(clean, 3 * k)
	out$LEN[i[seq_len(k)]] <- NA
	out$LEN[i[-seq_len(k)]] <- out$LEN[i[-seq_len(k)]] + 0.5
	n_of <- function(ids) sum(d$i %in% ids)
	list(data = out, planted = .mock_planted("LF_agg",
		c("invalid strata code", n_of(i_strat), "filter_valid_categories()"),
		c("month equal to 0", n_of(i_month), "fill_missing_month()"),
		c("position outside the Pacific", n_of(i_out), "filter_bounding_box()"),
		c("samples with 1 or 2 length classes", n_of(i_few), "remove_sparse_lf_samples()"),
		c("missing length", k, "remove_invalid()"),
		c("length with decimals", 2 * k, "floor_lf_lengths()")))
}


# ---- Processed tables --------------------------------------------------------

.mock_process <- function(raw) {
	n_cols <- paste0(.MOCK_SPECIES, "_n"); w_cols <- paste0(.MOCK_SPECIES, "_w")
	mask  <- readRDS(system.file("extdata/masks/pmask_lookup.RDS", package = "seafisheries"))
	mask5 <- readRDS(system.file("extdata/masks/p5mask_lookup.RDS", package = "seafisheries"))
	catch <- function(d, unit, scale) {
		for (x in .MOCK_SPECIES) {
			n <- d[[paste0(x, "_n")]]; n[is.na(n)] <- 0
			w <- d[[paste0(x, "_", unit)]] * scale; w[d[[paste0(x, "_nrec")]] == 0] <- 0
			d[[paste0(x, "_n")]] <- n; d[[paste0(x, "_w")]] <- w
		}
		d
	}
	clean <- function(d) {
		d <- convert_coordinates_df(d)
		d$latCent <- roundTo.5(d$latitude); d$lonCent <- roundTo.5(d$longitude)
		d <- process_catch_data(d, c("ymd", "latitude", "longitude", "E"), n_cols, "E", "latCent", "lonCent",
								mask, gear = "L", vesselname_col = "vesselname")
		distinct(d, across(-"set_uid"), .keep_all = TRUE)
	}
	utils::capture.output({
		cap <- raw$EC_LL_captain |> filter(.data$activity_id == 1) |> catch("kg", 1 / 1000) |>
			transmute(set_uid = paste0("cap_", .data$log_set_id), flag = .data$flag_id, .data$vesselname,
					  ymd = .data$logdate, latitude = .data$latd, longitude = .data$lond,
					  E = .data$hooks_n / 100, hbf = .data$hk_bt_flt_n, across(all_of(c(n_cols, w_cols)))) |>
			clean()
		obs <- raw$EC_LL_obs |> catch("kg", 1 / 1000) |>
			transmute(set_uid = paste0("obs_", .data$l_set_id), flag = .data$vessel_flag_id,
					  vesselname = .data$vessel_name, ymd = .data$set_date, latitude = .data$set_start_lat,
					  longitude = .data$set_start_lon, E = .data$hook_set / 100, hbf = .data$hk_bt_flt,
					  across(all_of(c(n_cols, w_cols)))) |>
			clean()
		rai <- raw$EC_LL_rai |> catch("mt", 1) |>
			transmute(flag = .data$FLAG_CODE, ymd = make_date(.data$YY, .data$MM, 15),
					  latitude = .data$LAT_SHORT, longitude = .data$LON_SHORT, E = .data$HHOOKS,
					  across(all_of(c(n_cols, w_cols)))) |>
			convert_coordinates_df() |>
			mutate(latCent = .data$latitude + 2.5, lonCent = .data$longitude + 2.5) |>
			process_catch_data(c("ymd", "latitude", "longitude", "E"), n_cols, "E", "latCent", "lonCent", mask5)
	})
	opr <- bind_rows(anti_join(cap, obs, by = c("flag", "vesselname", "ymd", "latCent", "lonCent")), obs)
	for (x in .MOCK_SPECIES) {
		n <- opr[[paste0(x, "_n")]]; w <- opr[[paste0(x, "_w")]]; ok <- !is.na(w)
		opr[[paste0(x, "_w")]][!ok] <- n[!ok] * sum(w[ok]) / sum(n[ok])
	}
	opr <- opr |>
		mutate(ymd = make_date(year(.data$ymd), month(.data$ymd), 15)) |>
		group_by(.data$flag, .data$vesselname, .data$ymd, .data$latCent, .data$lonCent) |>
		mutate(row_id = cur_group_id()) |> ungroup()
	records <- opr |>
		group_by(.data$row_id, .data$flag, .data$vesselname, .data$ymd, latitude = .data$latCent,
				 longitude = .data$lonCent) |>
		summarise(across(all_of(c("E", n_cols, w_cols)), sum),
				  mean_hbf = if (all(is.na(.data$hbf))) NA_real_ else mean(.data$hbf, na.rm = TRUE),
				  .groups = "drop") |>
		mutate(hbf_outlier = ifelse(is.na(.data$mean_hbf), "missing", "valid"), latAbs = abs(.data$latitude)) |>
		as.data.frame()
	lengths <- raw$LF_tufman |>
		filter(.data$sp_code == "ALB", .data$data_source == "longline observer",
			   .data$len >= 30, .data$len <= 140) |>
		transmute(.data$set_id, ymd = .data$measure_date, .data$len)
	rownames(lengths) <- NULL
	list(records = records, set_ids = as.data.frame(opr[, c("row_id", "set_uid")]), raised = as.data.frame(rai),
		 lengths = lengths, truth = raw$truth)
}
