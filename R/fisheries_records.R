# ==============================================================================
# Fishery of every operational record and of every set
#
# assign_fisheries() gives each monthly operational record a fishery: the
# nearest k-means centroid when it has every clustering variable
# (apply_clusters()), otherwise the discriminant assignment on the variables it
# has (fit_assignment(), assign_records()). set_fisheries() passes the fishery
# of each monthly record to the captain and observer sets it was built from.
# ==============================================================================


#' Assign every operational record to a fishery
#'
#' Records with every clustering variable get the nearest k-means centroid,
#' as in the clustering ([apply_clusters()]). The others are assigned from the
#' variables they have ([assign_records()]), with a model fitted on the
#' complete records of the reference years ([fit_assignment()]). No value is
#' imputed for the missing variables.
#'
#' Values that are not observed are set to missing before the assignment, so
#' that imputed values present in `df` are never used: `mean_hbf` and
#' `hbf_cat` where `hbf_outlier` is not `"valid"`, and `mean_len` where
#' `len_source` is `"imputed"` (when these columns exist).
#'
#' @param df A dataframe of monthly operational records with the `*_n` catch
#'   columns, the clustering variables, the date, the flag and the latitude.
#' @param cluster_diag The longlineTypology diagnostics list
#'   (cluster_diagnostics.RDS), or the path to it.
#' @param k Number of clusters.
#' @param merge,renumber Passed to [apply_clusters()].
#' @param method,prior Passed to [assign_records()].
#' @param prior_tiers,prior_min_n Passed to [fit_assignment()].
#' @param fit_years Integer vector of length 2; years of the complete records
#'   used to fit the assignment model. `NULL` (default) uses the fit years of
#'   the clustering (`cluster_diag$fit_years`).
#' @param date_col Character; date column. Default "ymd".
#' @param lat_col Character; latitude used for `latAbs`. Default "latitude".
#' @param id_col Character; record identifier copied to the output, if present
#'   in `df`. Default "row_id".
#'
#' @return A data.frame, one row per row of `df`: `id_col` (if present),
#'   `cluster` (fishery), `source` (`"kmeans"`, `"assigned"` or `"none"` when
#'   the record has no assignment variable), `prob` (posterior probability of
#'   the fishery, 1 for k-means records), `margin`, `n_vars` and `prior_tier`
#'   (from [assign_records()], NA for k-means records). Attributes: `"fit"`
#'   (the `assignment_fit`), `"label_map"` and `"input_check"` (from
#'   [apply_clusters()]).
#'
#' @examples
#' mock <- mock_fisheries_data(processed = TRUE, years = 2005:2006)
#' clusters <- longlineTypology::runClustering(mock$records, "sp_hbf_latabs", species = "alb",
#'   n_pc = 3, sample_no = 200, kmeans_set = 3, max_k = 5,
#'   B = 5, verbose = FALSE)
#' k <- names(clusters$kmeans_full)[1]
#' fisheries <- assign_fisheries(mock$records, clusters, k = k)
#' table(fisheries$cluster, fisheries$source)
#'
#' @family fisheries assignment
#' @export
assign_fisheries <- function(df, cluster_diag, k, merge = NULL, renumber = TRUE,
							 method = c("lda", "centroid"),
							 prior = c("tiered", "global", "equal"),
							 prior_tiers = list(c("flag", "year"), "flag"), prior_min_n = 30,
							 fit_years = NULL, date_col = "ymd", lat_col = "latitude",
							 id_col = "row_id") {
	method <- match.arg(method)
	prior  <- match.arg(prior)
	diag <- if (is.character(cluster_diag)) readRDS(cluster_diag) else cluster_diag
	vars <- diag$pca_select
	.check_cols_exist(df, c(date_col, lat_col), "assign_fisheries")

	df <- assignment_vars(as.data.frame(df), diag$scenario, lat_col = lat_col)
	if ("hbf_outlier" %in% names(df)) {
		not_valid <- !df$hbf_outlier %in% "valid"
		for (v in intersect(c("mean_hbf", "hbf_cat"), names(df))) df[[v]][not_valid] <- NA_real_
	}
	if ("len_source" %in% names(df) && "mean_len" %in% names(df))
		df$mean_len[df$len_source %in% "imputed"] <- NA_real_

	km <- apply_clusters(df, diag, k, merge = merge, renumber = renumber, date_col = date_col)
	complete <- !is.na(km)

	if (is.null(fit_years)) fit_years <- diag$fit_years
	if (is.null(fit_years)) stop("assign_fisheries(): no fit_years given and none in cluster_diag")
	yr  <- as.integer(format(df[[date_col]], "%Y"))
	ref <- complete & !is.na(yr) & yr >= fit_years[1] & yr <= fit_years[2]
	fit <- fit_assignment(df[ref, , drop = FALSE], km[ref], vars = vars, prior = prior,
						  prior_tiers = prior_tiers, prior_min_n = prior_min_n,
						  scenario = diag$scenario, date_col = date_col)

	out <- data.frame(cluster = as.integer(km), source = ifelse(complete, "kmeans", "none"),
					  prob = ifelse(complete, 1, NA_real_), margin = NA_real_,
					  n_vars = ifelse(complete, length(vars), NA_integer_),
					  prior_tier = NA_character_, stringsAsFactors = FALSE)
	if (any(!complete)) {
		a <- assign_records(fit, df[!complete, , drop = FALSE], method = method, prior = prior)
		out$cluster[!complete]    <- as.integer(a$cluster)
		out$source[!complete]     <- ifelse(is.na(a$cluster), "none", "assigned")
		out$prob[!complete]       <- a$prob
		out$margin[!complete]     <- a$margin
		out$n_vars[!complete]     <- a$n_vars
		out$prior_tier[!complete] <- a$prior_tier
	}
	if (id_col %in% names(df)) out <- cbind(stats::setNames(df[id_col], id_col), out)

	attr(out, "fit") <- fit
	attr(out, "label_map") <- attr(km, "label_map")
	attr(out, "input_check") <- attr(km, "input_check")
	out
}


#' Pass the fishery of monthly records to their sets
#'
#' Each monthly operational record (vessel x month x 1 deg cell) is built from
#' captain and observer sets. Given the sets of each record and the fishery of
#' each record, returns the fishery of each set.
#'
#' @param set_ids A dataframe with one row per set: the record identifier
#'   (`id_col`) and the set identifier (`set_col`).
#' @param records A dataframe with `id_col` and the fishery column
#'   (`cluster_col`), e.g. the output of [assign_fisheries()]. Its other
#'   columns are kept.
#' @param id_col,set_col,cluster_col Column names. Defaults "row_id",
#'   "set_uid" and "cluster".
#' @param prefixes Named character vector; prefix of `set_col` for each source
#'   of sets. The output gets the source (`type`, the names) and the set
#'   identifier without its prefix (`set_id`). Default
#'   `c(captain = "cap_", observer = "obs_")`.
#'
#' @return `set_ids` joined with `records` (sets whose record is not in
#'   `records` are dropped), with `type` and `set_id`. Stops if a set gets more
#'   than one fishery; warns when sets are dropped or records have no set.
#'
#' @examples
#' set_ids <- data.frame(row_id = c(1, 1, 2), set_uid = c("cap_10", "obs_11", "cap_12"))
#' records <- data.frame(row_id = 1:2, cluster = c(3, 5))
#' set_fisheries(set_ids, records)
#'
#' @family fisheries assignment
#' @export
set_fisheries <- function(set_ids, records, id_col = "row_id", set_col = "set_uid",
						  cluster_col = "cluster",
						  prefixes = c(captain = "cap_", observer = "obs_")) {
	.check_cols_exist(set_ids, c(id_col, set_col), "set_fisheries (set_ids)")
	.check_cols_exist(records, c(id_col, cluster_col), "set_fisheries (records)")
	set_ids <- as.data.frame(set_ids)[, c(id_col, set_col)]
	records <- as.data.frame(records)
	if (anyDuplicated(records[[id_col]])) stop("set_fisheries(): duplicated ", id_col, " in records")

	out <- merge(set_ids, records, by = id_col, sort = FALSE)
	if (anyDuplicated(out[[set_col]])) stop("set_fisheries(): a set gets more than one fishery")
	n_lost <- nrow(set_ids) - nrow(out)
	if (n_lost > 0) warning("set_fisheries(): ", n_lost, " sets whose record is not in records were dropped",
							call. = FALSE)
	n_nosets <- sum(!records[[id_col]] %in% set_ids[[id_col]])
	if (n_nosets > 0) warning("set_fisheries(): ", n_nosets, " records have no set", call. = FALSE)

	out$type <- NA_character_
	out$set_id <- as.character(out[[set_col]])
	for (p in names(prefixes)) {
		hit <- startsWith(as.character(out[[set_col]]), prefixes[[p]])
		out$type[hit] <- p
		out$set_id[hit] <- substring(out$set_id[hit], nchar(prefixes[[p]]) + 1)
	}
	if (anyNA(out$type)) warning("set_fisheries(): ", sum(is.na(out$type)),
								 " sets with none of the prefixes", call. = FALSE)
	out[order(out[[set_col]]), , drop = FALSE]
}
