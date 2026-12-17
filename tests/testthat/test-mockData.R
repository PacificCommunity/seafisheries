# Simulated raw and processed tables

n_planted <- function(mock, table, error) {
	p <- attr(mock, "planted")
	p$n[p$table == table & p$error == error]
}

test_that("mock_fisheries_data() is reproducible and restores the random state", {
	set.seed(10)
	state <- .Random.seed
	a <- mock_fisheries_data(years = 2005:2006)
	expect_identical(.Random.seed, state)
	expect_identical(a, mock_fisheries_data(years = 2005:2006))
	expect_named(a, c("EC_LL_captain", "EC_LL_obs", "EC_LL_rai", "EC_OTH_rai", "LF_tufman", "LF_agg", "truth"))
})

test_that("the cleaning steps remove the planted logbook errors", {
	mock <- mock_fisheries_data(years = 2005:2006)
	cap  <- mock$EC_LL_captain
	planted <- function(error) n_planted(mock, "EC_LL_captain", error)
	removed <- function(before, after) nrow(before) - nrow(after)

	fishing <- cap[cap$activity_id == 1, ]
	expect_equal(removed(cap, fishing), planted("activity other than a fishing set"))
	valid <- quietly(remove_invalid(fishing, c("logdate", "latd", "lond", "hooks_n")))
	expect_equal(removed(fishing, valid), planted("missing position, date or effort"))
	n_cols <- paste0(c("yft", "skj", "bet", "alb", "oth"), "_n")
	not_empty <- quietly(remove_zero_fisheries(valid, n_cols, "hooks_n"))
	expect_equal(removed(valid, not_empty), planted("no catch and no effort"))
	effort <- quietly(remove_dummy_fisheries(not_empty, n_cols, "hooks_n"))
	expect_equal(removed(not_empty, effort), planted("catch without effort"))
	unique_rows <- quietly(remove_duplicates(effort))
	expect_equal(removed(effort, unique_rows), planted("row returned twice by the query"))
})

test_that("the processed tables are consistent", {
	p <- mock_fisheries_data(processed = TRUE, years = 2005:2006)
	expect_named(p, c("records", "set_ids", "raised", "lengths", "truth"))
	expect_false(anyNA(p$records[, c("E", "alb_n", "alb_w", "latitude", "longitude")]))
	expect_setequal(p$set_ids$row_id, p$records$row_id)
})

test_that("plot_fisheries_map() can be faceted", {
	df <- data.frame(latCent = c(0.5, 0.5, 1.5), lonCent = 160.5, f = c(1, 2, 2), C = c(1, 2, 3))
	p <- plot_fisheries_map(df, "C", facet_col = "f")
	expect_equal(nrow(p$data), 3)
	expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("the mock config fits the mock data and the package mask", {
	skip_if_not_installed("here")
	cfg <- new.env()
	sys.source(system.file("extdata/config_mock.R", package = "seafisheries"), envir = cfg)
	expect_equal(cfg$lat_range, lat_range)
	expect_equal(cfg$lon_range, lon_range)
	grid <- make_seapodym_grid(cfg$stock_domain$lat, cfg$stock_domain$lon, cfg$seapodym_res, cfg$seapodym_mask_file)
	expect_equal(nrow(read_seapodym_mask(grid)), 120 * 200)
	expect_true(cfg$species %in% mock_fisheries_data(years = 2005)$LF_tufman$sp_code)
})
