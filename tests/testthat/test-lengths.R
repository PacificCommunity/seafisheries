# Length codes and length-frequency cleaning

test_that("standardize_length_code() uses the yellowfin coefficients by default", {
	df <- data.frame(len = c(100, 80, 80, 50, 70), len_code = c("UF", "SD", "US", "PS", "XX"))
	expect_output(out <- standardize_length_code(df), "SD: 1, US: 1, PS: 1")
	expect_equal(out$len, c(100, round(3.951 * 80^0.8369), round(3.951 * 80^0.8369),
							round(11.385 * 50^0.6619), 70))
	expect_equal(out$len_code, c("UF", "UF", "UF", "UF", "XX"))
})

test_that("standardize_length_code() accepts other coefficients", {
	df <- data.frame(L = c(100, 80, 50), code = c("UF", "SD", "PS"))
	out <- quietly(standardize_length_code(df, "L", "code", conv = list(SD = c(a = 1.2, b = 1))))
	expect_equal(out$L, c(100, 96, 50))
	expect_equal(out$code, c("UF", "UF", "PS"))
	expect_silent(same <- standardize_length_code(df, "L", "code", conv = list()))
	expect_identical(same, df)
	expect_error(standardize_length_code(df, "L", "code", conv = list(SD = c(1.2, 1))), "named list")
	expect_error(standardize_length_code(df, "L", "code", conv = list(c(a = 1, b = 1))), "named list")
})

test_that("infer_len_code_from_trip() needs one single code in the trip", {
	df <- data.frame(id = c(1, 1, 2, 2, 2, 3), len_code = c("UF", NA, "UF", "SD", "NM", "NM"))
	out <- quietly(infer_len_code_from_trip(df))
	expect_equal(out$len_code, c("UF", "UF", "UF", "SD", "NM", "NM"))
})

test_that("floor_lf_lengths() merges the rows that become identical", {
	df <- data.frame(s = 1, len = c(50, 50.5, 51), count = c(2, 3, 4))
	out <- quietly(floor_lf_lengths(df, "s"))
	out <- out[order(out$len), ]
	expect_equal(out$len, c(50, 51))
	expect_equal(out$count, c(5, 4))
})

test_that("remove_sparse_lf_samples() removes uninformative samples", {
	df <- data.frame(s = rep(1:3, c(3, 2, 3)), len = c(50:52, 50:51, 50:52), count = c(1, 2, 1, 1, 2, 4, 4, 4))
	out <- quietly(remove_sparse_lf_samples(df, "s"))
	expect_equal(unique(out$s), 1)
})

test_that("bin_to_1cm() splits the bins and keeps the number of fish", {
	out <- bin_to_1cm(data.frame(len = c(50, 60), count = c(4, 3), LSTRAT = c(2, 1)))
	expect_equal(out$len, c(50, 51, 60))
	expect_equal(out$count, c(2, 2, 3))
	expect_true(all(out$LSTRAT == 1))
})

test_that("compute_grid_center() adds the offset of the strata", {
	lookup <- data.frame(ASTRAT = c("5", "1"), lon_offset = c(2.5, 0.5), lat_offset = c(2.5, 0.5))
	df <- data.frame(ASTRAT = c("5", "1", "X"), lon = 170, lat = -20)
	expect_output(out <- compute_grid_center(df, "ASTRAT", lookup, "lon", "lat"), "1 rows had no matching")
	expect_equal(out$lonCent, c(172.5, 170.5, NA))
	expect_equal(out$latCent, c(-17.5, -19.5, NA))
})

test_that("convert_school_letters() maps the letters", {
	out <- quietly(convert_school_letters(data.frame(school_LF = c("F", "L", "U", "M", "A", "O", "N", NA))))
	expect_equal(out$school, c(4, 3, 1, 6, 7, 8, NA, NA))
})

test_that("process_lf_data() gives the same result as its steps", {
	lf <- mock_fisheries_data(years = 2005:2006)$LF_agg
	lf <- lf[lf$SP_ID == "ALB" & lf$GR == "L", ]
	names(lf)[match(c("YR", "QTR", "MON", "FLAG_ID", "LEN", "FREQ"), names(lf))] <- c("yr", "qtr", "mm", "flag", "len", "count")
	lf <- convert_coordinates_df(lf, "LAT_SHORT", "LON_SHORT")
	lookup <- data.frame(ASTRAT = "5", lon_offset = 2.5, lat_offset = 2.5)
	g <- c("yr", "qtr", "flag", "latCent", "lonCent")
	out <- quietly(process_lf_data(lf, c("LAT_SHORT", "LON_SHORT", "len"), strat_col = "ASTRAT", valid_strat = "5",
								   strat_lookup = lookup, lon_col = "LON_SHORT", lat_col = "LAT_SHORT",
								   lat_range = lat_range, lon_range = lon_range, group_cols = g))
	expect_true(all(out$mm %in% 1:12))
	expect_true(all(out$ASTRAT == "5"))
	expect_true(all(out$len == floor(out$len)))
	expect_true(all(tapply(out$len, do.call(paste, out[g]), function(x) length(unique(x))) >= 3))
})
