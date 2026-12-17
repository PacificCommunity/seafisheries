# Hampel filters

ce <- function(CPUE, yr = 2001, mm = 1, lat = -20.5, lon = 170.5) {
	data.frame(f = 1, yr = yr, mm = mm, lat = lat, lon = lon, E = 100, C = 100 * CPUE, CPUE = CPUE)
}

test_that("hampel_CE_batch() caps a high CPUE at the median plus k MAD", {
	x <- c(1, 2, 3, 4, 100)
	df <- ce(x); df$date <- as.Date("2001-01-15")
	out <- hampel_CE_batch(df, year_window = 1, radius_km = 100, k = 3)
	# median 3, deviations 2, 1, 0, 1, 97
	expect_equal(out$mad, rep(1.4826, 5))
	expect_equal(out$newvalue, c(1, 2, 3, 4, 3 + 3 * 1.4826))
	expect_equal(out$n_points, rep(5, 5))
})

test_that("the CE filter only uses neighbours in space, year and month", {
	x <- c(1, 2, 3, 4, 100)
	filtered <- function(d) {
		d$date <- as.Date(sprintf("%d-%02d-15", d$yr, d$mm))
		hampel_CE_batch(d, year_window = 2, radius_km = 100, k = 3)$newvalue[5]
	}
	expect_lt(filtered(ce(x)), 10)
	expect_lt(filtered(ce(x, yr = c(2001, 2001, 2001, 2001, 2003))), 10)
	expect_equal(filtered(ce(x, yr = c(2001, 2001, 2001, 2001, 2004))), 100)
	expect_equal(filtered(ce(x, mm = c(1, 1, 1, 1, 2))), 100)
	expect_equal(filtered(ce(x, lat = c(rep(-20.5, 4), -30.5))), 100)
})

test_that("apply_hampel() adjusts the effort and keeps the catch, per fishery", {
	df <- rbind(ce(c(1, 2, 3, 4, 100)), transform(ce(c(90, 100, 110, 0)), f = 2))
	out <- quietly(apply_hampel(df, "CE", year_window = 1, radius_km = 100, k = 3))
	expect_equal(nrow(out), nrow(df))
	expect_equal(sum(out$C), sum(df$C))
	expect_equal(sum(out$is_adjusted), 1)
	i <- which(out$is_adjusted)
	expect_equal(out$f[i], 1)
	expect_equal(out$C[i] / out$adjusted_E[i], 3 + 3 * 1.4826)
	# low and zero CPUE are never changed
	expect_equal(out$adjusted_E[out$CPUE == 0], 100)
	expect_error(apply_hampel(df, "CE", k = 3), "year_window and radius_km")
})

test_that("hampel_LF_batch() flags high and low mean lengths in a region", {
	d <- as.Date(c("2001-01-15", "2001-02-15", "2001-03-15", "2001-04-15", "2001-05-15"))
	df <- rbind(data.frame(region = 1, date = d, mean_len = c(90, 91, 40, 92, 93)),
				data.frame(region = 2, date = d[1:2], mean_len = c(90, 40)))
	out <- hampel_LF_batch(df, month_window = 6, k = 5)
	expect_equal(out$outlier, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
	expect_equal(out$n_points, c(rep(5, 5), 2, 2))
	# outside the window there are fewer than 3 neighbours
	df$date[3] <- as.Date("2005-01-15")
	expect_false(hampel_LF_batch(df, month_window = 6, k = 5)$outlier[3])
})

test_that("apply_hampel() removes the outlying length samples", {
	s <- function(mm, len) data.frame(f = 1, yr = 2001, mm = mm, lon_from = 170, lon_to = 175,
									  lat_from = -20, lat_to = -15, len = len + c(-1, 0, 1), count = c(1, 2, 1))
	df <- rbind(s(1, 90), s(2, 91), s(3, 40), s(4, 92), s(5, 93))
	out <- quietly(apply_hampel(df, "LF", month_window = 6, k = 5))
	expect_setequal(out$mm, c(1, 2, 4, 5))
	expect_equal(nrow(out), 12)
	expect_error(apply_hampel(df, "LF", k = 5), "month_window")
})

test_that("min_points sets the number of samples needed to test a length", {
	d <- as.Date(c("2001-01-15", "2001-02-15", "2001-03-15"))
	df <- data.frame(region = 1, date = d, mean_len = c(92.8, 92.7, 90.6))
	expect_equal(hampel_LF_batch(df, month_window = 6, k = 7)$outlier, c(FALSE, FALSE, TRUE))
	expect_false(any(hampel_LF_batch(df, month_window = 6, k = 7, min_points = 4)$outlier))

	lf <- data.frame(f = 1, yr = 2001, mm = 1:3, lon_from = 170, lon_to = 175, lat_from = -20, lat_to = -15,
					 len = c(92, 93, 40), count = 1)
	expect_equal(nrow(quietly(apply_hampel(lf, "LF", month_window = 6, k = 5))), 2)
	expect_equal(nrow(quietly(apply_hampel(lf, "LF", month_window = 6, k = 5, min_points = 4))), 3)
})
