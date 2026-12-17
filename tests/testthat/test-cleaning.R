# Data quality utilities and cleaning steps

test_that("is_valid() flags NA, NaN and Inf", {
	expect_equal(is_valid(c(1.5, NA, NaN, Inf, -Inf)), c(TRUE, FALSE, FALSE, FALSE, FALSE))
	expect_equal(is_valid(c("a", NA, "b")), c(TRUE, FALSE, TRUE))
})

test_that("report_removal() prints only when records are removed", {
	expect_output(report_removal(42, 1000, "missing coordinates"), "4.2 % of data")
	expect_silent(report_removal(0, 1000, "duplicates"))
})

test_that("missing columns give an error naming the function", {
	df <- data.frame(a = 1)
	expect_error(remove_invalid(df, "b"), "remove_invalid: column\\(s\\) not found in data: b")
	expect_error(treat_hbf(df), "treat_hbf")
})

test_that("remove_invalid() drops rows with invalid required values only", {
	df <- data.frame(E = c(1, NA, 3, Inf), C = c(1, 2, NaN, 4), note = c(NA, "x", "y", "z"))
	out <- quietly(remove_invalid(df, c("E", "C")))
	expect_equal(nrow(out), 1)
	# invalid values in other columns are reported, not removed
	expect_true(is.na(out$note))
})

test_that("remove_dummy_fisheries() drops catch with zero effort", {
	df <- data.frame(yft = c(5, 0, 3, 0), bet = c(0, 0, 0, 2), E = c(10, 0, 0, 0))
	out <- quietly(remove_dummy_fisheries(df, c("yft", "bet"), "E"))
	expect_equal(nrow(out), 2)

	res <- quietly(remove_dummy_fisheries(df, c("yft", "bet"), "E", return_dummy = TRUE))
	expect_named(res, c("data", "dummy"))
	expect_equal(nrow(res$dummy), 2)
	expect_equal(nrow(res$data) + nrow(res$dummy), nrow(df))
})

test_that("remove_zero_fisheries() drops zero catch with zero effort", {
	df <- data.frame(yft = c(5, 0, 0), E = c(10, 0, 5))
	out <- quietly(remove_zero_fisheries(df, "yft", "E"))
	expect_equal(out$E, c(10, 5))
})

test_that("remove_outliers_sd() drops values beyond n_sd", {
	df <- data.frame(E = c(rep(10, 20), 1000))
	out <- quietly(remove_outliers_sd(df, "E", n_sd = 3))
	expect_equal(nrow(out), 20)
	expect_false(1000 %in% out$E)
})

test_that("remove_duplicates() keeps one copy of exact duplicates", {
	df <- data.frame(a = c(1, 1, 2), b = c("x", "x", "x"))
	out <- quietly(remove_duplicates(df))
	expect_equal(nrow(out), 2)
})

test_that("treat_hbf() sets implausible values to NA and flags them", {
	df <- data.frame(hbf = c(20, NA, 0, -3, 60))
	out <- quietly(treat_hbf(df, threshold = 55))
	expect_equal(out$hbf, c(20, NA, NA, NA, NA))
	expect_s3_class(out$hbf_outlier, "factor")
	expect_equal(as.character(out$hbf_outlier),
				 c("valid", "missing", "non_positive", "non_positive", "above_threshold"))
	expect_equal(nrow(out), nrow(df))
})

test_that("treat_school() recodes unknown and missing codes to -1", {
	df <- data.frame(school = c("1", "4", "99", "NULL", NA))
	out <- quietly(treat_school(df))
	expect_equal(out$school, c(1, 4, -1, -1, -1))
})

test_that("trim_vesselname() removes trailing spaces only", {
	df <- data.frame(vessel = c("SEA STAR  ", " OCEAN"))
	out <- trim_vesselname(df, "vessel")
	expect_equal(out$vessel, c("SEA STAR", " OCEAN"))
})

test_that("fill_missing_month() fills invalid months from the quarter", {
	df <- data.frame(mm = c(5, NA, 13, 0), qtr = c(2, 3, 4, 1))
	out <- quietly(fill_missing_month(df))
	expect_equal(out$mm, c(5, 7, 10, 1))

	# creates the month column when it does not exist
	out <- quietly(fill_missing_month(data.frame(qtr = 1:4)))
	expect_equal(out$mm, c(1, 4, 7, 10))
})

test_that("filter_valid_categories() keeps listed values", {
	df <- data.frame(gear = c("L", "S", "X", NA))
	out <- quietly(filter_valid_categories(df, "gear", c("L", "S")))
	expect_equal(out$gear, c("L", "S"))
})

test_that("filter_bounding_box() keeps points inside the box, edges included", {
	df <- data.frame(lat = c(0, 10, 20), lon = c(150, 160, 170))
	out <- quietly(filter_bounding_box(df, "lat", "lon", c(0, 10), c(150, 160)))
	expect_equal(out$lat, c(0, 10))
})

test_that("apply_pacific_mask() keeps the cells of the table", {
	mask <- data.frame(latCent = -20.5, lonCent = c(170.5, 300.5))
	df <- data.frame(lat = -20.5, lon = c(170.5, 171.5, 300.5))
	# 300.5 is in the table but outside lon_range
	expect_equal(quietly(apply_pacific_mask(df, "lat", "lon", mask))$lon, 170.5)
})

test_that("apply_temperature_mask() keeps the records without a temperature", {
	file <- tempfile(fileext = ".RDS")
	saveRDS(data.frame(ymd = as.Date("2001-01-15"), latCent = c(-20.5, -45.5, -50.5), lonCent = 170.5,
					   temperature = c(22, 8, NA)), file)
	df <- data.frame(d = as.Date("2001-01-03"), lat = c(-20.5, -45.5, -50.5, 10.5), lon = 170.5)
	out <- quietly(apply_temperature_mask(df, file, 10, "lat", "lon", "d", return_removed = TRUE))
	expect_equal(out$data$lat, c(-20.5, -50.5, 10.5))
	expect_equal(out$removed$lat, -45.5)
})

test_that("process_catch_data() runs the steps for each gear", {
	df <- data.frame(E = c(10, NA, 0, 0, 10, 10, 10), C = c(1, 1, 1, 0, 2, 2, 3), hbf = c(20, 20, 20, 20, 70, 70, 20),
					 vesselname = c("A", "A", "A", "A", "B", "B  ", "C"), latCent = -20.5,
					 lonCent = c(rep(170.5, 6), 10.5))
	mask <- data.frame(latCent = -20.5, lonCent = 170.5)
	out <- quietly(process_catch_data(df, c("E", "C"), "C", "E", "latCent", "lonCent", mask, gear = "L",
									  vesselname_col = "vesselname", return_dummy = TRUE))
	expect_equal(out$data$vesselname, c("A", "B"))
	expect_equal(out$data$hbf, c(20, NA))
	expect_equal(nrow(out$dummy_fisheries), 1)

	seine <- data.frame(E = 1, C = 1:2, school = c(4, 99), latCent = -20.5, lonCent = 170.5)
	out <- quietly(process_catch_data(seine, "E", "C", "E", "latCent", "lonCent", mask, gear = "S"))
	expect_equal(out$school, c(4, -1))
})

test_that("the compact and table masks give the same result", {
	tab <- expand.grid(ymd = as.Date(c("2001-01-15", "2001-02-15")), latCent = c(-45.5, -20.5), lonCent = c(170.5, 171.5))
	tab$temperature <- c(9.99, 10, 10.04, 9.94, NA, 25, 10.06, -1.2)
	compact <- list(ymd = unique(tab$ymd), lat = unique(tab$latCent), lon = unique(tab$lonCent),
					temperature_x10 = array(as.integer(floor(tab$temperature * 10)), c(2, 2, 2)))
	f1 <- tempfile(); f2 <- tempfile(); saveRDS(tab, f1); saveRDS(compact, f2)
	df <- rbind(tab[, 1:3], data.frame(ymd = as.Date("1950-01-01"), latCent = -20.5, lonCent = 170.5))
	df$ymd <- df$ymd + 3
	for (t in c(10, 9.9, 25.1)) {
		a <- quietly(apply_temperature_mask(df, f1, t, "latCent", "lonCent", "ymd", return_removed = TRUE))
		b <- quietly(apply_temperature_mask(df, f2, t, "latCent", "lonCent", "ymd", return_removed = TRUE))
		expect_identical(a, b)
	}
	expect_equal(nrow(quietly(apply_temperature_mask(df, f2, 10, "latCent", "lonCent", "ymd"))), 6)
	expect_error(apply_temperature_mask(df, f2, 10.05, "latCent", "lonCent", "ymd"), "one decimal")
	saveRDS(list(a = 1), f2)
	expect_error(apply_temperature_mask(df, f2, 10, "latCent", "lonCent", "ymd"), "not a temperature mask")
})
