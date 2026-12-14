# Coordinate conversion, grid rounding, distances and regions

test_that("convert_coordinate() reads DDDMM strings with a cardinal", {
	expect_equal(convert_coordinate("4530N"), 45.5)
	expect_equal(convert_coordinate("4530S"), -45.5)
	expect_equal(convert_coordinate("17025E", cardinal = "longitude"), 170 + 25 / 60)
	# West longitudes go to the 0-360 convention
	expect_equal(convert_coordinate("15030.000W", cardinal = "longitude"), 360 - 150.5)
})

test_that("convert_coordinate() reads signed decimal degrees", {
	expect_equal(convert_coordinate("12.5"), 12.5)
	expect_equal(convert_coordinate("-12.5"), -12.5)
	expect_equal(convert_coordinate("-12.5", cardinal = "longitude"), 347.5)
})

test_that("convert_coordinate() returns NA with a reason for bad input", {
	expect_true(is.na(convert_coordinate("")))
	expect_true(is.na(convert_coordinate(NA)))

	res <- convert_coordinate("0865.000S", warnings = FALSE, .return_reason = TRUE)
	expect_true(is.na(res$value))
	expect_equal(res$reason, "minutes_out_of_range")

	res <- convert_coordinate("1.2.3N", warnings = FALSE, .return_reason = TRUE)
	expect_equal(res$reason, "multiple_decimals")

	res <- convert_coordinate("4530E", warnings = FALSE, .return_reason = TRUE)
	expect_equal(res$reason, "wrong_cardinal_for_type")

	expect_warning(convert_coordinate("4530X"), "Unknown cardinal")
})

test_that("convert_coordinates_df() converts both columns and reports failures", {
	df <- data.frame(id = 1:3,
					 latitude = c("4530N", "0865.000S", "1000S"),
					 longitude = c("17025E", "15030.000W", "16000E"))
	out <- suppressWarnings(convert_coordinates_df(df, report = TRUE))

	expect_named(out, c("data", "summary", "failures"), ignore.order = TRUE)
	expect_equal(nrow(out$data), 3)
	expect_equal(out$data$latitude, c(45.5, NA, -10))
	expect_equal(out$data$longitude, c(170 + 25 / 60, 209.5, 160))
	expect_true("0865.000S" %in% out$failures$original)
})

test_that("roundTo.5() maps values to 1 degree cell centres", {
	expect_equal(roundTo.5(c(3.7, 3.2, 3, -1.3, -1.7)), c(3.5, 3.5, 3.5, -1.5, -1.5))
})

test_that("roundTo2.5() maps values to 5 degree cell centres", {
	expect_equal(roundTo2.5(c(3.7, 7.2, -3, -7, 0, 5)), c(2.5, 7.5, -2.5, -7.5, 2.5, 7.5))
	# documented equivalence with floor(x/5)*5 + 2.5
	x <- seq(-60, 60, by = 0.25)
	expect_equal(roundTo2.5(x), floor(x / 5) * 5 + 2.5)
})

test_that("customRound() rounds halves away from zero", {
	expect_equal(customRound(c(2.5, 2.4, -2.5, -2.4, 0.5, 1.5)), c(3, 2, -3, -2, 1, 2))
})

test_that("calculate_distance() gives great circle distances in km", {
	expect_equal(calculate_distance(0, 150, 0, 150), 0)
	# one degree of latitude on a 6371 km sphere
	expect_equal(calculate_distance(0, 150, 1, 150), 6371 * pi / 180)
	# symmetric
	expect_equal(calculate_distance(-10, 160, 5, 200), calculate_distance(5, 200, -10, 160))
})

test_that("region_from_coords() classifies WCPFC, EPO, overlap and outside", {
	lat <- c(0,   0,   -20, 60,  -55)
	lon <- c(150, 250, 220, 250, 220)
	expect_equal(region_from_coords(lat, lon), c("WCPFC", "EPO", "WCPFC", NA, "WCPFC"))
})

test_that("summarise_region() counts and sums per region", {
	df <- data.frame(lat = c(0, 0, 0, 60), lon = c(150, 160, 250, 250), C = c(1, 2, 10, 100))
	out <- summarise_region(df, "lat", "lon", "C")
	out <- out[order(out$region), ]
	expect_equal(out$region, c("EPO", "WCPFC"))
	expect_equal(out$n_records, c(1, 2))
	expect_equal(out$total, c(10, 3))
})

test_that("lat_format() and lon_format() label axes", {
	expect_equal(lat_format(c(-10, 20)), c("10°S", "20°N"))
	expect_equal(lon_format(c(150, 210)), c("150°E", "150°W"))
})
