# Writing and reading SEAPODYM fishery files

test_that("format_EC() output can be read back by read_seapodym_EC()", {
	df <- data.frame(f = c(1, 1, 2), yr = 2000, mm = c(1, 2, 1), dd = 15,
					 gr = "L", lat = c(-10.5, -9.5, 5.5), lon = c(160.5, 161.5, 200.5),
					 res = 1, E = c(100, 200, 50), C = c(5, 0, 2))
	file <- tempfile(fileext = ".txt")
	format_EC(df, file, progress = FALSE)

	lines <- readLines(file)
	expect_equal(lines[1], "2")       # number of fisheries
	expect_equal(lines[2], "2\t1")    # records per fishery
	expect_equal(length(lines), 3 + nrow(df))

	back <- read_seapodym_EC(file)
	expect_equal(nrow(back), nrow(df))
	expect_equal(back$f, c(1L, 1L, 2L))
	expect_equal(back$E, df$E)
	expect_equal(back$C, df$C)
	expect_equal(back$lat, df$lat)
})

test_that("read_seapodym_EC() warns when the header does not match the data", {
	file <- tempfile(fileext = ".txt")
	writeLines(c("1", "5", "f\tyr\tmm\tdd\tgr\tlat\tlon\tres\tE\tC",
				 "1\t2000\t1\t15\tL\t-10.5\t160.5\t1\t100\t5"), file)
	expect_warning(read_seapodym_EC(file), "does not match")
})

test_that("read_seapodym_EC() stops on a missing file", {
	expect_error(read_seapodym_EC(tempfile()), "File not found")
})

test_that("fishery labels are read as numbers", {
	expect_equal(seafisheries:::.fishery_number(c("1", "L1", "O15", 3)), c(1L, 1L, 15L, 3L))
})

test_that("step_reason() matches step names and is empty otherwise", {
	expect_match(seafisheries:::step_reason("remove_duplicates"), "duplicates")
	expect_equal(seafisheries:::step_reason("not a step"), "")
})

test_that("format_LF() output can be read back by read_seapodym_LF()", {
	df <- data.frame(lon_from = c(170, 170, 180), lon_to = c(175, 175, 185), lat_from = -20, lat_to = -15,
					 yr = 2001, qtr = c(1, 2, 1), mm = c(2, 5, 2), f = c(1, 1, 2))
	counts <- data.frame(`50` = c(1, 2, 0), `51` = c(3, 0, 5), check.names = FALSE)
	file <- tempfile(fileext = ".txt"); reg <- tempfile(fileext = ".RDS")
	format_LF(cbind(df, counts), file, reg, length_bins = 50:51, min_len = 50, progress = FALSE)

	back <- read_seapodym_LF(file)
	expect_equal(readLines(file, n = 1), "2\t2\t3")   # regions, fisheries, samples
	expect_equal(back$bins, c(50, 51))
	expect_equal(back$regions$lon_from, c(170, 180))
	expect_equal(sum(back$samples[, c("L50", "L51")]), 11)
	s <- back$samples[back$samples$f == 2, ]
	expect_equal(c(s$reg, s$L50, s$L51), c(2, 0, 5))
	expect_equal(as.data.frame(readRDS(reg))$reg, 1:2)
})

test_that("make_seapodym_grid() and read_parfile_grid() give the same grid", {
	grid <- make_seapodym_grid(c(-59, 5), c(130, 290), 2)
	expect_equal(range(grid$lat_centres), c(-58, 4))
	expect_length(grid$lon_centres, 80)
	expect_error(make_seapodym_grid(c(-59, 5), c(130, 290), 3), "whole number")

	file <- tempfile(fileext = ".xml")
	writeLines(c('<latitudeMin value="-59"/>', '<latitudeMax value="5"/>', '<longitudeMin value="130"/>',
				 '<longitudeMax value="290"/>', '<deltaX value="120"/>'), file)
	expect_equal(read_parfile_grid(file)[c("lat", "lon", "res", "lat_centres")], grid[c("lat", "lon", "res", "lat_centres")])
	expect_error(read_parfile_grid(tempfile()), "not found")
})

test_that("apply_seapodym_mask() keeps the records covering a sea cell", {
	file <- tempfile(); writeLines(c("1 0", "0 0"), file)     # north first: one sea cell, north west
	grid <- make_seapodym_grid(c(0, 4), c(150, 154), 2, file)
	mask <- read_seapodym_mask(grid)
	expect_equal(mask[mask$value > 0, c("lat", "lon")], data.frame(lat = 3, lon = 151), ignore_attr = TRUE)
	df <- data.frame(lat = c(2.5, 0.5, 2.5, 10.5), lon = c(150.5, 150.5, 152.5, 150.5), res = c(1, 1, 5, 1))
	expect_equal(quietly(apply_seapodym_mask(df, mask, grid))$res, c(1, 5))
	writeLines("1 0 0", file)
	expect_error(read_seapodym_mask(grid), "the grid has")
})

test_that("expand_lf_regions() only enlarges the small regions", {
	grid <- make_seapodym_grid(c(-59, 5), c(130, 290), 2)
	df <- data.frame(lon_from = c(171, 170), lon_to = c(172, 175), lat_from = c(-20, -20), lat_to = c(-19, -15))
	out <- expand_lf_regions(df, grid)
	expect_equal(out$lon_from, c(170, 170)); expect_equal(out$lon_to, c(172, 175))
	expect_equal(out$lat_from, c(-21, -20)); expect_equal(out$lat_to, c(-19, -15))
})
