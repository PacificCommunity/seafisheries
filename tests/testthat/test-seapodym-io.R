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
