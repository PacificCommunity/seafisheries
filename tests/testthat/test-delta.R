# Delta between raised and operational data

cells <- function(flag = "JP", lat = c(-12.5, -17.5), year = 2001, E, C) {
	data.frame(flag = flag, latCent = lat, lonCent = 172.5, ymd = as.Date(paste0(year, "-01-15")),
			   E = E, C = C)
}

test_that("reconcile_delta() subtracts the excess of some cells from the others", {
	raised <- cells(lat = c(-12.5, -17.5, -22.5), E = c(100, 100, 100), C = c(10, 10, 10))
	opr    <- cells(lat = c(-12.5, -17.5), E = c(40, 120), C = c(4, 10))
	res <- reconcile_delta(raised, opr, vars = c("E", "C"))
	d <- res$cells[order(-res$cells$latCent), ]
	# effort: differences 60, -20, 100; net 140 shared between the positive cells
	expect_equal(d$E, c(60, 0, 100) * 140 / 160)
	# catch: differences 6, 0, 10
	expect_equal(d$C, c(6, 0, 10))
	expect_equal(d$type, c("delta", "none", "delta"))
	expect_equal(d$coverage, c(0.4, 1.2, 0))
	g <- res$groups
	expect_equal(g$operational + g$delta + g$dummy, g$raised)
	expect_equal(g$overshoot, c(0, 0))
})

test_that("reconcile_delta() reports the logbooks above the raised data", {
	res <- reconcile_delta(cells(E = c(50, 10), C = c(5, 1)), cells(E = c(40, 50), C = c(1, 9)),
						   vars = c("E", "C"))
	expect_equal(res$cells$E, c(0, 0))
	expect_equal(res$cells$C, c(0, 0))
	expect_equal(res$groups$overshoot, c(30, 4))
	expect_true(all(res$cells$type == "none"))
})

test_that("reconcile_delta() works per flag and year", {
	raised <- rbind(cells("JP", E = c(10, 10), C = c(1, 1)), cells("TW", E = c(50, 50), C = c(5, 5)))
	opr    <- rbind(cells("JP", E = c(30, 0), C = c(3, 0)), cells("TW", E = c(20, 0), C = c(2, 0)))
	res <- reconcile_delta(raised, opr, vars = c("E", "C"))
	g <- res$groups[res$groups$variable == "E", ]
	expect_equal(g$overshoot[g$flag == "JP"], 10)
	expect_equal(g$delta[g$flag == "TW"], 80)
})

test_that("reconcile_delta() sets aside the cells with little effort", {
	res <- reconcile_delta(cells(E = c(10.5, 60), C = c(5, 6)), cells(E = c(10, 10), C = c(1, 1)),
						   vars = c("E", "C"), thr_E = 1)
	d <- res$cells[order(-res$cells$latCent), ]
	expect_equal(d$type, c("dummy", "delta"))
	g <- res$groups[res$groups$variable == "C", ]
	expect_equal(c(g$dummy, g$delta), c(4, 5))
	expect_error(reconcile_delta(cells(E = 1, C = 1), cells(E = 1, C = 1), vars = "C"), "effort_col")
})

test_that("split_delta() follows the logbooks where they cover enough effort", {
	delta <- cells(E = c(100, 80), C = c(10, 8))
	delta$coverage <- c(0.5, 0.1)
	opr <- rbind(transform(cells(lat = -12.5, E = 30, C = 1), cluster = 1),
				 transform(cells(lat = -12.5, E = 10, C = 4), cluster = 2),
				 transform(cells(lat = -17.5, E = 5, C = 1), cluster = 1))
	raised_f <- transform(cells(E = 1, C = 1), cluster = c(3, 4))[, c("flag", "latCent", "lonCent", "ymd", "cluster")]
	out <- split_delta(delta, opr, raised_f, vars = c("E", "C"))

	mix <- out[out$delta_source == "logbook_mix", ]
	mix <- mix[order(mix$cluster), ]
	expect_equal(mix$cluster, c(1, 2))
	expect_equal(mix$E, c(75, 25))               # effort shares
	expect_equal(mix$C, c(2, 8))                 # catch shares
	low <- out[out$delta_source == "raised_assignment", ]
	expect_equal(low$cluster, 4)
	expect_equal(c(low$E, low$C), c(80, 8))
	expect_equal(colSums(out[, c("E", "C")]), colSums(delta[, c("E", "C")]))
})

test_that("split_delta() uses effort shares without logbook catch, and NA without a fishery", {
	delta <- cells(E = c(100, 80), C = c(10, 8))
	delta$coverage <- c(0.5, 0)
	opr <- rbind(transform(cells(lat = -12.5, E = 30, C = 0), cluster = 1),
				 transform(cells(lat = -12.5, E = 10, C = 0), cluster = 2))
	none <- data.frame(flag = "XX", latCent = 0, lonCent = 0, ymd = as.Date("2001-01-15"), cluster = 1)
	out <- split_delta(delta, opr, none, vars = c("E", "C"))
	expect_equal(out$C[which(out$delta_source == "logbook_mix")], c(7.5, 2.5))
	expect_true(is.na(out$cluster[out$latCent == -17.5]))
	expect_true(is.na(out$delta_source[out$latCent == -17.5]))
})

test_that("reconcile_delta() sets the rounding residue to 0", {
	lat <- seq(-12.5, 7.5, 5)
	x <- 0.1 + 0.2                               # 0.1 + 0.2 - 0.3 is not 0
	expect_gt(x - 0.3, 0)
	raised <- cells(lat = lat, E = rep(100, 5), C = c(x, x, x, x, 0.35))
	opr    <- cells(lat = lat, E = rep(20, 5), C = rep(0.3, 5))
	res <- reconcile_delta(raised, opr, vars = c("E", "C"))$cells
	expect_equal(sum(res$C == 0), 4)
	expect_equal(sum(reconcile_delta(raised, opr, vars = c("E", "C"), tol = 0)$cells$C == 0), 0)

	# no exploding effort after the Hampel filter
	ec <- data.frame(f = 1, yr = 2001, mm = 1, lat = res$latCent, lon = res$lonCent, E = res$E, C = res$C,
					 CPUE = res$C / res$E)
	out <- quietly(apply_hampel(ec, "CE", year_window = 1, radius_km = 5000, k = 7))
	expect_equal(out$adjusted_E, out$E)
})

test_that("reconcile_delta() sets the residue of a flag-year total to 0", {
	# the logbooks exceed the raised data in one cell by what they miss in the others
	raised <- cells(lat = c(-12.5, -17.5, -22.5), E = c(100, 100, 100), C = c(0.4, 0.5, 0.1))
	opr    <- cells(lat = c(-12.5, -17.5, -22.5), E = c(10, 10, 10), C = c(0.3, 0.3, 0.4))
	expect_true(all(reconcile_delta(raised, opr, vars = c("E", "C"))$cells$C == 0))
})

test_that("reconcile_delta() keeps small real catches", {
	res <- reconcile_delta(cells(E = c(100, 100), C = c(1e-4, 10.001)), cells(E = c(10, 10), C = c(0, 10)),
						   vars = c("E", "C"))$cells
	expect_equal(sort(res$C), c(1e-4, 1e-3))
})
