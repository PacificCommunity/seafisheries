# Assignment of longline records to fisheries

# two well separated fisheries, variables x and y; flags and years for the prior
two_fisheries <- function(n = 200) {
	set.seed(1)
	f <- rep(1:2, each = n / 2)
	data.frame(f = f, x = rnorm(n, c(0, 10)[f]), y = rnorm(n, c(0, 4)[f]),
			   flag = rep(c("JP", "TW"), each = n / 2), ymd = as.Date("2001-01-15"))
}

mock_clusters <- function() {
	p <- mock_fisheries_data(processed = TRUE, years = 2005:2006)
	diag <- NULL
	utils::capture.output(diag <- suppressMessages(suppressWarnings(longlineTypology::runClustering(
		p$records, "sp_hbf_latabs", species = "alb", n_pc = 3, sample_no = 200, kmeans_set = 3,
		max_k = 5, B = 5, verbose = FALSE))))
	list(p = p, diag = diag, k = as.integer(names(diag$kmeans_full)[1]))
}

test_that("assignment_vars() computes fractions and absolute latitude", {
	df <- data.frame(latitude = c(-20.5, 3.5), yft_n = c(1, 0), bet_n = c(1, 0), alb_n = c(2, 0),
					 skj_n = c(1, 0), oth_n = c(3, 0))
	out <- assignment_vars(df, "sp_hbf_latabs")
	expect_equal(out$latAbs, c(20.5, 3.5))
	# skipjack is counted with the other species in the sp token
	expect_equal(unlist(out[1, c("yft_fraction", "bet_fraction", "alb_fraction", "oth_fraction")],
						use.names = FALSE), c(1, 1, 2, 4) / 8)
	# no catch: no composition
	expect_true(all(is.na(out[2, c("yft_fraction", "alb_fraction")])))
})

test_that("fit_assignment() computes the centres and counts", {
	df <- two_fisheries()
	fit <- fit_assignment(df, df$f, vars = c("x", "y"), prior = "global")
	expect_s3_class(fit, "assignment_fit")
	expect_equal(fit$K, 2)
	expect_equal(fit$n, c(100, 100))
	expect_equal(unname(fit$mu[1, 1] * fit$scl[["x"]] + fit$ctr[["x"]]), mean(df$x[df$f == 1]))
	expect_output(print(fit), "2 fisheries, 200 reference records")
	expect_error(fit_assignment(df, df$f[-1], vars = "x"), "one value per row")
})

test_that("assign_records() uses the variables present", {
	df <- two_fisheries()
	fit <- fit_assignment(df, df$f, vars = c("x", "y"), prior = "equal")
	new <- data.frame(x = c(0, 10, NA, NA), y = c(0, 4, 4, NA))
	for (method in c("lda", "centroid")) {
		a <- assign_records(fit, new, method = method)
		expect_equal(a$cluster, c(1, 2, 2, NA))
		expect_equal(a$n_vars, c(2, 2, 1, 0))
	}
	# a missing column counts as missing values
	expect_equal(assign_records(fit, data.frame(y = c(0, 4)))$cluster, c(1, 2))
})

test_that("assign_records() gives the Gaussian posterior probability", {
	df <- two_fisheries()
	fit <- fit_assignment(df, df$f, vars = "x", prior = "equal")
	m <- tapply(df$x, df$f, mean)
	s <- sqrt(sum((df$x - m[df$f])^2) / (nrow(df) - 2))
	d <- dnorm(4.5, m, s)
	a <- assign_records(fit, data.frame(x = 4.5))
	expect_equal(a$cluster, unname(which.max(d)))
	expect_equal(a$prob, max(d) / sum(d))
})

test_that("the tiered prior uses the flag and year, then the flag, then all records", {
	df <- two_fisheries()
	df$f[c(1:10, 101:110)] <- c(rep(2, 10), rep(1, 10))
	df$x <- 0                                    # the variable gives no information
	fit <- fit_assignment(df, df$f, vars = c("x", "y"), prior_min_n = 30)
	new <- data.frame(x = 0, flag = c("JP", "TW", "JP", "XX"),
					  ymd = as.Date(c("2001-05-15", "2001-05-15", "2010-05-15", "2001-05-15")))
	a <- assign_records(fit, new)
	expect_equal(a$cluster[1:3], c(1, 2, 1))
	expect_equal(a$prob[1], 90.5 / 101)          # 90 of 100 records, counts smoothed by 0.5
	expect_equal(a$prior_tier, c("flag x year", "flag x year", "flag", "global"))

	no_tier <- fit_assignment(df, df$f, vars = "y", prior = "global")
	expect_error(assign_records(no_tier, new, prior = "tiered"), "no tiered prior")
})

test_that("check_assignment() measures the accuracy with hidden variables", {
	df <- two_fisheries()
	df$noise <- rnorm(nrow(df))
	df$E <- 1
	fit <- fit_assignment(df, df$f, vars = c("x", "noise"), prior = "equal")
	expect_equal(check_assignment(fit, df, df$f)$accuracy, 1)
	hidden <- check_assignment(fit, df, df$f, hide = "x", weight_col = "E", by = "flag")
	expect_lt(hidden$accuracy, 0.7)
	expect_equal(sum(hidden$confusion), 1, tolerance = 1e-3)
	expect_equal(hidden$by_cluster$weight_share, c(0.5, 0.5))
	expect_setequal(hidden$by_group$flag, c("JP", "TW"))
})

test_that("assign_fisheries() keeps the clusters of complete records and fills the others", {
	m <- mock_clusters(); r <- m$p$records
	out <- assign_fisheries(r, m$diag, k = m$k)
	expect_equal(out$row_id, r$row_id)
	expect_false(anyNA(out$cluster))
	expect_equal(out$source == "assigned", is.na(r$mean_hbf))
	expect_equal(out$prob[out$source == "kmeans"], rep(1, sum(out$source == "kmeans")))

	v  <- assignment_vars(r, m$diag$scenario)
	cl <- apply_clusters(v, m$diag, k = m$k)
	ok <- !is.na(cl)
	expect_equal(as.integer(cl)[ok], out$cluster[ok])
	expect_true(all(attr(cl, "input_check")$ok))
	# same labels as the clustering itself
	lab <- longlineTypology::clusterLabels(m$diag, m$k)
	expect_equal(sum(ok), length(lab))
	expect_equal(as.integer(cl)[ok], as.integer(lab))

	file <- tempfile(fileext = ".RDS"); saveRDS(m$diag, file)
	expect_identical(assign_fisheries(r, file, k = m$k)$cluster, out$cluster)
	expect_error(apply_clusters(v, m$diag, k = 99), "No K = 99")
})

test_that("apply_clusters() merges clusters and warns on other units", {
	m <- mock_clusters()
	v  <- assignment_vars(m$p$records, m$diag$scenario)
	cl <- as.integer(apply_clusters(v, m$diag, k = m$k))
	merged <- apply_clusters(v, m$diag, k = m$k, merge = list("1" = c(1, 2)))
	expect_true(all(merged[cl %in% 1:2] == 1))
	expect_equal(max(merged, na.rm = TRUE), m$k - 1)
	raw <- apply_clusters(v, m$diag, k = m$k, merge = list("1" = c(1, 2)), renumber = FALSE)
	expect_false(2 %in% raw)
	expect_error(apply_clusters(v, m$diag, k = m$k, merge = list("1" = 99)), "not in")

	v$mean_hbf <- v$mean_hbf * 10
	expect_warning(apply_clusters(v, m$diag, k = m$k), "mean_hbf")
})

test_that("check_strata_assignment() sums the records per flag, month and cell", {
	m <- mock_clusters()
	v  <- assignment_vars(m$p$records, m$diag$scenario)
	cl <- apply_clusters(v, m$diag, k = m$k); ok <- !is.na(cl)
	fit <- fit_assignment(v[ok, ], cl[ok], vars = m$diag$pca_select, scenario = m$diag$scenario)
	res <- check_strata_assignment(fit, v[ok, ], cl[ok])
	expect_equal(sum(res$strata$E), sum(v$E[ok]))
	expect_equal(nrow(res$strata), nrow(unique(data.frame(v$flag, v$ymd, roundTo2.5(v$latitude),
														   roundTo2.5(v$longitude))[ok, ])))
	expect_true(all(res$strata$purity > 0 & res$strata$purity <= 1))
	fit$scenario <- NULL
	expect_error(check_strata_assignment(fit, v[ok, ], cl[ok]), "no scenario")
})

test_that("set_fisheries() gives each set the fishery of its record", {
	ids <- data.frame(row_id = c(1, 1, 2), set_uid = c("cap_10", "obs_11", "cap_12"))
	rec <- data.frame(row_id = 1:2, cluster = c(3, 5))
	out <- set_fisheries(ids, rec)
	expect_equal(out$cluster[match(ids$set_uid, out$set_uid)], c(3, 3, 5))
	expect_equal(out$type[match(ids$set_uid, out$set_uid)], c("captain", "observer", "captain"))
	expect_equal(out$set_id[match(ids$set_uid, out$set_uid)], c("10", "11", "12"))

	expect_warning(set_fisheries(ids, rec[1, ]), "1 sets whose record")
	expect_warning(set_fisheries(ids[1:2, ], rec), "1 records have no set")
	expect_error(set_fisheries(ids, rbind(rec, rec)), "duplicated row_id")
	expect_error(set_fisheries(rbind(ids, data.frame(row_id = 2, set_uid = "cap_10")), rec),
				 "more than one fishery")
})
