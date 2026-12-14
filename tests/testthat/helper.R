# Helpers loaded automatically by testthat before the test files.

# The cleaning steps print removal reports with cat(); run them silently so
# the test output stays readable, and return the value.
quietly <- function(expr) {
	utils::capture.output(res <- expr)
	res
}
