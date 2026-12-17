#' @import dplyr
#' @importFrom rlang .data := !!
#' @importFrom lubridate month year make_date
#' @importFrom purrr pmap
#' @importFrom tidyr unnest_wider drop_na
NULL

#' Convert Cardinal Coordinates to Decimal Degrees (0-360 longitude range)
#'
#' @description
#' Converts coordinates with cardinal directions (N, S, E, W) to decimal degrees,
#' primarily designed for fisheries databases. For longitudes, uses a 0-360 degree
#' range instead of the -180/180 convention to facilitate calculations.
#'
#' @details
#' The function primarily handles coordinates in DDDMM.MMM format where:
#' \itemize{
#'   \item DDD: degrees
#'   \item MM.MMM: decimal minutes
#' }
#'
#' The conversion process:
#' \enumerate{
#'   \item Validates the input format
#'   \item Separates degrees and minutes
#'   \item Converts to decimal degrees
#'   \item Applies the appropriate sign/transformation based on cardinal direction:
#'   \itemize{
#'     \item N: positive
#'     \item S: negative
#'     \item E: as is
#'     \item W: converted to 0-360 range
#'   }
#' }
#'
#' The function detects and categorizes various failure modes:
#' \itemize{
#'   \item \code{empty_or_null}: NA, NULL, "", or "NULL" input
#'   \item \code{cardinal_only}: Input is just a cardinal direction (e.g., "N")
#'   \item \code{unknown_cardinal}: Ends with letter that's not N, S, E, W
#'   \item \code{multiple_decimals}: More than one decimal point in the string
#'   \item \code{invalid_format}: Contains invalid characters or malformed
#'   \item \code{insufficient_digits}: Not enough digits for DDDMM format
#'   \item \code{minutes_out_of_range}: Minutes >= 60
#'   \item \code{wrong_cardinal_for_type}: E/W for latitude or N/S for longitude
#'   \item \code{latitude_out_of_range}: Result < -90 or > 90
#'   \item \code{longitude_out_of_range}: Result < 0 or > 360
#' }
#'
#' @param coord Character string containing the coordinate (e.g., "12025W", "4530N")
#' @param warnings Logical; if TRUE, prints warnings when conversion fails.
#'   Default is TRUE.
#' @param cardinal Character; one of "latitude" or "longitude". Controls coordinate
#'   validation based on expected cardinal directions and value ranges.
#'   Default is "latitude".
#' @param format Character; one of "auto", "DDDMM", "DDD". Controls how the
#'   coordinate string is parsed. "auto" infers format from string length.
#'   Default is "auto".
#' @param .return_reason Logical; internal parameter used by
#'   \code{\link{convert_coordinates_df}}. If TRUE, returns a list with both the
#'   converted value and the failure reason (if any). Default is FALSE.
#'
#' @return If \code{.return_reason = FALSE} (default): Numeric value in decimal
#'   degrees. For longitude, returns values in 0-360 range. Returns NA if
#'   conversion fails.
#'
#'   If \code{.return_reason = TRUE}: A list with two elements:
#'   \itemize{
#'     \item \code{value}: Numeric value or NA
#'     \item \code{reason}: Character failure reason or NA if successful
#'   }
#'
#' @examples
#' # Latitude examples
#' convert_coordinate("4530N")
#' convert_coordinate("4530.5S")
#'
#' # Longitude examples (note conversion to 0-360 range)
#' convert_coordinate("12025W", cardinal = "longitude")
#' convert_coordinate("12025E", cardinal = "longitude")
#'
#' # With cardinal validation
#' convert_coordinate("4530N", cardinal = "latitude")
#' convert_coordinate("4530E", cardinal = "latitude")
#'
#' # Invalid coordinates return NA
#' convert_coordinate("0865.000S")
#' convert_coordinate(".4.1.000S")
#'
#' # Get failure reason (used internally by convert_coordinates_df)
#' convert_coordinate("0865.000S", .return_reason = TRUE)
#'
#' @seealso \code{\link{convert_coordinates_df}} for batch conversion of
#'   dataframe columns with failure reporting.
#'
#' @family coordinate utilities
#' @export
convert_coordinate <- function(coord, warnings = TRUE, cardinal = "latitude", format = "auto", .return_reason = FALSE) {

	# Helper to return result
	return_result <- function(value, reason = NA_character_) {
		if (.return_reason) {
			return(list(value = value, reason = reason))
		} else {
			return(value)
		}
	}

	# Check args
	if(is.na(coord) || is.null(coord) || coord == "NULL" || coord == "") {
		return(return_result(NA, "empty_or_null"))
	}
	cardinal <- match.arg(cardinal, c("latitude", "longitude"))
	format <- match.arg(format, c("auto", "DDDMM", "DDD"))

	# Handle case where input is just a single cardinal direction
	if(nchar(gsub("\\s+", "", coord)) == 1 && grepl("^[NSEWnsew]$", coord)) {
		if(warnings) warning("Coordinate contains only a cardinal direction: ", coord)
		return(return_result(NA, "cardinal_only"))
	}

	# Clean the input
	coord_clean <- gsub("\\s+$", "", coord)

	# Extract cardinal direction if present
	if(grepl("[a-zA-Z]$", coord_clean)) {
		last_char <- substr(coord_clean, nchar(coord_clean), nchar(coord_clean))
		if(toupper(last_char) %in% c("N", "S", "E", "W")) {
			direction <- toupper(last_char)
			coord_clean <- substr(coord_clean, 1, nchar(coord_clean) - 1)
		} else {
			if(warnings) warning("Unknown cardinal direction: ", last_char, " in coordinate: ", coord)
			return(return_result(NA, "unknown_cardinal"))
		}
	} else {
		direction <- NULL
	}

	# Handle coordinates without cardinal direction
	is_negative <- grepl("^-", coord_clean)
	if(is.null(direction)) {
		if(cardinal == "latitude") {
			direction <- if(is_negative) "S" else "N"
			if(is_negative) {
				coord_clean <- sub("^-", "", coord_clean)
			}
		} else {
			direction <- if(is_negative) "W" else "E"
			if(is_negative) {
				coord_clean <- sub("^-", "", coord_clean)
			}
		}
	}

	# Check for multiple decimal points
	decimal_count <- nchar(coord_clean) - nchar(gsub("\\.", "", coord_clean))
	if(decimal_count > 1) {
		if(warnings) warning("Multiple decimal points in coordinate: ", coord)
		return(return_result(NA, "multiple_decimals"))
	}

	# Ensure coord_clean contains only digits and possibly a decimal point
	if(!grepl("^[0-9]+(\\.[0-9]+)?$", coord_clean)) {
		if(warnings) warning("Invalid coordinate format: ", coord)
		return(return_result(NA, "invalid_format"))
	}

	# Split into integral and decimal parts
	parts <- strsplit(coord_clean, "\\.")[[1]]
	integral_part <- parts[1]
	decimal_part <- if(length(parts) > 1) parts[2] else NULL

	# Determine format if auto
	integral_length <- nchar(integral_part)
	if(format == "auto") {
		if((cardinal == "latitude" && integral_length > 2) ||
		   (cardinal == "longitude" && integral_length > 3)) {
			format <- "DDDMM"
		} else {
			format <- "DDD"
		}
	}

	# Process based on format
	if(format == "DDDMM") {
		integral_length <- nchar(integral_part)
		minute_digits <- 2
		if(integral_length <= minute_digits) {
			if(warnings) warning("Not enough digits for DDDMM format: ", coord)
			return(return_result(NA, "insufficient_digits"))
		}

		minutes <- as.numeric(substr(integral_part, integral_length - minute_digits + 1, integral_length))
		degrees <- as.numeric(substr(integral_part, 1, integral_length - minute_digits))

		if(!is.null(decimal_part)) {
			decimal_minutes <- as.numeric(paste0("0.", decimal_part))
			minutes <- minutes + decimal_minutes
		}

		if(minutes >= 60) {
			if(warnings) warning("Minutes must be less than 60: ", minutes, " in coordinate: ", coord)
			return(return_result(NA, "minutes_out_of_range"))
		}

		decimal_degrees <- degrees + minutes / 60
	} else {
		degrees <- as.numeric(integral_part)
		if(!is.null(decimal_part)) {
			decimal_part_numeric <- as.numeric(paste0("0.", decimal_part))
			decimal_degrees <- degrees + decimal_part_numeric
		} else {
			decimal_degrees <- degrees
		}
	}

	# Apply direction if present
	if(!is.null(direction)) {
		if(cardinal == "latitude" && !(direction %in% c("N", "S"))) {
			if(warnings) warning("Invalid direction for latitude: ", direction)
			return(return_result(NA, "wrong_cardinal_for_type"))
		}
		if(cardinal == "longitude" && !(direction %in% c("E", "W"))) {
			if(warnings) warning("Invalid direction for longitude: ", direction)
			return(return_result(NA, "wrong_cardinal_for_type"))
		}

		if(direction == "S") {
			decimal_degrees <- -decimal_degrees
		} else if(direction == "W") {
			decimal_degrees <- 360 - decimal_degrees
		}
	}

	# Validate result
	if(cardinal == "latitude" && (decimal_degrees < -90 || decimal_degrees > 90)) {
		if(warnings) warning("Latitude out of range: ", decimal_degrees, " from coordinate: ", coord)
		return(return_result(NA, "latitude_out_of_range"))
	}

	if(cardinal == "longitude" && (decimal_degrees < 0 || decimal_degrees > 360)) {
		if(warnings) warning("Longitude out of range: ", decimal_degrees, " from coordinate: ", coord)
		return(return_result(NA, "longitude_out_of_range"))
	}

	return(return_result(decimal_degrees, NA_character_))
}

#' Convert Coordinate Columns in a Dataframe
#'
#' @description
#' Batch converts latitude and longitude columns in a dataframe from various
#' string formats to decimal degrees. Handles multiple input formats and provides
#' optional detailed reporting of conversion failures.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Extracts unique coordinate values to minimize redundant conversions
#'   \item Converts each unique value using \code{\link{convert_coordinate}}
#'   \item Joins converted values back to the original dataframe
#'   \item Optionally compiles a summary of all conversion failures
#' }
#'
#' This is more efficient than row-wise conversion when the dataframe contains

#' repeated coordinate values, which is common in fisheries data aggregated by
#' location.
#'
#' @param df Dataframe containing coordinate columns to convert.
#' @param lat_col Character; name of the latitude column. Default is "latitude".
#' @param lon_col Character; name of the longitude column. Default is "longitude".
#' @param report Logical; if TRUE, returns a list containing the converted
#'   dataframe plus failure summaries. If FALSE, returns only the converted
#'   dataframe. Default is FALSE.
#' @param format Character; one of "auto", "DDDMM", "DDD". Passed to
#'   \code{\link{convert_coordinate}}. Default is "auto".
#'
#' @return If \code{report = FALSE}: The input dataframe with latitude and
#'   longitude columns converted to decimal degrees (numeric). Failed conversions
#'   result in NA values.
#'
#'   If \code{report = TRUE}: A list with three elements:
#'   \describe{
#'     \item{data}{The converted dataframe}
#'     \item{summary}{A dataframe summarizing failures by type and reason:
#'       \itemize{
#'         \item \code{type}: "latitude" or "longitude"
#'         \item \code{reason}: Failure category (see \code{\link{convert_coordinate}})
#'         \item \code{count}: Number of unique coordinates with this failure
#'         \item \code{examples}: Up to 3 example values
#'       }
#'     }
#'     \item{failures}{A dataframe listing all failed conversions:
#'       \itemize{
#'         \item \code{type}: "latitude" or "longitude"
#'         \item \code{original}: The original coordinate string
#'         \item \code{reason}: Failure category
#'       }
#'     }
#'   }
#'
#' @examples
#' # Sample data with various coordinate formats
#' df <- data.frame(
#'   id = 1:5,
#'   latitude = c("4530N", "0865.000S", "2215.500S", ".4.1.000S", ""),
#'   longitude = c("17025E", "15030.000W", "16045E", "18065.000E", "12000W")
#' )
#'
#' # Simple conversion
#' df_converted <- convert_coordinates_df(df)
#'
#' # With failure report
#' result <- convert_coordinates_df(df, report = TRUE)
#' df_converted <- result$data
#' print(result$summary)
#'
#' # Custom column names
#' df2 <- data.frame(lat = "4530N", lon = "17025E")
#' convert_coordinates_df(df2, lat_col = "lat", lon_col = "lon")
#'
#' @seealso \code{\link{convert_coordinate}} for single value conversion and
#'   details on failure categories.
#' @family coordinate utilities
#' @export
convert_coordinates_df <- function(df, lat_col = "latitude", lon_col = "longitude",
								   report = FALSE, format = "auto") {

	# Get unique coordinates
	unique_lats <- unique(df[[lat_col]])
	unique_lons <- unique(df[[lon_col]])

	# Convert latitudes
	lat_results <- lapply(unique_lats, function(x) {
		convert_coordinate(x, warnings = FALSE, cardinal = "latitude",
						   format = format, .return_reason = TRUE)
	})

	converted_lats <- data.frame(
		orig_lat = unique_lats,
		lat_converted = sapply(lat_results, function(x) x$value),
		lat_reason = sapply(lat_results, function(x) x$reason),
		stringsAsFactors = FALSE
	)

	# Convert longitudes
	lon_results <- lapply(unique_lons, function(x) {
		convert_coordinate(x, warnings = FALSE, cardinal = "longitude",
						   format = format, .return_reason = TRUE)
	})

	converted_lons <- data.frame(
		orig_lon = unique_lons,
		lon_converted = sapply(lon_results, function(x) x$value),
		lon_reason = sapply(lon_results, function(x) x$reason),
		stringsAsFactors = FALSE
	)

	# Join back to dataframe
	df_out <- df |>
		left_join(converted_lats, by = stats::setNames("orig_lat", lat_col)) |>
		left_join(converted_lons, by = stats::setNames("orig_lon", lon_col)) |>
		mutate(
			!!lat_col := lat_converted,
			!!lon_col := lon_converted
		) |>
		select(-lat_converted, -lon_converted, -lat_reason, -lon_reason)

	if (!report) {
		return(df_out)
	}

	# Build failure reports
	build_summary <- function(converted_df, reason_col, orig_col, type) {
		failures <- converted_df |>
			filter(!is.na(.data[[reason_col]])) |>
			rename(original = !!orig_col, reason = !!reason_col)

		if (nrow(failures) == 0) {
			return(list(summary = NULL, failures = NULL))
		}

		summary <- failures |>
			group_by(reason) |>
			summarise(
				count = n(),
				examples = paste(head(original, 3), collapse = ", "),
				.groups = "drop"
			) |>
			mutate(type = type) |>
			select(type, reason, count, examples)

		failures <- failures |>
			mutate(type = type) |>
			select(type, original, reason)

		list(summary = summary, failures = failures)
	}

	lat_report <- build_summary(converted_lats, "lat_reason", "orig_lat", "latitude")
	lon_report <- build_summary(converted_lons, "lon_reason", "orig_lon", "longitude")

	summary_combined <- bind_rows(lat_report$summary, lon_report$summary)
	failures_combined <- bind_rows(lat_report$failures, lon_report$failures)

	return(list(
		data = df_out,
		summary = summary_combined,
		failures = failures_combined
	))
}

#' Check if a value is valid (non-missing, finite)
#'
#' Returns TRUE for values that are usable in analysis: not NA, NaN, Inf, or
#' NULL. For non-numeric input, only checks for NA. Designed for use with
#' [dplyr::if_all()] to filter rows where all required columns are valid.
#'
#' @param x A vector of any type.
#'
#' @return A logical vector of the same length as `x`.
#'
#' @examples
#' is_valid(c(1.5, NA, NaN, Inf, -Inf))   # TRUE FALSE FALSE FALSE FALSE
#' is_valid(c("a", NA, "b"))               # TRUE FALSE TRUE
#'
#' # Typical use: filter rows where all required columns are valid
#' # df %>% filter(if_all(all_of(required_cols), is_valid))
#'
#' @family data quality utilities
#' @export

is_valid <- function(x) {
	if (is.numeric(x)) {
		!is.na(x) & !is.nan(x) & is.finite(x) & !is.null(x)
	} else {
		!is.na(x)
	}
}

#' Report the number of records removed in a cleaning step
#'
#' Prints a formatted message to the console describing how many records were
#' removed and what percentage of the total they represent. Prints nothing if
#' `n_removed` is zero.
#'
#' @param n_removed Integer; number of records removed in this step.
#' @param n_total Integer; total number of records before this cleaning step.
#' @param reason Character; short description of why records were removed,
#'   used in the printed message.
#'
#' @return Invisibly returns NULL. Called for its side effect (console output).
#'
#' @examples
#' report_removal(42, 1000, "missing coordinates")
#' # 42  records removed ( missing coordinates ): 4.2 % of data
#'
#' report_removal(0, 1000, "duplicates")
#' # (prints nothing)
#'
#' @family data quality utilities
#' @export

report_removal <- function(n_removed, n_total, reason) {
	if(n_removed > 0) {
		cat(n_removed, " records removed (", reason, "):",
			round(n_removed / n_total * 100, 2), "% of data\n")
	}
}

#' Round coordinate to nearest 0.5-degree grid cell center
#'
#' Maps a decimal degree coordinate to the center of its containing 1x1 degree
#' SEAPODYM grid cell. Grid cells are centered at X.5 (e.g., 0.5, 1.5, -0.5,
#' -1.5), so any value in \[N, N+1) maps to N.5.
#'
#' @param x Numeric value or vector (latitude or longitude in decimal degrees).
#'
#' @return Numeric vector of the same length as `x`, with each value equal to
#'   `floor(x) + 0.5`.
#'
#' @examples
#' roundTo.5(3.7)    # 3.5
#' roundTo.5(3.2)    # 3.5
#' roundTo.5(-1.3)   # -1.5
#' roundTo.5(-1.7)   # -1.5
#'
#' @family coordinate utilities
#' @export

roundTo.5 <- function(x){
	floor(x) + 0.5
}

#' Round coordinate to nearest 5-degree grid cell center
#'
#' Maps a decimal degree coordinate to the center of its containing 5x5 degree
#' SEAPODYM grid cell. Grid cells are centered at X2.5 or X7.5 (e.g., 2.5, 7.5,
#' 12.5, 17.5, -2.5, -7.5), so any value in a given 5-degree band maps to the
#' center of that band.
#'
#' @param x Numeric value or vector (latitude or longitude in decimal degrees).
#'
#' @return Numeric vector of the same length as `x`, with each value equal to
#'   `floor(x/5)*5 + 2.5`.
#'
#' @examples
#' roundTo2.5(3.7)    # 2.5
#' roundTo2.5(7.2)    # 7.5
#' roundTo2.5(-3)     # -2.5
#' roundTo2.5(-7)     # -7.5
#'
#' @family coordinate utilities
#' @export
roundTo2.5 <- function(x){
	rounded <- numeric(length(x))
	for (i in seq_along(x)) {
		if (x[i] %% 10 < 5) {
			rounded[i] <- floor(x[i]/10) * 10 + 2.5
		} else {
			rounded[i] <- floor(x[i]/10) * 10 + 7.5
		}
	}
	return(rounded)
}

#' Round half away from zero
#'
#' Rounds a numeric vector to the nearest whole number, with ties (exact
#' \code{.5} values) rounding away from zero. This differs from base R's
#' \code{\link{round}}, which uses IEC 60609 "round half to even" (banker's
#' rounding) and can round \code{.5} values inconsistently from a naive
#' perspective (e.g. \code{round(0.5) == 0}, \code{round(1.5) == 2}).
#'
#' @param x A numeric vector.
#'
#' @return A numeric vector of the same length as \code{x}, with each element
#'   rounded to the nearest whole number. Ties round away from zero
#'   (\code{2.5} becomes \code{3}, \code{-2.5} becomes \code{-3}).
#'
#' @details
#' Only rounds to whole numbers; there is no \code{digits} argument.
#' Behavior at floating-point representation edges (values that should be
#' exactly \code{.5} but are stored as e.g. \code{.4999999...} due to binary
#' floating-point representation) has not been tested and may not always
#' match the mathematically expected result.
#'
#' @family cleaning steps
#'
#' @examples
#' customRound(2.5)   # 3
#' customRound(2.4)   # 2
#' customRound(-2.5)  # -3
#' customRound(-2.4)  # -2
#'
#' @export
customRound <- function(x) {
	ifelse(x >= 0,
		   ifelse(x - floor(x) >= 0.5, ceiling(x), floor(x)),
		   ifelse(ceiling(x) - x >= 0.5, floor(x), ceiling(x)))
}

#' Check that required columns exist in a dataframe
#'
#' Internal helper. Stops with a message naming the missing column(s) and the
#' calling function, instead of letting downstream code fail with a generic
#' subsetting error.
#'
#' @param df A dataframe.
#' @param cols Character vector of column names expected in `df`.
#' @param fn_name Character; name of the calling function, used in the error
#'   message.
#'
#' @return Invisibly returns NULL if all columns are present; stops otherwise.
#' @keywords internal
.check_cols_exist <- function(df, cols, fn_name) {
	missing_cols <- setdiff(cols, names(df))
	if (length(missing_cols) > 0) {
		stop(fn_name, ": column(s) not found in data: ",
			 paste(missing_cols, collapse = ", "), call. = FALSE)
	}
	invisible(NULL)
}

#' Print per-column invalid-value diagnostics
#'
#' Internal helper. For each column in `cols`, counts values failing
#' [is_valid()] and, if any are found, prints one line with the count and
#' its percentage of `n_total`. Silent for columns with zero invalid values.
#'
#' @param df A dataframe.
#' @param cols Character vector of column names to check.
#' @param n_total Integer; denominator for the percentage (size of df at
#'   the start of the calling function, before any removal).
#' @param header Character; line printed once before the per-column detail,
#'   only if at least one column has invalid values.
#'
#' @return Invisibly returns NULL. Called for its side effect.
#' @keywords internal
.report_col_invalid_counts <- function(df, cols, n_total, header) {
	counts <- sapply(cols, function(col) sum(!is_valid(df[[col]])))
	counts <- counts[counts > 0]
	if (length(counts) > 0) {
		cat(header, "\n", sep = "")
		for (col in names(counts)) {
			n <- counts[[col]]
			cat("  ", col, ": ", n, " (", round(n / n_total * 100, 2), "% of data)\n", sep = "")
		}
	}
	invisible(NULL)
}

#' Remove rows with invalid values in required columns
#'
#' Wraps [is_valid()] over a set of required columns and drops any row where
#' at least one of them is NA, NaN, Inf, or NULL. Prints a per-column
#' breakdown of where the invalid values came from (counts are incidence,
#' not a partition, a row failing two required columns is counted under
#' both), then logs the total removal via [report_removal()]. Also checks
#' every other column still present in `df` for invalid values and warns
#' (without removing anything), plus a total count of rows left with
#' invalid values outside `required_cols`.
#'
#' @param df A dataframe.
#' @param required_cols Character vector of column names that must all be
#'   valid for a row to be kept.
#'
#' @return The filtered dataframe.
#'
#' @examples
#' df <- data.frame(E = c(20, NA, 25), hbf = c(12, 10, NA))
#' remove_invalid(df, required_cols = "E")
#'
#' @family cleaning steps
#' @export
remove_invalid <- function(df, required_cols) {
	.check_cols_exist(df, required_cols, "remove_invalid")
	n0 <- nrow(df)

	.report_col_invalid_counts(df, required_cols, n0,
							   "Invalid values (NA/NaN/Inf) by required column:")

	df_out <- df %>% filter(if_all(all_of(required_cols), is_valid))
	report_removal(n0 - nrow(df_out), n0, "invalid values (NA/NaN/Inf) in required columns")

	other_cols <- setdiff(names(df_out), required_cols)
	if (length(other_cols) > 0) {
		.report_col_invalid_counts(df_out, other_cols, n0,
								   "Invalid values (NA/NaN/Inf) remaining in other columns (not removed):")

		n_rows_bad_other <- df_out %>% filter(!if_all(all_of(other_cols), is_valid)) %>% nrow()
		if (n_rows_bad_other > 0) {
			cat(n_rows_bad_other, " rows remain with invalid values in non-required columns: ",
				round(n_rows_bad_other / n0 * 100, 2), "% of data\n", sep = "")
		}
	}

	df_out
}

#' Remove dummy fisheries (positive catch, zero effort)
#'
#' A row is a dummy fishery if the sum across `catch_cols` is > 0 while
#' `effort_col` is 0. Pass a single column name to replicate checking one
#' species only; pass several to sum across species.
#'
#' @param df A dataframe.
#' @param catch_cols Character vector of one or more catch column names.
#' @param effort_col Character; name of the effort column.
#' @param return_dummy Logical; if TRUE, returns a list with both the
#'   cleaned data and the removed dummy-fishery rows, instead of just the
#'   cleaned data. Default FALSE.
#'
#' @return If `return_dummy = FALSE` (default): the filtered dataframe.
#'   If `return_dummy = TRUE`: a list with elements `data` (filtered
#'   dataframe) and `dummy` (the removed rows).
#'
#' @examples
#' df <- data.frame(vessel = c("A", "A", "B", "C"), E = c(20, 20, 0, 0), alb_n = c(5, 5, 3, 0))
#' remove_dummy_fisheries(df, catch_cols = "alb_n", effort_col = "E")
#'
#' # keep the removed records
#' remove_dummy_fisheries(df, "alb_n", "E", return_dummy = TRUE)$dummy
#'
#' @family cleaning steps
#' @export
remove_dummy_fisheries <- function(df, catch_cols, effort_col, return_dummy = FALSE) {
	.check_cols_exist(df, c(catch_cols, effort_col), "remove_dummy_fisheries")
	n0 <- nrow(df)
	catch_total <- rowSums(as.data.frame(df[, catch_cols, drop = FALSE]), na.rm = TRUE)
	is_dummy <- catch_total > 0 & df[[effort_col]] == 0
	df_out <- df[!is_dummy, ]
	report_removal(sum(is_dummy), n0, "dummy fisheries (catch > 0, effort = 0)")

	if (return_dummy) {
		return(list(data = df_out, dummy = df[is_dummy, ]))
	}
	df_out
}

#' Remove zero fisheries (zero catch and zero effort)
#'
#' @inheritParams remove_dummy_fisheries
#'
#' @return The filtered dataframe.
#'
#' @examples
#' df <- data.frame(vessel = c("A", "A", "B", "C"), E = c(20, 20, 0, 0), alb_n = c(5, 5, 3, 0))
#' remove_zero_fisheries(df, catch_cols = "alb_n", effort_col = "E")
#'
#' @family cleaning steps
#' @export
remove_zero_fisheries <- function(df, catch_cols, effort_col) {
	.check_cols_exist(df, c(catch_cols, effort_col), "remove_zero_fisheries")
	n0 <- nrow(df)
	catch_total <- rowSums(as.data.frame(df[, catch_cols, drop = FALSE]), na.rm = TRUE)
	df_out <- df[!(catch_total == 0 & df[[effort_col]] == 0), ]
	report_removal(n0 - nrow(df_out), n0, "zero fisheries (catch = 0, effort = 0)")
	df_out
}

#' Remove statistical outliers in a numeric column
#'
#' Drops rows more than `n_sd` standard deviations from the column mean.
#'
#' @param df A dataframe.
#' @param col Character; name of the numeric column to check.
#' @param n_sd Numeric; number of standard deviations defining the cutoff.
#'   Default 3.
#'
#' @return The filtered dataframe.
#'
#' @family cleaning steps
#' @export
remove_outliers_sd <- function(df, col, n_sd = 3) {
	.check_cols_exist(df, col, "remove_outliers_sd")
	n0 <- nrow(df)
	m <- mean(df[[col]], na.rm = TRUE)
	s <- sd(df[[col]], na.rm = TRUE)
	df_out <- df %>% filter(abs(.data[[col]] - m) <= n_sd * s)
	report_removal(n0 - nrow(df_out), n0, paste0(col, " outliers (>", n_sd, " SD)"))
	df_out
}

#' Remove exact duplicate rows
#'
#' @param df A dataframe.
#'
#' @return The filtered dataframe.
#'
#' @examples
#' df <- data.frame(vessel = c("A", "A", "B", "C"), E = c(20, 20, 0, 0), alb_n = c(5, 5, 3, 0))
#' remove_duplicates(df)
#'
#' @family cleaning steps
#' @export
remove_duplicates <- function(df) {
	n0 <- nrow(df)
	df_out <- df %>% distinct()
	report_removal(n0 - nrow(df_out), n0, "exact duplicates")
	df_out
}

#' Apply the Pacific Ocean spatial mask
#'
#' Filters to `lat_range`/`lon_range` and semi-joins against `pmask_lookup`
#' (expected to have columns `latCent`, `lonCent`) using whatever grid-center
#' column names are supplied.
#'
#' @param df A dataframe, already containing rounded grid-center coordinates.
#' @param lat_col,lon_col Character; names of the grid-center lat/lon columns
#'   in `df` (e.g. from [roundTo.5()]).
#' @param pmask_lookup A lookup dataframe with columns `latCent`, `lonCent`.
#'
#' @return The filtered dataframe.
#'
#' @examples
#' mask <- readRDS(system.file("extdata/masks/pmask_lookup.RDS", package = "seafisheries"))
#' # the second position is in Australia
#' df <- data.frame(latCent = c(-20.5, -25.5), lonCent = c(170.5, 135.5))
#' apply_pacific_mask(df, "latCent", "lonCent", mask)
#'
#' @family cleaning steps
#' @export
apply_pacific_mask <- function(df, lat_col, lon_col, pmask_lookup) {
	.check_cols_exist(df, c(lat_col, lon_col), "apply_pacific_mask")
	n0 <- nrow(df)
	join_by <- stats::setNames(c("latCent", "lonCent"), c(lat_col, lon_col))
	df_out <- df %>%
		filter(.data[[lat_col]] >= lat_range[1] & .data[[lat_col]] <= lat_range[2],
			   .data[[lon_col]] >= lon_range[1] & .data[[lon_col]] <= lon_range[2]) %>%
		semi_join(pmask_lookup, by = join_by)
	report_removal(n0 - nrow(df_out), n0, "outside Pacific mask")
	df_out
}

#' Apply the temperature mask
#'
#' Anti-joins against a pre-built monthly 1-degree temperature mask, removing
#' only records whose cell/month has a temperature below `min_temp`. Records
#' with no temperature in the mask (outside the mask domain or time span, or
#' NA) are kept and their count is reported. The mask is dated on the 15th of
#' each month, so record dates are collapsed to the 15th before matching.
#'
#' The mask file has one of two formats:
#' \describe{
#'   \item{table}{a data frame with columns `ymd`, `latCent`, `lonCent` and
#'     `temperature` (degrees C).}
#'   \item{compact}{a list with `ymd`, `lat`, `lon` (cell centres) and
#'     `temperature_x10`, an integer array of dimensions date x latitude x
#'     longitude: the temperature in tenths of a degree, rounded down. Rounding
#'     down keeps the comparison with `min_temp` exact when it has at most one
#'     decimal. The mask of the package (`extdata/masks/temp_mask.RDS`) has this
#'     format.}
#' }
#'
#' @param df A dataframe, already containing rounded grid-center coordinates.
#' @param mask_file Character; path to the temperature mask RDS, in one of the
#'   formats described in Details.
#' @param min_temp Numeric; minimum temperature (degrees C) to keep a record.
#'   Default 10. With a compact mask, at most one decimal.
#' @param lat_col,lon_col Character; names of the grid-center lat/lon columns
#'   in `df`.
#' @param date_col Character; name of the date column in `df`.
#' @param return_removed Logical; if TRUE, also return the rows removed for
#'   being below `min_temp`. Default FALSE.
#'
#' @return The filtered dataframe, or if `return_removed = TRUE` a list with
#'   `data` (filtered) and `removed` (rows below `min_temp`).
#'
#' @examples
#' mask_file <- system.file("extdata/masks/temp_mask.RDS", package = "seafisheries")
#' df <- data.frame(ymd = as.Date("2001-07-03"), latCent = c(-20.5, -50.5), lonCent = 190.5)
#' apply_temperature_mask(df, mask_file, min_temp = 10, lat_col = "latCent",
#'   lon_col = "lonCent", date_col = "ymd")
#'
#' @family cleaning steps
#' @export
apply_temperature_mask <- function(df, mask_file, min_temp = 10,
								   lat_col, lon_col, date_col,
								   return_removed = FALSE) {
	.check_cols_exist(df, c(lat_col, lon_col, date_col), "apply_temperature_mask")
	n0 <- nrow(df)
	mask <- readRDS(mask_file)
	month <- as.Date(format(df[[date_col]], "%Y-%m-15"))

	if (is.data.frame(mask)) {
		keys <- data.frame(.row = seq_len(n0), ymd = month, latCent = df[[lat_col]], lonCent = df[[lon_col]])
		hit <- dplyr::inner_join(keys, mask[, c("ymd", "latCent", "lonCent", "temperature")],
								 by = c("ymd", "latCent", "lonCent"), relationship = "many-to-many")
		covered <- keys$.row %in% hit$.row
		cold <- keys$.row %in% hit$.row[which(hit$temperature < min_temp)]
	} else {
		missing <- setdiff(c("ymd", "lat", "lon", "temperature_x10"), names(mask))
		if (length(missing))
			stop("apply_temperature_mask: not a temperature mask, missing: ", paste(missing, collapse = ", "), call. = FALSE)
		if (abs(min_temp * 10 - round(min_temp * 10)) > 1e-8)
			stop("apply_temperature_mask: min_temp can have one decimal at most with this mask", call. = FALSE)
		i <- cbind(match(month, mask$ymd), match(df[[lat_col]], mask$lat), match(df[[lon_col]], mask$lon))
		covered <- stats::complete.cases(i)
		cold <- rep(NA, n0)
		cold[covered] <- mask$temperature_x10[i[covered, , drop = FALSE]] < round(min_temp * 10)
	}
	# no temperature: kept, not cold
	cold <- cold %in% TRUE

	# untested records are kept, but counted so the coverage gap stays visible
	n_untested <- sum(!covered)
	if (n_untested > 0) {
		cat(n_untested, "entries outside temperature mask coverage (",
			as.character(min(mask$ymd)), "to", as.character(max(mask$ymd)),
			") kept untested (", round(n_untested / n0 * 100, 2), "% of data)\n")
	}

	df_out <- df[!cold, , drop = FALSE]
	rownames(df_out) <- NULL
	report_removal(n0 - nrow(df_out), n0,
				   paste0("below ", min_temp, " C in temperature mask"))

	if (return_removed) {
		df_removed <- df[cold, , drop = FALSE]
		rownames(df_removed) <- NULL
		return(list(data = df_out, removed = df_removed))
	}
	df_out
}

#' Flag and clean Hooks Between Floats (HBF) values
#'
#' Longline-specific. Converts HBF values outside the plausible range (
#' non-positive, or above `threshold`) to NA, and adds a factor column
#' `hbf_outlier` recording *why* each row was flagged. Values are not
#' imputed or otherwise corrected: only `hbf_col` is blanked, rows are
#' kept, so other catch/effort fields on the same row stay usable and
#' downstream analyses needing `hbf` handle the missingness explicitly.
#'
#' @param df A dataframe.
#' @param hbf_col Character; name of the HBF column. Default "hbf".
#' @param threshold Numeric; HBF values above this are treated as
#'   implausible and set to NA. Default 55m set empirically:
#'   Check with [plot_hbf_histogram()], faceted by vessel, against new
#'   data periodically, a fixed ceiling can eventually clip a genuinely
#'   new deep-set fleet practice.
#'
#' @return `df` with `hbf_col` values <= 0 or > `threshold` converted to
#'   NA, and a factor column `hbf_outlier` with levels `"valid"`,
#'   `"missing"`, `"non_positive"`, `"above_threshold"`. `"missing"` marks
#'   rows where `hbf_col` was already NA on input -- distinct from
#'   `"valid"`, which means a value was recorded and is plausible.
#'
#' @examples
#' df <- data.frame(hbf = c(12, NA, 0, 28, 150))
#' treat_hbf(df, threshold = 50)
#'
#' @family cleaning steps
#' @export
treat_hbf <- function(df, hbf_col = "hbf", threshold = 55) {
	.check_cols_exist(df, hbf_col, "treat_hbf")

	df <- df %>%
		mutate(hbf_outlier = dplyr::case_when(
			is.na(.data[[hbf_col]])      ~ "missing",
			.data[[hbf_col]] <= 0        ~ "non_positive",
			.data[[hbf_col]] > threshold ~ "above_threshold",
			TRUE                         ~ "valid"
		))
	df[["hbf_outlier"]] <- factor(
		df[["hbf_outlier"]],
		levels = c("valid", "missing", "non_positive", "above_threshold")
	)

	n_nonpos <- sum(df[["hbf_outlier"]] == "non_positive")
	n_above  <- sum(df[["hbf_outlier"]] == "above_threshold")

	df[[hbf_col]] <- ifelse(df[["hbf_outlier"]] %in% c("non_positive", "above_threshold"),
							NA, df[[hbf_col]])

	if (n_nonpos > 0) {
		cat(n_nonpos, " entries with", hbf_col, "<= 0 converted to NA (",
			round(n_nonpos / nrow(df) * 100, 2), "% of data)\n")
	}
	if (n_above > 0) {
		cat(n_above, " entries with", hbf_col, ">", threshold, "converted to NA (",
			round(n_above / nrow(df) * 100, 2), "% of data)\n")
	}

	df
}

#' Recode purse seine school-association codes
#'
#' Purse-seine-specific. Valid school types are `valid_codes` (default: the
#' full `school_type_lookup$school_type_id` set: -1, 0-8
#' Values outside that set, AND missing values (NA/NaN, or non-numeric
#' strings like "NULL" that coerce to NA), are recoded to -1 ("Unknown",
#' per `school_type_lookup`). Logs a breakdown of exactly which original codes
#' (and how many NAs) got recoded, not just an aggregate count.
#'
#' @param df A dataframe.
#' @param school_col Character; name of the school column. Default "school".
#' @param valid_codes Numeric vector of values considered valid. Default
#'   `school_type_lookup$school_type_id`.
#'
#' @return The dataframe with `school_col` recoded to numeric: valid values
#'   unchanged, out-of-set and missing values set to -1.
#'
#' @examples
#' treat_school(data.frame(school = c(1, 4, NA, 99)))
#'
#' @family cleaning steps
#' @export
treat_school <- function(df, school_col = "school", valid_codes = school_type_lookup$school_type_id) {
	.check_cols_exist(df, school_col, "treat_school")

	school_num <- suppressWarnings(as.numeric(df[[school_col]]))
	n_total <- nrow(df)

	is_missing <- is.na(school_num)
	is_out_of_range <- !is_missing & !(school_num %in% valid_codes)

	if (any(is_out_of_range)) {
		out_of_range_counts <- table(school_num[is_out_of_range])
		cat("Out-of-range '", school_col, "' values recoded to -1 (Unknown):\n", sep = "")
		for (val in names(out_of_range_counts)) {
			n <- out_of_range_counts[[val]]
			cat("  ", val, ": ", n, " (", round(n / n_total * 100, 2), "% of data)\n", sep = "")
		}
	}

	n_missing <- sum(is_missing)
	if (n_missing > 0) {
		cat("  NA: ", n_missing, " (", round(n_missing / n_total * 100, 2),
			"% of data) recoded to -1 (Unknown)\n", sep = "")
	}

	school_num[is_out_of_range | is_missing] <- -1
	df[[school_col]] <- school_num

	df
}

#' Trim trailing whitespace from a vessel name column
#'
#' Removes no rows -- exists mainly so it can be called conditionally inside
#' [process_catch_data()] when a vessel name column is present.
#'
#' @param df A dataframe.
#' @param vesselname_col Character; name of the vessel name column.
#'
#' @return The dataframe with `vesselname_col` right-trimmed.
#'
#' @examples
#' df <- data.frame(vessel = c("STAR", "STAR  "))
#' trim_vesselname(df, "vessel")$vessel
#'
#' @family cleaning steps
#' @export
trim_vesselname <- function(df, vesselname_col) {
	.check_cols_exist(df, vesselname_col, "trim_vesselname")
	df %>% mutate(!!vesselname_col := stringr::str_trim(.data[[vesselname_col]], side = "right"))
}

#' Process raw catch/effort fisheries data into cleaned form
#'
#' Runs [remove_invalid()], an optional gear-specific step,
#' [remove_dummy_fisheries()], [remove_zero_fisheries()],
#' an optional vessel-name trim, [remove_duplicates()], and [apply_pacific_mask()] in sequence. Each step
#' prints its own removal report as it runs.
#'
#' Assumes `df` has already been renamed to standard column names, had
#' coordinates converted via [convert_coordinates_df()], and had grid centers
#' computed via [roundTo.5()].
#'
#' Gear-specific step: `gear = "L"` (longline) runs [treat_hbf()];
#' `gear = "S"` (purse seine) runs [treat_school()]. Leave `gear = NULL`
#' (the default) for gears such as pole-and-line that have neither field --
#' the step is skipped entirely rather than forcing a choice. This step runs
#' immediately after [remove_invalid()] and before the catch/effort filters,
#' since the purse-seine ordering hasn't been validated against a real
#' pipeline yet -- flag if that placement turns out to be wrong for your data.
#'
#' Vessel-name trimming runs only if `vesselname_col` is supplied (not all
#' gears have this field, e.g. purse seine per your data), and always runs
#' before [remove_duplicates()] -- trimming after dedup would miss duplicate
#' rows that differ only by trailing whitespace on the vessel name.
#'
#' `catch_cols` is summed across all columns supplied when checking for
#' dummy/zero fisheries, so pass whichever species/catch columns are present
#' and relevant for your gear -- e.g. `_n` (count) columns for longline where
#' available, `_w` (weight) columns for purse seine where `_n` isn't present.
#'
#' @param df A dataframe, pre-renamed and coordinate-converted.
#' @param required_cols Character vector of columns checked for validity.
#' @param catch_cols Character vector of one or more catch column names,
#'   summed when checking dummy/zero fisheries.
#' @param effort_col Character; name of the effort column.
#' @param lat_col,lon_col Character; names of the grid-center lat/lon columns.
#' @param pmask_lookup A lookup dataframe with columns `latCent`, `lonCent`.
#' @param gear Character or NULL; "L" for longline, "S" for purse seine, or
#'   NULL (default) to skip the gear-specific step entirely.
#' @param hbf_col Character; HBF column name, used when `gear = "L"`.
#'   Default "hbf".
#' @param hbf_threshold Numeric; HBF outlier threshold, used when
#'   `gear = "L"`. Default 50.
#' @param school_col Character; school column name, used when `gear = "S"`.
#'   Default "school".
#' @param vesselname_col Character or NULL; name of the vessel name column,
#'   trimmed before duplicate removal if supplied. Default NULL (skipped).
#' @param return_dummy Logical; if TRUE, returns a list with both the
#'   cleaned data and the removed dummy-fishery rows, instead of just the
#'   cleaned data. Default FALSE.
#'
#' @return If `return_dummy = FALSE` (default): the cleaned dataframe.
#'   If `return_dummy = TRUE`: a list with elements `data` (cleaned
#'   dataframe) and `dummy_fisheries` (the removed dummy-fishery rows).
#'
#' @examples
#' mock <- mock_fisheries_data(years = 2005)
#' obs <- mock$EC_LL_obs
#' df <- data.frame(vesselname = obs$vessel_name, ymd = obs$set_date, latitude = obs$set_start_lat,
#'   longitude = obs$set_start_lon, E = obs$hook_set / 100, hbf = obs$hk_bt_flt,
#'   alb_n = obs$alb_n)
#' df <- convert_coordinates_df(df)
#' df$latCent <- roundTo.5(df$latitude)
#' df$lonCent <- roundTo.5(df$longitude)
#' mask <- readRDS(system.file("extdata/masks/pmask_lookup.RDS", package = "seafisheries"))
#'
#' clean <- process_catch_data(df, required_cols = c("ymd", "latitude", "longitude", "E"),
#'   catch_cols = "alb_n", effort_col = "E", lat_col = "latCent",
#'   lon_col = "lonCent", pmask_lookup = mask, gear = "L",
#'   vesselname_col = "vesselname")
#' c(before = nrow(df), after = nrow(clean))
#'
#' @family cleaning steps
#' @export
process_catch_data <- function(df, required_cols, catch_cols, effort_col,
							   lat_col, lon_col, pmask_lookup,
							   gear = NULL,
							   hbf_col = "hbf", hbf_threshold = 50,
							   school_col = "school",
							   vesselname_col = NULL,
							   return_dummy = FALSE) {

	if (!is.null(gear)) {
		gear <- match.arg(gear, c("L", "S", "P", "O", "T", "G", "H", "K", "R"))
	}

	df <- remove_invalid(df, required_cols)

	if (!is.null(gear) && gear == "L") {
		df <- treat_hbf(df, hbf_col = hbf_col, threshold = hbf_threshold)
	} else if (!is.null(gear) && gear == "S") {
		df <- treat_school(df, school_col = school_col)
	}

	dummy_res <- remove_dummy_fisheries(df, catch_cols, effort_col, return_dummy = TRUE)
	df <- dummy_res$data
	dummy_fisheries <- dummy_res$dummy

	df <- remove_zero_fisheries(df, catch_cols, effort_col)

	if (!is.null(vesselname_col)) {
		df <- trim_vesselname(df, vesselname_col)
	}

	df <- remove_duplicates(df)
	df <- apply_pacific_mask(df, lat_col, lon_col, pmask_lookup)

	if (return_dummy) {
		return(list(data = df, dummy_fisheries = dummy_fisheries))
	}
	df
}

#' Fill in missing or invalid month values from quarter
#'
#' Derives month from quarter (Q1->1, Q2->4, Q3->7, Q4->10). If `mm_col`
#' doesn't exist in `df` at all, it is created entirely from `qtr_col`. If it
#' exists, only missing/invalid entries (NA, or outside 1-12) are filled.
#'
#' @param df A dataframe.
#' @param mm_col Character; name of the month column (created if absent).
#'   Default "mm".
#' @param qtr_col Character; name of the quarter column (1-4). Default "qtr".
#'
#' @return `df` with `mm_col` present and filled from `qtr_col` wherever
#'   missing or invalid.
#'
#' @family cleaning steps
#' @export
fill_missing_month <- function(df, mm_col = "mm", qtr_col = "qtr") {
	.check_cols_exist(df, qtr_col, "fill_missing_month")

	qtr_to_month <- function(q) {
		dplyr::case_when(
			q == 1 ~ 1, q == 2 ~ 4, q == 3 ~ 7, q == 4 ~ 10,
			TRUE ~ NA_real_
		)
	}

	if (!mm_col %in% names(df)) {
		df[[mm_col]] <- qtr_to_month(df[[qtr_col]])
		cat("Column '", mm_col, "' created entirely from '", qtr_col, "'\n", sep = "")
		return(df)
	}

	is_invalid <- is.na(df[[mm_col]]) | !(df[[mm_col]] %in% 1:12)
	n_invalid <- sum(is_invalid)

	df[[mm_col]][is_invalid] <- qtr_to_month(df[[qtr_col]][is_invalid])

	if (n_invalid > 0) {
		cat(n_invalid, " entries with missing/invalid '", mm_col, "' filled from '", qtr_col, "' (",
			round(n_invalid / nrow(df) * 100, 2), "% of data)\n", sep = "")
	}

	df
}

#' Remove rows with invalid categorical values in a column
#'
#' Generic category-validity filter -- e.g. for strata codes, school types,
#' or gear codes where only a known set of values is meaningful. Note this
#' also drops NA values in `col`, since `NA %in% valid_values` is FALSE.
#'
#' @param df A dataframe.
#' @param col Character; name of the column to check.
#' @param valid_values Vector of allowed values.
#'
#' @return The filtered dataframe.
#'
#' @examples
#' df <- data.frame(len = c(90, 85, 92), len_code = c("UF", "XX", NA))
#' filter_valid_categories(df, "len_code", "UF")
#'
#' @family cleaning steps
#' @export
filter_valid_categories <- function(df, col, valid_values) {
	.check_cols_exist(df, col, "filter_valid_categories")
	n0 <- nrow(df)
	df_out <- df %>% filter(.data[[col]] %in% valid_values)
	report_removal(n0 - nrow(df_out), n0, paste0("invalid ", col, " values"))
	df_out
}

#' Compute grid-cell center coordinates from a strata lookup table
#'
#' Adds a lon/lat offset to raw coordinates based on a strata code, using a
#' lookup table supplied by the caller. Offsets are data-source-specific
#' (e.g. resolution encoded in a stratification column) -- build the lookup
#' table in the calling document, not in the package.
#'
#' @param df A dataframe.
#' @param strat_col Character; name of the strata code column (e.g.
#'   "ASTRAT"). Must exist with the same name in both `df` and `lookup`.
#' @param lookup A dataframe with a column matching `strat_col`, plus
#'   `lon_offset` and `lat_offset`.
#' @param lon_col,lat_col Character; names of the raw longitude/latitude
#'   columns in `df` to offset.
#'
#' @return `df` with new columns `lonCent`/`latCent`. Rows whose `strat_col`
#'   value has no match in `lookup` get NA grid centers -- run
#'   `filter_valid_categories()` against the same set of values beforehand
#'   if that's not what you want.
#'
#' @family cleaning steps
#' @export
compute_grid_center <- function(df, strat_col, lookup, lon_col, lat_col) {
	.check_cols_exist(df, c(strat_col, lon_col, lat_col), "compute_grid_center")
	.check_cols_exist(lookup, c(strat_col, "lon_offset", "lat_offset"), "compute_grid_center")

	df_out <- df %>%
		left_join(lookup, by = strat_col) %>%
		mutate(
			lonCent = .data[[lon_col]] + lon_offset,
			latCent = .data[[lat_col]] + lat_offset
		) %>%
		select(-lon_offset, -lat_offset)

	n_unmatched <- sum(is.na(df_out$lonCent) | is.na(df_out$latCent))
	if (n_unmatched > 0) {
		cat(n_unmatched, " rows had no matching '", strat_col, "' in the lookup table (",
			round(n_unmatched / nrow(df_out) * 100, 2), "% of data)\n", sep = "")
	}

	df_out
}

#' Filter to a latitude/longitude bounding box
#'
#' Unlike `apply_pacific_mask()`, this does not semi-join against a grid
#' lookup table -- use it when data resolution doesn't match
#' `pmask_lookup`'s 1x1 grid (e.g. aggregated length-frequency data at 5x5
#' or coarser strata). No default range is provided (unlike
#' `apply_pacific_mask()`, which hardcodes the package's `lat_range`/
#' `lon_range`) to avoid a self-referential default -- pass the package
#' constants explicitly if you want the same bounds.
#'
#' @param df A dataframe.
#' @param lat_col,lon_col Character; names of latitude/longitude columns.
#' @param lat_range,lon_range Numeric vectors of length 2.
#'
#' @return The filtered dataframe.
#'
#' @examples
#' df <- data.frame(lat = c(-20, 10), lon = c(170, 200))
#' filter_bounding_box(df, "lat", "lon", lat_range = c(-50, 0), lon_range = c(130, 290))
#'
#' @family cleaning steps
#' @export
filter_bounding_box <- function(df, lat_col, lon_col, lat_range, lon_range) {
	.check_cols_exist(df, c(lat_col, lon_col), "filter_bounding_box")
	n0 <- nrow(df)
	df_out <- df %>%
		filter(.data[[lat_col]] >= lat_range[1] & .data[[lat_col]] <= lat_range[2],
			   .data[[lon_col]] >= lon_range[1] & .data[[lon_col]] <= lon_range[2])
	report_removal(n0 - nrow(df_out), n0, "outside bounding box")
	df_out
}

#' Remove length-frequency samples with insufficient bin diversity
#'
#' Drops groups (one row per group = one sample) that have fewer than
#' `min_bins` distinct length values, or where every row in the group has
#' the same frequency/count value (uninformative sample).
#'
#' @param df A dataframe.
#' @param group_cols Character vector of columns identifying a sample.
#' @param len_col Character; name of the length column. Default "len".
#' @param freq_col Character; name of the frequency/count column. Default
#'   "count".
#' @param min_bins Integer; minimum distinct length bins required. Default 3.
#'
#' @return The filtered dataframe.
#'
#' @family cleaning steps
#' @export
remove_sparse_lf_samples <- function(df, group_cols, len_col = "len", freq_col = "count", min_bins = 3) {
	.check_cols_exist(df, c(group_cols, len_col, freq_col), "remove_sparse_lf_samples")
	n0 <- nrow(df)

	df_out <- df %>%
		group_by(across(all_of(group_cols))) %>%
		filter(n_distinct(.data[[len_col]]) >= min_bins,
			   n_distinct(.data[[freq_col]]) > 1) %>%
		ungroup()

	report_removal(n0 - nrow(df_out), n0,
				   paste0("samples with <", min_bins, " length bins or a single frequency value"))
	df_out
}

#' Floor fractional length values and merge resulting duplicate bins
#'
#' Some source length values are non-integer (sub-cm sampling), which breaks
#' `bin_to_1cm()`'s assumption of integer bin edges. Floors `len_col` to the
#' nearest cm, then collapses rows that become identical on
#' `c(group_cols, len_col)` by summing `freq_col`.
#'
#' @param df A dataframe.
#' @param group_cols Character vector of columns identifying a sample.
#' @param len_col Character; name of the length column. Default "len".
#' @param freq_col Character; name of the frequency/count column. Default
#'   "count".
#'
#' @return The dataframe with `len_col` floored and duplicate
#'   `c(group_cols, len_col)` rows merged.
#'
#' @family cleaning steps
#' @export
floor_lf_lengths <- function(df, group_cols, len_col = "len", freq_col = "count") {
	.check_cols_exist(df, c(group_cols, len_col, freq_col), "floor_lf_lengths")

	is_frac <- df[[len_col]] != floor(df[[len_col]])
	n_frac <- sum(is_frac, na.rm = TRUE)

	if (n_frac > 0) {
		cat(n_frac, " entries with non-integer '", len_col, "' floored (",
			round(n_frac / nrow(df) * 100, 2), "% of data)\n", sep = "")
		df[[len_col]] <- floor(df[[len_col]])
	}

	key_cols <- c(group_cols, len_col)
	is_dup <- duplicated(df[key_cols]) | duplicated(df[key_cols], fromLast = TRUE)

	if (!any(is_dup)) return(df)

	df_merged <- df[is_dup, ] %>%
		group_by(across(all_of(key_cols))) %>%
		summarise(across(-all_of(freq_col), dplyr::first),
				  !!freq_col := sum(.data[[freq_col]], na.rm = TRUE),
				  .groups = "drop") %>%
		select(all_of(names(df)))

	dplyr::bind_rows(df[!is_dup, ], df_merged)
}

#' Disaggregate length-frequency bins to 1cm resolution
#'
#' Expands each row with bin size `LSTRAT > 1` into `LSTRAT` separate 1cm
#' bins, splitting `count` proportionally across them. Rewritten from the
#' original dplyr `uncount()` + grouped `row_number()` version to plain base
#' R row-replication (`rep()`/`sequence()`), which avoids a grouped mutate
#' over every expanded row and should be noticeably faster on large data.
#' Behavior should match the original except that it no longer overwrites
#' any pre-existing `id` column -- the original's `mutate(id = row_number())`
#' would have clobbered a real trip ID with a meaningless row counter if one
#' was already present in the data.
#'
#' @param df A dataframe with columns `len`, `count`, `LSTRAT`. `LSTRAT` is
#'   assumed to be a positive integer with no NAs -- filter/impute upstream
#'   if that's not guaranteed.
#'
#' @return The disaggregated dataframe (base data.frame), `LSTRAT` reset to
#'   1 throughout.
#'
#' @examples
#' bin_to_1cm(data.frame(len = c(90, 92), count = c(4, 6), LSTRAT = 2))
#'
#' @family cleaning steps
#' @export
bin_to_1cm <- function(df) {
	.check_cols_exist(df, c("len", "count", "LSTRAT"), "bin_to_1cm")

	rep_counts <- df$LSTRAT
	offsets <- sequence(rep_counts) - 1

	df_out <- df[rep(seq_len(nrow(df)), rep_counts), ]
	df_out$len <- df_out$len + offsets
	df_out$count <- df_out$count / rep(rep_counts, rep_counts)
	df_out$LSTRAT <- 1
	rownames(df_out) <- NULL

	df_out
}

#' Process raw length-frequency data into cleaned form
#'
#' Runs `fill_missing_month()`, `remove_invalid()`,
#' `filter_valid_categories()`, `compute_grid_center()`,
#' `filter_bounding_box()`, and `remove_sparse_lf_samples()` in sequence.
#' Bin disaggregation (`bin_to_1cm()`) is NOT included -- it's a distinct
#' downstream step, not a cleaning step, call it separately on the result.
#' No gear branching, unlike `process_catch_data()` -- gear isn't relevant
#' to this cleaning pipeline.
#'
#' @param df A dataframe, pre-renamed to standard column names.
#' @param required_cols Character vector of columns checked for validity by
#'   `remove_invalid()` (e.g. length and raw coordinate columns).
#' @param mm_col,qtr_col Character; month/quarter columns, passed to
#'   `fill_missing_month()`.
#' @param strat_col Character; strata code column, passed to
#'   `filter_valid_categories()` and `compute_grid_center()`.
#' @param valid_strat Vector of allowed strata codes.
#' @param strat_lookup A dataframe mapping `strat_col` to `lon_offset`/
#'   `lat_offset`, passed to `compute_grid_center()`.
#' @param lon_col,lat_col Character; raw coordinate columns.
#' @param lat_range,lon_range Numeric vectors of length 2 bounding the
#'   region of interest, passed to `filter_bounding_box()`.
#' @param group_cols Character vector of columns identifying one LF sample,
#'   passed to `remove_sparse_lf_samples()`.
#' @param len_col,freq_col Character; length/frequency columns.
#' @param min_bins Integer; minimum distinct length bins per sample.
#'   Default 3.
#'
#' @return The cleaned dataframe.
#'
#' @examples
#' mock <- mock_fisheries_data(years = 2005)
#' lf <- subset(mock$LF_agg, SP_ID == "ALB" & GR == "L",
#'   c(YR, QTR, MON, FLAG_ID, ASTRAT, LAT_SHORT, LON_SHORT, LEN, FREQ))
#' names(lf) <- c("yr", "qtr", "mm", "flag", "ASTRAT", "latitude", "longitude", "len", "count")
#' lf <- convert_coordinates_df(lf)
#'
#' # offset from the corner to the centre of the cell
#' strata <- data.frame(ASTRAT = "5", lon_offset = 2.5, lat_offset = 2.5)
#' clean <- process_lf_data(lf, required_cols = c("latitude", "longitude", "len"),
#'   strat_col = "ASTRAT", valid_strat = "5", strat_lookup = strata,
#'   lon_col = "longitude", lat_col = "latitude",
#'   lat_range = lat_range, lon_range = lon_range,
#'   group_cols = c("yr", "qtr", "flag", "latCent", "lonCent"))
#' head(clean, 3)
#'
#' @family cleaning steps
#' @export
process_lf_data <- function(df, required_cols, mm_col = "mm", qtr_col = "qtr",
							strat_col, valid_strat, strat_lookup,
							lon_col, lat_col, lat_range, lon_range,
							group_cols, len_col = "len", freq_col = "count", min_bins = 3) {

	df <- fill_missing_month(df, mm_col = mm_col, qtr_col = qtr_col)
	df <- remove_invalid(df, required_cols)
	df <- filter_valid_categories(df, strat_col, valid_strat)
	df <- compute_grid_center(df, strat_col, strat_lookup, lon_col = lon_col, lat_col = lat_col)
	df <- filter_bounding_box(df, lat_col = "latCent", lon_col = "lonCent",
							  lat_range = lat_range, lon_range = lon_range)
	df <- floor_lf_lengths(df, group_cols, len_col = len_col, freq_col = freq_col)
	df <- remove_sparse_lf_samples(df, group_cols, len_col = len_col, freq_col = freq_col, min_bins = min_bins)
	df
}

#' Convert length-frequency school-type letter codes to numeric
#'
#' Translates the letter-coded school associations used in raised
#' length-frequency data (F, L, U, M, A, O -- per source description: F =
#' Drifting or Anchored FAD, L = Log, U = Unassociated, M = Marine mammal
#' (EPO), A = Associated, O = Other) to the numeric scheme in
#' `school_type_lookup`. LF data doesn't distinguish the finer categories
#' the numeric scheme allows for F (4 or 5, drifting vs anchored) or U (1
#' or 2, unassociated vs feeding on baitfish), so this collapses each to a
#' single fixed value (F->4, U->1) by convention.
#'
#' Values not present in `lookup` become NA in `output_col`, rather than
#' being guessed at. Run `treat_school()` on the result afterward -- it
#' applies the valid-code/unknown-recode logic and will treat those NAs as
#' missing, not as unknown.
#'
#' @param df A dataframe.
#' @param school_col Character; name of the raw letter-coded school column.
#'   Default "school_LF".
#' @param output_col Character; name of the new numeric column to create.
#'   Default "school". The original `school_col` is left untouched for
#'   traceability.
#' @param lookup Named character vector mapping letter codes to numeric
#'   codes. Default: F->4, L->3, U->1, M->6, A->7, O->8.
#'
#' @return `df` with a new column `output_col` holding the numeric codes.
#'
#' @family cleaning steps
#' @export
convert_school_letters <- function(df, school_col = "school_LF", output_col = "school",
								   lookup = c("F" = 4, "L" = 3, "U" = 1, "M" = 6, "A" = 7, "O" = 8)) {
	.check_cols_exist(df, school_col, "convert_school_letters")

	raw_vals <- as.character(df[[school_col]])
	recoded <- unname(lookup[raw_vals])

	n_unmapped <- sum(!raw_vals %in% names(lookup) & !is.na(raw_vals))
	if (n_unmapped > 0) {
		cat(n_unmapped, " entries with '", school_col, "' values not in the lookup, set to NA in '",
			output_col, "' (", round(n_unmapped / nrow(df) * 100, 2), "% of data)\n", sep = "")
	}

	df[[output_col]] <- recoded
	df
}

#' School type identifiers reference table
#'
#' Reference table for purse-seine school-association codes (Reference
#' Table 2). Used as the default `valid_codes` for treat_school() -- note
#' this is NOT a contiguous numeric range (it includes -1)
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{school_type_id}{Numeric school type code.}
#'   \item{description}{Description of the school type.}
#' }
#' @export
school_type_lookup <- data.frame(
	school_type_id = c(0, 1, 2, 3, 4, 5, 6, 7, 8, -1),
	description = c(
		"No school type (only searching activity)",
		"Unassociated/free school",
		"Feeding on baitfish",
		"Drifting log, debris or dead animal",
		"Drifting raft, FAD or payao",
		"Anchored raft, FAD or payao",
		"Live whale",
		"Live whale shark",
		"Other",
		"Unknown"
	),
	stringsAsFactors = FALSE
)

#' Convert length measurements to Upper Jaw to Caudal Fork (UF)
#'
#' Converts lengths measured in another way to UF, with the allometric
#' conversion `UF = a * len^b`, rounded to the nearest cm. The coefficients
#' depend on the species. The default ones are those of **yellowfin**
#' (Macdonald et al. 2020, WCPFC-SC16-ST-IP-06, Table A2): give `conv` for any
#' other species.
#'
#' Codes that are not in `conv` are left as they are. Run
#' [infer_len_code_from_trip()] before to recover missing codes, and
#' [filter_valid_categories()] after to remove the lengths that are still not UF.
#'
#' @param df A dataframe.
#' @param len_col Character; name of the length column. Default "len".
#' @param code_col Character; name of the length-code column. Default "len_code".
#' @param conv Named list of coefficients, one element per code to convert, each
#'   a vector `c(a = , b = )`. Default: yellowfin, for the codes SD, US (same as
#'   SD) and PS. An empty list converts nothing.
#'
#' @return `df` with the converted lengths in `len_col`, and "UF" in `code_col`
#'   for these rows.
#'
#' @examples
#' df <- data.frame(len = c(100, 80, 60), len_code = c("UF", "SD", "XX"))
#' standardize_length_code(df)
#'
#' # other coefficients (made up)
#' standardize_length_code(df, conv = list(SD = c(a = 1.2, b = 1)))
#'
#' @family cleaning steps
#' @export
standardize_length_code <- function(df, len_col = "len", code_col = "len_code",
									conv = list(SD = c(a = 3.951, b = 0.8369),
												US = c(a = 3.951, b = 0.8369),
												PS = c(a = 11.385, b = 0.6619))) {
	.check_cols_exist(df, c(len_col, code_col), "standardize_length_code")
	ok <- vapply(conv, function(x) all(c("a", "b") %in% names(x)), logical(1))
	if (length(conv) && (is.null(names(conv)) || any(names(conv) == "") || !all(ok)))
		stop("standardize_length_code: conv must be a named list of c(a = , b = )", call. = FALSE)

	n_conv <- integer(0)
	for (code in names(conv)) {
		i <- which(df[[code_col]] == code)
		df[[len_col]][i] <- customRound(conv[[code]][["a"]] * as.numeric(df[[len_col]][i])^conv[[code]][["b"]])
		df[[code_col]][i] <- "UF"
		n_conv[code] <- length(i)
	}
	if (sum(n_conv) > 0) {
		cat(sum(n_conv), " lengths converted to UF (",
			paste(names(n_conv), n_conv, sep = ": ", collapse = ", "), "): ",
			round(sum(n_conv) / nrow(df) * 100, 2), "% of data\n", sep = "")
	}
	df
}

#' Infer missing/invalid length codes from trip context
#'
#' For rows whose `code_col` isn't in `valid_codes`, checks whether the other
#' rows sharing the same `id_col` agree on a single valid code -- if so,
#' applies it. Rows with no consistent code among trip-mates are left
#' unchanged (to be dropped later, e.g. via `filter_valid_categories()`).
#'
#' @param df A dataframe.
#' @param id_col Character; name of the trip/sample identifier column. Default "id".
#' @param code_col Character; name of the length-code column. Default "len_code".
#' @param valid_codes Character vector of codes considered valid.
#'   Default c("UF","SD","PS","US").
#'
#' @return `df` with `code_col` recovered where possible.
#'
#' @examples
#' df <- data.frame(id = c(1, 1, 2, 2), len_code = c("UF", "NM", "SD", "UF"))
#' infer_len_code_from_trip(df)
#'
#' @family cleaning steps
#' @export
infer_len_code_from_trip <- function(df, id_col = "id", code_col = "len_code",
									 valid_codes = c("UF", "SD", "PS", "US")) {
	.check_cols_exist(df, c(id_col, code_col), "infer_len_code_from_trip")

	is_invalid <- !(df[[code_col]] %in% valid_codes)
	n_invalid <- sum(is_invalid)
	if (n_invalid == 0) return(df)

	affected_ids <- unique(df[[id_col]][is_invalid])

	trip_codes <- df %>%
		filter(.data[[id_col]] %in% affected_ids, .data[[code_col]] %in% valid_codes) %>%
		distinct(.data[[id_col]], .data[[code_col]]) %>%
		group_by(.data[[id_col]]) %>%
		filter(n() == 1) %>%  # trip has exactly one agreed-upon valid code
		ungroup()
	names(trip_codes) <- c(id_col, "inferred_code")

	df <- df %>%
		left_join(trip_codes, by = id_col) %>%
		mutate(!!code_col := ifelse(!(.data[[code_col]] %in% valid_codes) & !is.na(inferred_code),
									inferred_code, .data[[code_col]])) %>%
		select(-inferred_code)

	n_recovered <- n_invalid - sum(!(df[[code_col]] %in% valid_codes))
	cat(n_recovered, " of ", n_invalid, " rows with invalid '", code_col, "' recovered from trip context (",
		round(n_recovered / n_invalid * 100, 2), "% of invalid rows)\n", sep = "")
	df
}


#' Great-circle distance between two points
#'
#' Haversine formula. Vectorized: lat1/lon1 can be scalars while lat2/lon2
#' are vectors (or vice versa), following standard R recycling.
#'
#' @param lat1,lon1 Numeric; latitude/longitude of the first point(s), in
#'   decimal degrees.
#' @param lat2,lon2 Numeric; latitude/longitude of the second point(s), in
#'   decimal degrees.
#'
#' @return Numeric distance(s) in kilometers.
#'
#' @family hampel filter
#' @export
calculate_distance <- function(lat1, lon1, lat2, lon2) {
	lat1_rad <- lat1 * pi / 180
	lon1_rad <- lon1 * pi / 180
	lat2_rad <- lat2 * pi / 180
	lon2_rad <- lon2 * pi / 180

	R <- 6371  # Earth's radius in km
	dlat <- lat2_rad - lat1_rad
	dlon <- lon2_rad - lon1_rad

	a <- sin(dlat / 2)^2 + cos(lat1_rad) * cos(lat2_rad) * sin(dlon / 2)^2
	c <- 2 * atan2(sqrt(a), sqrt(1 - a))
	R * c
}

#' Hampel filter for length-frequency mean-length observations, applied per region
#'
#' For each region x date observation, compares its `what` value against the
#' median/MAD of same-region values within `month_window` months of it,
#' among the rows in `df`, and flags it as an outlier if it exceeds
#' `median + k * (mad_scale-weighted MAD)`. Only rows with at least 3
#' reference points (same region, within the time window) get a computed
#' flag; others pass through unchanged with `n_points`/`mad` left NA. Rows
#' with `what <= 0` are skipped (never flagged, `n_points`/`mad` left NA),
#' matching the original per-row behavior.
#'
#' Precomputes the region subset once per unique `region` in `df`, then
#' reuses that (much smaller) subset for every date query within that
#' region -- same precompute-once-per-group pattern as
#' [hampel_CE_batch()], replacing what was previously a per-row
#' `dplyr::filter()` rescan of the full `ref_data` table. Same
#' self-inclusion note as [hampel_CE_batch()]: the reference subset
#' includes the observation itself.
#'
#' @param df A dataframe with columns `region`, `date`, and whatever `what`
#'   names (same as `ref_data` inside [apply_hampel()]).
#' @param month_window Numeric; +/- months defining the time window.
#' @param k Numeric; number of (scaled) MADs defining the outlier threshold.
#' @param mad_scale Numeric; MAD-to-SD scaling constant. Default 1.4826
#'   (standard constant for consistency with a normal distribution).
#' @param what Character; name of the column in `df` to test for outliers.
#'   Default "mean_len".
#' @param min_points Integer; minimum number of observations in the window,
#'   including the one tested. With fewer, the observation is not tested and is
#'   kept. With few observations the MAD can be very small by chance, and normal
#'   values flagged. Default 3.
#'
#' @return `df` with `outlier` (logical), `n_points` (reference points
#'   found), and `mad` (scaled MAD used) columns added.
#'
#' @family hampel filter
#' @export
hampel_LF_batch <- function(df, month_window, k, mad_scale = 1.4826, what = "mean_len",
							min_points = 3) {
	.check_cols_exist(df, c("region", "date", what), "hampel_LF_batch")

	value_vec <- df[[what]]

	outlier  <- rep(FALSE, nrow(df))
	n_points <- rep(NA_integer_, nrow(df))
	mad_out  <- rep(NA_real_, nrow(df))

	for (reg in unique(df$region)) {
		reg_idx   <- which(df$region == reg)
		reg_date  <- df$date[reg_idx]
		reg_value <- value_vec[reg_idx]

		for (i in seq_along(reg_idx)) {
			qi <- reg_idx[i]
			if (value_vec[qi] <= 0) next

			within_vals <- reg_value[reg_date >= (reg_date[i] - months(month_window)) &
									 	reg_date <= (reg_date[i] + months(month_window))]

			np <- length(within_vals)
			n_points[qi] <- np
			if (np >= min_points) {
				med <- median(within_vals, na.rm = TRUE)
				mad_value <- mad_scale * median(abs(within_vals - med), na.rm = TRUE)
				mad_out[qi] <- mad_value
				outlier[qi] <- abs(value_vec[qi] - med) > (k * mad_value)
			}
		}
	}

	df$outlier <- outlier
	df$n_points <- n_points
	df$mad <- mad_out
	df
}

#' Hampel filter for catch/effort CPUE, applied per fishery
#'
#' For each row, compares its CPUE against the median/MAD of same-month
#' CPUE values within `year_window` years and `radius_km` kilometers of it,
#' among the rows in `df`, and caps CPUE from above at
#' `median + k * (mad_scale-weighted MAD)` if it exceeds that. Only rows
#' with at least 3 reference points (in both the time window and the radius)
#' get a computed cap; others pass through unchanged with `n_points`/`mad`
#' left NA.
#'
#' Precomputes the time-window reference subset once per unique (yr, mm)
#' pair present in `df`. Distances are still computed one query point at a time
#' against the (much smaller, precomputed) reference subset. Used internally
#' by [apply_hampel()] (`type = "CE"`); exported so it can be run directly.
#'
#' @param df CPUE>0 subset for one fishery, with columns `date`, `lat`,
#'   `lon`, `CPUE` (same as `data_CPUEpos` inside [apply_hampel()]).
#' @param year_window Numeric; +/- years defining the time window.
#' @param radius_km Numeric; spatial radius in km.
#' @param k Numeric; number of (scaled) MADs defining the outlier threshold.
#' @param mad_scale Numeric; MAD-to-SD scaling constant. Default 1.4826
#'   (standard constant for consistency with a normal distribution).
#'
#' @return `df` with `newvalue` (capped CPUE), `n_points` (reference points
#'   found), and `mad` (scaled MAD used) columns added.
#'
#' @family hampel filter
#' @export
hampel_CE_batch <- function(df, year_window, radius_km, k, mad_scale = 1.4826) {
	.check_cols_exist(df, c("date", "lat", "lon", "CPUE"), "hampel_CE_batch")

	yr_vec <- year(df$date)
	mm_vec <- month(df$date)

	newvalue <- df$CPUE
	n_points <- rep(NA_integer_, nrow(df))
	mad_out  <- rep(NA_real_, nrow(df))

	yr_mm_groups <- unique(data.frame(yr = yr_vec, mm = mm_vec))

	for (g in seq_len(nrow(yr_mm_groups))) {
		g_yr <- yr_mm_groups$yr[g]
		g_mm <- yr_mm_groups$mm[g]

		ref_idx <- which(mm_vec == g_mm & yr_vec >= g_yr - year_window & yr_vec <= g_yr + year_window)
		if (length(ref_idx) < 3) next

		query_idx <- which(yr_vec == g_yr & mm_vec == g_mm)

		ref_lat <- df$lat[ref_idx]
		ref_lon <- df$lon[ref_idx]
		ref_val <- df$CPUE[ref_idx]

		for (qi in query_idx) {
			d <- calculate_distance(df$lat[qi], df$lon[qi], ref_lat, ref_lon)
			within_vals <- ref_val[d <= radius_km]
			np <- length(within_vals)
			n_points[qi] <- np
			if (np >= 3) {
				med <- median(within_vals, na.rm = TRUE)
				mad_value <- mad_scale * median(abs(within_vals - med), na.rm = TRUE)
				mad_out[qi] <- mad_value
				newvalue[qi] <- min(df$CPUE[qi], med + k * mad_value)
			}
		}
	}

	df$newvalue <- newvalue
	df$n_points <- n_points
	df$mad <- mad_out
	df
}

#' Apply a Hampel filter per fishery, for catch/effort or length-frequency data
#'
#' Loops over each fishery (`f`) in `df` and runs [hampel_CE_batch()] (for
#' `type = "CE"`) or [hampel_LF_batch()] (for
#' `type = "LF"`), printing a running summary per fishery as it goes.
#'
#' `type = "CE"` expects `df` to have `f`, `yr`, `mm`, `lat`, `lon`, `E`,
#' `C`, and `CPUE` (compute `CPUE = C / E` beforehand).
#' Caps CPUE from above per [hampel_CE_batch()], then
#' backs out an adjusted effort (`adjusted_E = C / newvalue`) holding catch
#' fixed. This assumes catch is more reliable than effort when the two
#' disagree.
#'
#' `type = "LF"` expects `df` to have `f`, `yr`, `mm`, `lon_from`, `lon_to`,
#' `lat_from`, `lat_to`, `len`, `count`.
#'
#' Performance note: each row/group independently re-filters and re-scans
#' `ref_data`, giving O(n) work per row and O(n^2) overall per fishery.
#' Not restructured here, fine at moderate size, may be slow for very
#' large fisheries.
#'
#' @param df A dataframe (see column requirements above, by `type`).
#' @param type Character; "CE" or "LF".
#' @param year_window Numeric; CE only, +/- years defining the time window.
#' @param radius_km Numeric; CE only, spatial radius in km.
#' @param month_window Numeric; LF only, +/- months defining the time
#'   window.
#' @param k Numeric; number of (scaled) MADs defining the outlier
#'   threshold, both types.
#' @param mad_scale Numeric; MAD-to-SD scaling constant. Default 1.4826
#'   (standard constant for consistency with a normal distribution).
#' @param min_points Integer; LF only, minimum number of samples of the region
#'   in the window, including the one tested. Samples with fewer are kept.
#'   Default 3.
#'
#' @return A dataframe: for "CE", `df` with `newvalue`, `n_points`, `mad`,
#'   `adjusted_E`, `is_adjusted` columns added (no rows removed). For "LF",
#'   `df` (at region x date x len resolution) with outlier region/date
#'   combinations removed.
#'
#' @examples
#' # effort and catch: the last CPUE is far above its neighbours
#' ec <- data.frame(f = 1, yr = 2001, mm = 1, lat = -20.5, lon = 170.5, E = c(20, 20, 20, 20, 0.2),
#'   C = c(1, 1.2, 0.9, 1.1, 1))
#' ec$CPUE <- ec$C / ec$E
#' out <- apply_hampel(ec, type = "CE", year_window = 5, radius_km = 500, k = 7)
#' out[, c("E", "adjusted_E", "C", "is_adjusted")]
#'
#' # lengths: the sample of March is removed
#' lf <- data.frame(f = 1, yr = 2001, mm = 1:5, lon_from = 170, lon_to = 175, lat_from = -20,
#'   lat_to = -15, len = c(90, 92, 36, 91, 93), count = 10)
#' out <- apply_hampel(lf, type = "LF", month_window = 6, k = 7)
#' out$mm
#'
#' @family hampel filter
#' @export
apply_hampel <- function(df, type, year_window = NULL, radius_km = NULL,
						 month_window = NULL, k, mad_scale = 1.4826, min_points = 3) {

	type <- match.arg(type, c("CE", "LF"))

	if (type == "CE") {
		.check_cols_exist(df, c("f", "yr", "mm", "lat", "lon", "E", "C", "CPUE"), "apply_hampel")
		if (is.null(year_window) || is.null(radius_km)) {
			stop("apply_hampel: year_window and radius_km are required when type = 'CE'", call. = FALSE)
		}
	} else {
		.check_cols_exist(df, c("f", "yr", "mm", "lon_from", "lon_to", "lat_from", "lat_to", "len", "count"),
						  "apply_hampel")
		if (is.null(month_window)) {
			stop("apply_hampel: month_window is required when type = 'LF'", call. = FALSE)
		}
	}

	fisheries <- sort(unique(df$f))
	res_list <- vector("list", length(fisheries))

	for (i in seq_along(fisheries)) {
		ifish <- fisheries[i]
		cat(sprintf("Hampel filter for fishery %s...\n", ifish))

		if (type == "CE") {
			subset_f <- df %>%
				filter(f == ifish) %>%
				mutate(date = make_date(yr, mm, "15"))

			data_CPUE_null <- subset_f %>% filter(CPUE == 0)
			data_CPUEpos <- subset_f %>% filter(CPUE > 0)

			hampel_filtered_CE <- hampel_CE_batch(
				data_CPUEpos,
				year_window = year_window, radius_km = radius_km,
				k = k, mad_scale = mad_scale
			) %>%
				mutate(
					adjusted_E = case_when(
						CPUE == 0 ~ E,
						newvalue != CPUE ~ C / newvalue,
						TRUE ~ E
					),
					is_adjusted = E != adjusted_E
				)

			result <- data_CPUE_null %>%
				mutate(newvalue = NA, n_points = NA, mad = NA, adjusted_E = E, is_adjusted = FALSE) %>%
				bind_rows(hampel_filtered_CE)

			n_pos <- sum(result$CPUE > 0)
			n_adj <- sum(result$is_adjusted)
			cat("Summary:\n")
			cat(sprintf("Total points: %s\n", nrow(result)))
			cat(sprintf("Points with non-zero CPUE: %s\n", n_pos))
			cat(sprintf("Points adjusted: %s\n", n_adj))
			cat(sprintf("Percentage adjusted: %s%%\n\n", round(100 * n_adj / n_pos, 2)))

		} else {
			data <- df %>%
				filter(f == ifish) %>%
				mutate(date = make_date(yr, mm, "15")) %>%
				arrange(lon_from, lon_to, lat_from, lat_to) %>%
				group_by(lon_from, lon_to, lat_from, lat_to) %>%
				mutate(region = cur_group_id()) %>%
				ungroup()

			ref_data <- data %>%
				group_by(region, date) %>%
				mutate(len = as.numeric(as.character(len))) %>%
				summarise(mean_len = sum(count * len) / sum(count), .groups = "drop") %>%
				drop_na(mean_len)

			outlier_hampel_LF <- hampel_LF_batch(
				ref_data,
				month_window = month_window, k = k, mad_scale = mad_scale, what = "mean_len",
				min_points = min_points
			) %>%
				rename_with(~ gsub("hampel_results-", "", .x))

			joined <- data %>%
				left_join(outlier_hampel_LF %>% dplyr::select(region, date, outlier), by = c("region", "date"))
			n_outlier_rows <- sum(joined$outlier, na.rm = TRUE)
			result <- joined %>% filter(!outlier)

			cat("Summary:\n")
			cat(sprintf("Total points (region x date x len): %s\n", nrow(result)))
			cat(sprintf("Total unique points (region x date): %s\n", nrow(ref_data)))
			cat(sprintf("Unique outlier points: %s\n", sum(outlier_hampel_LF$outlier)))
			cat(sprintf("Total outlier points (rows): %s\n", n_outlier_rows))
			cat(sprintf("Percentage outlier discarded: %s%%\n\n",
						round(100 * n_outlier_rows / (nrow(result) + n_outlier_rows), 2)))
		}

		res_list[[i]] <- result
	}

	bind_rows(res_list)
}

#' Classify coordinates into WCPFC or (non-overlapping) EPO region
#'
#' Points outside both areas (e.g. north of 50N in the EPO zone, or south
#' of 60S) return NA. Where WCPFC and EPO zones overlap (lon 210-230,
#' lat -4 to -50), the point is classified as WCPFC.
#'
#' @param lat Numeric vector of latitudes.
#' @param lon Numeric vector of longitudes (0-360 convention).
#'
#' @return Character vector: `"WCPFC"`, `"EPO"`, or `NA` for points outside both regions.
#' @export
region_from_coords <- function(lat, lon) {
	overlap <- lon >= 210 & lon < 230 & lat <= -4 & lat >= -50
	wcpfc   <- lon < 210 | (lon < 230 & lat <= -4 & lat >= -60)  # includes overlap
	epo_non_wcpfc <- lon >= 210 & lat <= 50 & lat >= -50 & !overlap

	dplyr::case_when(
		wcpfc ~ "WCPFC",
		epo_non_wcpfc ~ "EPO",
		TRUE ~ NA_character_
	)
}

#' Summarise record count and a value column by WCPFC/EPO region
#'
#' Classifies each row via `region_from_coords()`, drops rows outside both
#' regions, then summarises by region.
#'
#' @param df Data frame containing coordinate columns.
#' @param lat_col Character. Name of the latitude column in `df`.
#' @param lon_col Character. Name of the longitude column in `df`.
#' @param value_col Character or NULL. Name of a numeric column to sum per
#'   region. If NULL, `total` is `NA_real_` for every region.
#'
#' @return Data frame with one row per region (`"WCPFC"`, `"EPO"`),
#'   containing `region`, `n_records`, and `total`.
#' @export
summarise_region <- function(df, lat_col, lon_col, value_col = NULL) {
	df <- df |> mutate(region = region_from_coords(.data[[lat_col]], .data[[lon_col]]))

	df |>
		filter(!is.na(region)) |>
		group_by(region) |>
		summarise(
			n_records = n(),
			total = if (!is.null(value_col)) sum(.data[[value_col]], na.rm = TRUE) else NA_real_,
			.groups = "drop"
		)
}


#' Convert effort-catch data to SEAPODYM EC format
#'
#' Writes a effort-catch data frame to a tab-delimited text file in the
#' format expected by SEAPODYM, preceded by a header giving the number of
#' fisheries and the record count per fishery.
#'
#' @param df A data frame containing at minimum the columns \code{f},
#'   \code{yr}, \code{mm}, \code{dd}, \code{gr}, \code{lat}, \code{lon},
#'   \code{res}, \code{E}, \code{C}.
#' @param file Path to the output text file for the SEAPODYM CE data.
#' @param progress Logical; show a progress bar. Default \code{interactive()}
#'   (no bar when a report is rendered).
#'
#' @return Invisibly \code{NULL}. Called for its side effects: writes
#'   \code{file} (tab-delimited text).
#'
#' @examples
#' ec <- data.frame(f = c(1, 1, 2), yr = 2001, mm = c(1, 2, 1), dd = 15, gr = "L",
#'   lat = c(-20.5, -21.5, -10.5), lon = 170.5, res = 1,
#'   E = c(20, 25, 22), C = c(1.2, 0.8, 0.3))
#' file <- tempfile(fileext = ".txt")
#' format_EC(ec, file, progress = FALSE)
#' readLines(file)
#'
#' @export
format_EC <- function(df, file, progress = interactive()){
		nb_fisheries <- length(unique(df$f))
		nb_records <- df %>%
			group_by(f) %>%
			summarize(n=n(), .groups="drop") %>%
			pull(n)

		# Printing to file
		cat(sprintf("%s\n", nb_fisheries), file=file)
		cat(sprintf("%s\n", paste(nb_records, collapse="\t")), file=file, append=T)
		cat("f\tyr\tmm\tdd\tgr\tlat\tlon\tres\tE\tC\n", file=file, append=T)
		nr <- nrow(df)
		if (progress) pb <- txtProgressBar(style=3)
		for (i in 1:nr){
			if (progress) setTxtProgressBar(pb,i/nr)
			cat(paste(df[i,], collapse="\t"), file=file, append=T)
			cat("\n", file=file, append=T)
		}

}

#' Convert length-frequency data to SEAPODYM LF format
#'
#' Assigns spatial region IDs to a length-frequency data frame based on
#' unique lon/lat bounding boxes, writes a region lookup table to an RDS
#' file, and writes the LF records to a tab-delimited text file in the
#' format expected by SEAPODYM.
#'
#' @param df A data frame containing at minimum the columns
#'   \code{lon_from}, \code{lon_to}, \code{lat_from}, \code{lat_to},
#'   \code{yr}, \code{qtr}, \code{mm}, \code{f}, plus length-bin columns
#'   whose names are purely numeric (matched via \code{"\\d+"}).
#' @param file Path to the output text file for the SEAPODYM LF data.
#' @param file_regions Path to the output RDS file for the region lookup
#'   table (columns: \code{reg}, \code{lon_from}, \code{lon_to},
#'   \code{lat_from}, \code{lat_to}).
#' @param length_bins Vector of length-bin values; its length gives the
#'   number of length classes written to the header of \code{file}.
#' @param min_len Minimum length value, written to the header of
#'   \code{file}.
#' @param len_binsize Length bin size used in the header line written to
#'   \code{file}. Default \code{1}.
#' @param progress Logical; show a progress bar. Default \code{interactive()}
#'   (no bar when a report is rendered).
#'
#' @return Invisibly \code{NULL}. Called for its side effects: writes
#'   \code{file_regions} (RDS) and \code{file} (tab-delimited text).
#'
#' @examples
#' # one row per sample, one column per length class
#' lf <- data.frame(lon_from = 170, lon_to = 175, lat_from = -20, lat_to = -15,
#'   yr = 2001, qtr = 1:2, mm = c(2, 5), f = 1,
#'   "90" = c(3, 5), "91" = c(6, 2), check.names = FALSE)
#' file <- tempfile(fileext = ".txt")
#' format_LF(lf, file, file_regions = tempfile(fileext = ".RDS"), length_bins = 90:91,
#'   min_len = 90, progress = FALSE)
#' readLines(file)
#'
#' @export
format_LF <- function(df, file, file_regions, length_bins, min_len, len_binsize=1,
					  progress = interactive()){
	tab <- df %>%
		group_by(lon_from, lon_to, lat_from, lat_to) %>%
		mutate(reg = cur_group_id()) %>% ungroup() %>%
		arrange(yr, qtr, mm, f, reg) %>%
		dplyr::select(lon_from, lon_to, lat_from, lat_to, yr, qtr, mm, f, reg, matches("\\d+"))
	regions <- tab %>%
		distinct(reg, .keep_all=T) %>%
		arrange(reg) %>%
		dplyr::select(reg, lon_from, lon_to, lat_from, lat_to)
	saveRDS(regions, file = file_regions)
	nb_reg <- nrow(regions)
	nb_fisheries <- length(unique(tab$f))
	nb_records <- nrow(tab)
	tab <- tab %>%
		dplyr::select(-matches("lon_|lat_"))

	# Printing to file
	cat(sprintf("%s\t%s\t%s\n", nb_reg, nb_fisheries, nb_records), file=file)
	for (i in 1:nrow(regions)){
		cat(paste(regions[i,], collapse="\t"), file=file, append=T)
		cat("\n", file=file, append=T)
	}
	cat(sprintf("%s\t%s\t%s\n", length(length_bins), min_len, len_binsize), file=file, append=T)
	cat(sprintf("yr\tqtr\tmo\tf\treg\tLF[1]\t..\tLF[%s]\n", length(length_bins)), file=file, append=T)
	nr <- nrow(tab)
	if (progress) pb <- txtProgressBar(style=3)
	for (i in 1:nr){
		if (progress) setTxtProgressBar(pb,i/nr)
		cat(paste(tab[i,], collapse="\t"), file=file, append=T)
		cat("\n", file=file, append=T)
	}
}
