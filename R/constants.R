#' Pacific Ocean boundaries (0-360 longitude system)
#'
#' @description Default spatial boundaries for filtering fisheries data.
#' Users can override these in their scripts.
#'
#' @format Numeric vectors of length 2: c(min, max)
#' @examples
#' df <- data.frame(lon = c(80, 150, 200))
#' df[df$lon >= lon_range[1] & df$lon <= lon_range[2], , drop = FALSE]
#'
#' # Other limits can be used in a script
#' lon_range <- c(120, 180)
#' df[df$lon >= lon_range[1] & df$lon <= lon_range[2], , drop = FALSE]
#' @export
lon_range <- c(89.5, 288.5)

#' @rdname lon_range
#' @export
lat_range <- c(-54.5, 64.5)
