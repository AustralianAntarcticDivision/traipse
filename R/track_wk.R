#' Track models from and to geometry
#'
#' `as_track()` accepts point geometry from any format that 'wk' can read:
#' 'sf' and 'sfc', 'wk' vectors (`wkb`, `wkt`, `xy`), 'geos', 's2' and
#' 'geoarrow'. 'wk' is only needed for these inputs; 'sf' is never loaded.
#'
#' For a vector of points, give `date` and `id` as vectors, one per point.
#' For a data frame with a geometry column (such as an 'sf' data frame),
#' give `date` and `id` as column names; the geometry column is found
#' automatically, or named with `geometry`. A 'trackable' object (from
#' the 'trackable' package) supplies its own time column, and its first
#' key column is used as the id; the copies of the coordinates it keeps as
#' numeric columns are dropped in favour of the geometry. Other key
#' columns (animal attributes) are kept as fix data.
#'
#' Each geometry must be a single non-empty point; the first two
#' coordinates are used as `x` and `y`. The coordinate reference system is
#' read from the geometry when `crs` is not given.
#'
#' `track_lines()` gives one linestring per track with the date-time in M
#' (seconds since 1970-01-01 UTC), as a 'wk' `wkb` vector in a data frame
#' with the `tracks` table.
#'
#' @param x a vector of point geometry, a data frame with a geometry
#'   column, or a 'trackable' object; for `track_lines()` a track model
#' @param date,id date-times and track ids (vectors for geometry, column
#'   names for a data frame)
#' @param geometry name of the geometry column, found automatically when
#'   `NULL`
#' @param ... passed to [TRACK()] (`crs`, `longlat`, `segment`, `policy`)
#' @return `as_track()`: a track model, see [TRACK()]. `track_lines()`: the
#'   `tracks` data frame with a `geometry` column.
#' @name track_wk
#' @examples
#' if (requireNamespace("wk", quietly = TRUE)) {
#'   pts <- wk::xy(trips0$x, trips0$y, crs = "OGC:CRS84")
#'   tr <- as_track(pts, date = trips0$date, id = trips0$id)
#'   tr
#'   track_lines(tr)
#' }
NULL

#' @rdname track_wk
#' @export
as_track.default <- function(x, date, id, ...) {
  need_wk()
  if (!wk::is_handleable(x)) {
    stop("as_track() does not know how to read an object of class ",
         paste(class(x), collapse = "/"))
  }
  xy <- point_coords(x)
  track_call(xy, date, id, NULL, list(...), x)
}

#' @rdname track_wk
#' @export
as_track.sf <- function(x, ..., date = "date", id = "id", geometry = NULL) {
  geom_df_track(x, date = date, id = id, geometry = geometry, ...)
}

#' @rdname track_wk
#' @export
as_track.trackable <- function(x, ..., date = NULL, id = NULL, geometry = NULL) {
  if (is.null(date)) date <- attr(x, "trackable_time")
  if (is.null(id)) id <- attr(x, "trackable_key")[1L]
  if (is.null(date) || is.null(id)) stop("trackable time or key attribute is missing")
  drop <- unname(attr(x, "trackable_coords"))
  geom_df_track(x, date = date, id = id, geometry = geometry, drop = drop, ...)
}

#' @rdname track_wk
#' @export
track_lines <- function(x, ...) {
  need_wk()
  x <- as_track(x)
  f <- x$fixes
  m <- as.numeric(unclass(f$date))
  crs <- if (is.na(x$meta$crs)) NULL else x$meta$crs
  pts <- wk::as_wkb(wk::xym(f$x, f$y, m))
  lines <- wk::wk_linestring(pts, feature_id = f$.track)
  lines <- wk::wk_set_crs(lines, crs)
  out <- x$tracks
  ## wk_linestring() gives one feature per run of feature_id, in order
  out$geometry <- lines[match(out$.track, unique(f$.track))]
  out
}

need_wk <- function() {
  if (!requireNamespace("wk", quietly = TRUE)) {
    stop("package 'wk' is needed to read or write geometry")
  }
}

## first two coordinates of a vector of single points
point_coords <- function(g) {
  n <- length(g)
  co <- wk::wk_coords(g)
  if (!nrow(co) == n || anyDuplicated(co$feature_id)) {
    stop("geometry must be one non-empty point per record")
  }
  co <- co[order(co$feature_id), , drop = FALSE]
  list(x = co$x, y = co$y)
}

## name of the first column that 'wk' can read, or NA
find_geometry <- function(x) {
  is_geom <- vapply(x, function(col) {
    !is.null(oldClass(col)) && isTRUE(wk::is_handleable(col))
  }, logical(1))
  if (any(is_geom)) names(x)[which(is_geom)[1L]] else NA_character_
}

## crs from ..., else from the geometry, as a string for meta
crs_arg <- function(dots, g) {
  if (!is.null(dots$crs)) return(dots$crs)
  crs_string(wk::wk_crs(g))
}

crs_string <- function(crs) {
  if (is.null(crs)) return(NA_character_)
  ## sf's crs is a list with wkt; read it without loading sf
  if (inherits(crs, "crs") && !is.null(crs$wkt)) {
    w <- crs$wkt
    return(if (is.na(w) || !nzchar(w)) NA_character_ else w)
  }
  if (is.numeric(crs)) return(paste0("EPSG:", crs))
  if (is.character(crs)) return(crs[1L])
  out <- tryCatch(wk::wk_crs_proj_definition(crs), error = function(e) NA_character_)
  if (is.null(out) || !length(out)) NA_character_ else as.character(out[1L])
}

geom_df_track <- function(x, date, id, geometry = NULL, drop = NULL, ...) {
  need_wk()
  if (is.null(geometry)) geometry <- attr(x, "sf_column")
  if (is.null(geometry)) {
    geometry <- find_geometry(x)
    if (is.na(geometry)) stop("no geometry column found")
  }
  g <- x[[geometry]]
  d <- as.data.frame(unclass(x)[setdiff(names(x), geometry)], stringsAsFactors = FALSE)
  miss <- setdiff(c(date, id), names(d))
  if (length(miss)) stop(sprintf("columns not found: %s", paste(miss, collapse = ", ")))
  xy <- point_coords(g)
  other <- d[setdiff(names(d), c(date, id, drop))]
  track_call(xy, d[[date]], d[[id]], if (ncol(other)) other else NULL,
             list(...), g)
}

## TRACK() with the crs taken from the geometry unless given
track_call <- function(xy, date, id, data, dots, g) {
  dots$crs <- crs_arg(dots, g)
  do.call(TRACK, c(list(x = xy$x, y = xy$y, date = date, id = id, data = data), dots))
}
