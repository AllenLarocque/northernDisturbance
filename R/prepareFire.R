#' Prepare the fire of a run once
#'
#' Repairing and dissolving a large fire layer is most of the work of a report
#' year. Fire held at one year is the same in every report year, so it needs
#' doing once. `prepareFire()` does it; give the result as `fire` to
#' [buildInfluence()] and [unitMetrics()] in every year, with the other arguments
#' unchanged. The percentages are those of a call without it: shapes are not
#' simplified or turned into cells.
#'
#' A prepared fire is for one framework variant, fire year (`fireYear`, or
#' `year` without it) and window length, which it records. It also records the
#' fires it holds: ID, type, width, priority and a digest of the exact
#' coordinates. [buildInfluence()] stops unless all of these are those of the
#' call. The report year is free when `fireYear` is set. [unitMetrics()] stops
#' unless the zones it is given hold exactly the fire that [buildInfluence()]
#' returns with this object, so build the zones with it too.
#'
#' The fire is kept as tiles: its zones cut along a 50 km grid, so that
#' overlaying them costs little. The cuts change no area. In the zones of
#' [buildInfluence()] the fire of a type is then its tiles in one shape, whose
#' parts touch along the grid. [unitMetrics()] is made for that. For anything else
#' (a map, a perimeter, [terra::is.valid()]) dissolve it first with
#' [terra::aggregate()].
#'
#' The check of the fires is strict: a shape that was stored again with its
#' vertices in another order or direction counts as altered, and stops the call.
#'
#' The tiles are stored packed ([terra::wrap()]), so the object can be saved,
#' cached and sent to other processes.
#'
#' @inheritParams buildInfluence
#' @param year The report year; any year, when `fireYear` is set.
#' @param units `NULL`, or the reporting units that [unitMetrics()] will get. The
#'   fire in each is then measured here, once. [unitMetrics()] uses that for
#'   units of exactly the same shape, and measures it itself otherwise.
#' @return A list of class `preparedFire`: `tiles` (packed, with column `type`),
#'   `fires` (a `data.frame` of the fires it holds), `zones` (a `data.frame`
#'   with the digest of each type's shape in the zones), `context` (a list:
#'   `framework`, `variant`, `fireYear`, `windowYears`) and `unitAreas` (`NULL`,
#'   or a `data.frame` with the digest of each unit and the fire in it, m2).
#' @export
prepareFire <- function(x, rules = registry("zoiRules"), overrides = NULL,
                        framework, variant, seed = 1L,
                        types = registry("disturbanceTypes"),
                        frameworks = registry("frameworks"), quadsegs = 30L,
                        year = NULL, fireYear = NA, sources = NULL,
                        selectedSources = NULL, allowProvisionalFire = FALSE,
                        units = NULL) {
  if (!is.null(units) && !(inherits(units, "SpatVector") && nrow(units) > 0L &&
                           terra::geomtype(units) == "polygons" &&
                           terra::same.crs(units, featureCRS))) {
    stop("prepareFire: units must be polygons in ", featureCRS, call. = FALSE)
  }
  s <- countedFeatures(x, rules, overrides, framework, variant, seed, types, frameworks,
                       quadsegs, year, fireYear, sources, selectedSources,
                       allowProvisionalFire)
  needUnionFire(s, "prepareFire")
  fires <- describeFires(s)
  tiles <- cutIntoTiles(dissolveCounted(s, s$isFire)[, "type"])
  # The dissolved whole is gone; give its memory back before the tiles are packed.
  invisible(gc())
  rows <- fireRows(tiles)
  zones <- data.frame(type = as.character(rows$type), shape = shapeDigests(rows))
  rm(rows)
  unitAreas <- if (!is.null(units)) {
    data.frame(shape = shapeDigests(units), m2 = areaInUnits(tiles, units))
  }
  invisible(gc())
  structure(list(tiles = terra::wrap(tiles), fires = fires, zones = zones,
                 context = s$context, unitAreas = unitAreas), class = "preparedFire")
}

# The fire rows of buildInfluence() from the tiles: one row per type, its tiles
# as the parts of one shape.
fireRows <- function(tiles) {
  if (!nrow(tiles)) return(tiles)
  terra::aggregate(tiles, by = "type", dissolve = FALSE, count = FALSE)[, "type"]
}

# A digest of the exact coordinates (WKB) of each row of `v`, some rows at a
# time, since a copy of the coordinates is made.
shapeDigests <- function(v, rows = 100L) {
  i <- seq_len(nrow(v))
  as.character(unlist(lapply(split(i, (i - 1L) %/% rows), function(k) {
    vapply(terra::geom(v[k], wkb = TRUE), digest::digest, "", algo = "xxhash64",
           serialize = FALSE, USE.NAMES = FALSE)
  }), use.names = FALSE))
}

# `v` (polygons in ESRI:102002) cut along a square grid of `size` metres: a
# polygon SpatVector with the columns of v, one row per polygon of v and grid cell with area in it.
# Overlaying many small pieces is much faster than one polygon with millions
# of vertices, and the area is the same. Stops if it is not.
cutIntoTiles <- function(v, size = 50000) {
  if (!nrow(v)) return(v)
  e <- as.vector(terra::ext(v))
  e[c(1, 3)] <- floor(e[c(1, 3)] / size) * size
  e[c(2, 4)] <- ceiling(e[c(2, 4)] / size) * size
  grid <- terra::as.polygons(terra::rast(terra::ext(e), resolution = size, crs = featureCRS))
  out <- terra::intersect(v, grid[, 0])
  before <- sum(terra::expanse(v, unit = "m", transform = FALSE))
  after <- sum(terra::expanse(out, unit = "m", transform = FALSE))
  if (abs(after - before) > 1e-9 * before + 1e-3) {
    stop("prepareFire: cutting the fire into tiles changed its area from ", before, " to ",
         after, " m2", call. = FALSE)
  }
  out
}

# What identifies the counted fires of `s` (from countedFeatures()): one row per
# fire, ordered by featureID, with a digest of its shape as it came (before any
# repair).
describeFires <- function(s) {
  a <- s$a[s$isFire]
  out <- data.frame(featureID = a$featureID, type = a$type, distM = s$dist[s$isFire],
                    priority = as.double(s$rules$priority[match(a$type, s$rules$type)]),
                    quadsegs = rep(as.double(s$quadsegs), nrow(a)),
                    shape = rep(NA_character_, nrow(a)))
  for (set in geomSets) {
    g <- s$x[[set]]
    i <- which(g$featureID %in% out$featureID)
    if (length(i)) {
      out$shape[match(g$featureID[i], out$featureID)] <- shapeDigests(g[i])
    }
  }
  out <- out[order(out$featureID, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

needUnionFire <- function(s, caller) {
  if (!s$unionFire) {
    stop(caller, ": prepared fire needs a framework variant with mergeRule unionFire, where ",
         "fire takes no part in the precedence of the other types", call. = FALSE)
  }
}

# Stops unless `fire` is a preparedFire of the fires that count in `s` (from
# countedFeatures()).
checkPreparedFire <- function(fire, s) {
  isPreparedFire(fire, "buildInfluence")
  needUnionFire(s, "buildInfluence")
  checkFireContext(fire, s$context, "buildInfluence")
  now <- describeFires(s)
  if (identical(now, fire$fires)) return(invisible(TRUE))
  row <- function(d) do.call(paste, c(lapply(d, format, digits = 17), sep = "\r"))
  differ <- c(now$featureID[!row(now) %in% row(fire$fires)],
              fire$fires$featureID[!row(fire$fires) %in% row(now)])
  stop("buildInfluence: the fire that counts here is not the fire that was prepared; ",
       "featureIDs that were added, removed or altered: ", idList(unique(differ)),
       ". Prepare it again with prepareFire()", call. = FALSE)
}

# Stops unless the entries of `context` are those the fire was prepared for.
checkFireContext <- function(fire, context, caller) {
  for (k in names(context)) {
    if (!identical(fire$context[[k]], context[[k]])) {
      stop(caller, ": the fire was prepared for ", k, " ", fire$context[[k]], ", not ",
           context[[k]], "; prepare it again with prepareFire()", call. = FALSE)
    }
  }
}

isPreparedFire <- function(fire, caller) {
  if (!inherits(fire, "preparedFire")) {
    stop(caller, ": fire must come from prepareFire()", call. = FALSE)
  }
}
