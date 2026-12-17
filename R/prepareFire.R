#' Prepare the fire of a run once
#'
#' Repairing and dissolving a fire layer is most of the work of a report year:
#' for NT1 (1,794 fires, 10.8 million vertices) about 24 of 25 minutes. Fire held
#' at one year is the same in every report year, so it needs doing once.
#' `prepareFire()` does it; give the result as `fire` to [buildInfluence()] and
#' [unitMetrics()] in every year, with the other arguments unchanged. The
#' results are those of a call without it: shapes are not simplified or turned
#' into cells.
#'
#' One prepared fire serves one set of counted fires: a fire year, and a window
#' length (`fireTreatment` `merged:<N>`). Frameworks with another window need
#' their own. The fire must be the one that was prepared. [buildInfluence()]
#' stops unless the fires that count in the call have the ID, type, width,
#' priority, area, perimeter and centre that the prepared object lists.
#' [unitMetrics()] stops unless the fire in the zones has the same types and area.
#'
#' The report year does not matter when `fireYear` is set. Without it the fire
#' is that of `year`.
#'
#' The shapes are stored packed ([terra::wrap()]), so the object can be saved,
#' cached and sent to other processes.
#'
#' @inheritParams buildInfluence
#' @param year The report year; any year, when `fireYear` is set.
#' @return A list of class `preparedFire`: `zones` (the fire rows of
#'   [buildInfluence()]), `tiles` (the union of the fire cut along a 50 km
#'   grid, so that overlaying it costs little; the cuts change no area) and
#'   `fires` (a `data.frame` that says which fires it is). `zones` and `tiles`
#'   are packed.
#' @export
prepareFire <- function(x, rules = registry("zoiRules"), overrides = NULL,
                        framework, variant, seed = 1L,
                        types = registry("disturbanceTypes"),
                        frameworks = registry("frameworks"), quadsegs = 30L,
                        year = NULL, fireYear = NA, sources = NULL,
                        selectedSources = NULL, allowProvisionalFire = FALSE) {
  s <- countedFeatures(x, rules, overrides, framework, variant, seed, types, frameworks,
                       quadsegs, year, fireYear, sources, selectedSources,
                       allowProvisionalFire)
  needUnionFire(s, "prepareFire")
  zones <- dissolveCounted(s, s$isFire)
  # One type is dissolved already; several are disjoint and are joined here.
  whole <- if (nrow(zones) > 1L) terra::aggregate(zones[, 0]) else zones[, 0]
  structure(list(zones = terra::wrap(zones), tiles = terra::wrap(cutIntoTiles(whole)),
                 fires = describeFires(s)), class = "preparedFire")
}

# `v` (polygons in ESRI:102002) cut along a square grid of `size` metres: a
# polygon SpatVector, one row per polygon of v and grid cell with area in it.
# Overlaying many small pieces is much faster than one polygon with millions
# of vertices, and the area is the same. Stops if it is not.
cutIntoTiles <- function(v, size = 50000) {
  v <- v[, 0]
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
# fire, ordered by featureID, with the exact area, perimeter and centre of its
# shape as it came (before any repair).
describeFires <- function(s) {
  a <- s$a[s$isFire]
  out <- data.frame(featureID = a$featureID, type = a$type, distM = s$dist[s$isFire],
                    priority = as.double(s$rules$priority[match(a$type, s$rules$type)]),
                    quadsegs = rep(as.double(s$quadsegs), nrow(a)),
                    area = rep(NA_real_, nrow(a)), perimeter = rep(NA_real_, nrow(a)),
                    cx = rep(NA_real_, nrow(a)), cy = rep(NA_real_, nrow(a)))
  for (set in geomSets) {
    g <- s$x[[set]]
    g <- g[g$featureID %in% out$featureID]
    if (!nrow(g)) next
    i <- match(g$featureID, out$featureID)
    if (set == "polygons") out$area[i] <- terra::expanse(g, unit = "m", transform = FALSE)
    if (set != "points") out$perimeter[i] <- terra::perim(g)
    xy <- terra::crds(terra::centroids(g))
    out$cx[i] <- xy[, 1]
    out$cy[i] <- xy[, 2]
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
  now <- describeFires(s)
  if (identical(now, fire$fires)) return(invisible(TRUE))
  row <- function(d) do.call(paste, c(lapply(d, format, digits = 17), sep = "\r"))
  differ <- c(now$featureID[!row(now) %in% row(fire$fires)],
              fire$fires$featureID[!row(fire$fires) %in% row(now)])
  stop("buildInfluence: the fire that counts here is not the fire that was prepared; ",
       "featureIDs that were added, removed or altered: ", idList(unique(differ)),
       ". Prepare it again with prepareFire()", call. = FALSE)
}

isPreparedFire <- function(fire, caller) {
  if (!inherits(fire, "preparedFire")) {
    stop(caller, ": fire must come from prepareFire()", call. = FALSE)
  }
}
