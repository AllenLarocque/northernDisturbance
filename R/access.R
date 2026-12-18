# Access-weighted potential: a seam that lets road access shift where the
# anthroDisturbance_Generator sites new disturbance. Off unless a caller passes
# a weights table. Induced development (new roads built because of new sites)
# is not modelled here.
#
# The generator reads `Potential` as a rank: every site of a step goes to the
# top-ranked polygons that can take it. Multiplying `Potential` by a weight
# would therefore be a hard mask, not a decay. The seam instead draws one
# access band (a row of the weights table) per step, with probability
# proportional to its weight times its available area, and ranks that band's
# polygons of the global top base rank above every other polygon.

# The columns of an access weights table, in their documented order.
accessWeightColumns <- function() {
  c("roadTypes", "minKm", "maxKm", "weight", "source", "evidence")
}

#' Check an access weights table
#'
#' An access weights table gives, for sets of road types, distance bands and a
#' weight for each band. It drives [accessBandDraw()]. The columns are exactly
#' `roadTypes`, `minKm`, `maxKm`, `weight`, `source` and `evidence`:
#'
#' * `roadTypes`: one or more types of the disturbanceTypes registry, separated
#'   by `|` (for example `allSeasonRoad|highway`). Rows with the same types, in
#'   any order, form one set. A type belongs to one set only.
#' * `minKm`, `maxKm`: a band, from `minKm` (included) to `maxKm` (excluded),
#'   in kilometres from the nearest road of the set. The bands of a set start at
#'   0, are contiguous (no gaps, no overlaps) and the last ends at `Inf`, so
#'   every polygon falls in exactly one band of each set, also when the set has
#'   no road.
#' * `weight`: a finite number at least 0.
#' * `source`: where the weight comes from (may be empty).
#' * `evidence`: why the weight has this value; never empty (an assumption is
#'   stated as one).
#'
#' @param weights A `data.frame` (for example read from
#'   `config/accessWeights/<name>.csv`).
#' @param types A disturbanceTypes registry (see [registry()]).
#' @return Invisibly, the table as a `data.table` with a column `set` (the
#'   sorted types of the row joined by `|`), ordered by set and `minKm`, and a
#'   column `band`, the row number in that order. Stops,
#'   naming the problem, on any error.
#' @export
validateAccessWeights <- function(weights, types = registry("disturbanceTypes")) {
  fail <- function(...) stop("validateAccessWeights: ", ..., call. = FALSE)
  if (!is.data.frame(weights)) fail("weights must be a data.frame")
  cols <- accessWeightColumns()
  if (anyDuplicated(names(weights)) || !setequal(names(weights), cols)) {
    fail("columns must be exactly ", paste(cols, collapse = ", "), "; got ",
         paste(names(weights), collapse = ", "))
  }
  w <- data.table::as.data.table(weights)[, cols, with = FALSE]
  if (!nrow(w)) fail("the table has no rows")
  if (!is.character(w$roadTypes) || anyNA(w$roadTypes)) fail("roadTypes must be text, never empty")
  empty <- which(grepl("(^\\s*\\|)|(\\|\\s*$)|(\\|\\s*\\|)", w$roadTypes) |
                   !nzchar(trimws(w$roadTypes)))
  if (length(empty)) {
    fail("roadTypes has an empty type (a leading, trailing or doubled |) in row(s) ",
         paste(empty, collapse = ", "))
  }
  parts <- lapply(strsplit(w$roadTypes, "|", fixed = TRUE), function(p) sort(unique(trimws(p))))
  known <- typeRules(types, "validateAccessWeights")$type
  unknown <- setdiff(unlist(parts), known)
  if (length(unknown)) {
    fail("road type(s) ", idList(unknown), " not in the disturbanceTypes registry")
  }
  w[, set := vapply(parts, paste, character(1), collapse = "|")]
  setTypes <- unique(data.table::data.table(set = w$set, type = parts)[, list(type = unlist(type)),
                                                                        by = "set"])
  shared <- setTypes$type[duplicated(setTypes$type)]
  if (length(shared)) {
    fail("road type(s) ", idList(unique(shared)), " belong to more than one set; ",
         "a type may be in one set only")
  }
  for (col in c("minKm", "maxKm", "weight")) {
    if (!is.numeric(w[[col]]) || anyNA(w[[col]])) fail(col, " must be numbers, never empty")
  }
  if (any(!is.finite(w$minKm) | w$minKm < 0)) fail("minKm must be finite and at least 0")
  if (any(w$maxKm <= w$minKm)) {
    fail("maxKm must be above minKm (row(s) ", paste(which(w$maxKm <= w$minKm), collapse = ", "), ")")
  }
  if (any(!is.finite(w$weight) | w$weight < 0)) fail("weight must be finite and at least 0")
  if (anyNA(w$evidence) || any(!nzchar(trimws(as.character(w$evidence))))) {
    fail("evidence must not be empty (row(s) ",
         paste(which(is.na(w$evidence) | !nzchar(trimws(as.character(w$evidence)))),
               collapse = ", "), ")")
  }
  w[, source := ifelse(is.na(source), "", as.character(source))]
  data.table::setorderv(w, c("set", "minKm"))
  for (s in unique(w$set)) {
    b <- w[w$set == s]
    if (b$minKm[1] != 0) fail("the bands of ", s, " must start at 0 km (first is ", b$minKm[1], ")")
    if (nrow(b) > 1L) {
      prevMax <- b$maxKm[-nrow(b)]
      nextMin <- b$minKm[-1L]
      if (any(nextMin > prevMax)) {
        i <- which(nextMin > prevMax)[1]
        fail("the bands of ", s, " have a gap from ", prevMax[i], " to ", nextMin[i], " km")
      }
      if (any(nextMin < prevMax)) {
        i <- which(nextMin < prevMax)[1]
        fail("the bands of ", s, " overlap from ", nextMin[i], " to ", prevMax[i], " km")
      }
    }
    if (!is.infinite(b$maxKm[nrow(b)])) {
      fail("the last band of ", s, " must end at Inf (it ends at ", b$maxKm[nrow(b)], " km)")
    }
  }
  w[, band := seq_len(nrow(w))]
  invisible(w[])
}

#' Access band of each potential polygon
#'
#' For each set of road types in `weights` (see [validateAccessWeights()]),
#' the distance from each polygon to the nearest road of that set (0 where a
#' road touches or crosses it; infinite where the set has no road) falls in one
#' band (one row of the table). A polygon's band is the row with the largest
#' weight over the sets. **Ties** (rows of different sets with the same weight)
#' go to the row whose road is nearer, then to the first row in the order of
#' [validateAccessWeights()] (set, then `minKm`). Roads of types in no set are
#' ignored.
#'
#' @param potential A polygon `SpatVector`, such as a generator potential layer.
#' @param roads `NULL` or a line `SpatVector` with a column `type` (the
#'   effective type in the year, from [statusAt()]). Projected to the CRS of
#'   `potential` when they differ.
#' @inheritParams validateAccessWeights
#' @return A `data.table`, one row per polygon of `potential`: `band` (the row
#'   number in the validated table), `roadTypes` (the set), `minKm`, `maxKm`,
#'   `weight` and `distanceKm` (to the nearest road of that set).
#' @export
accessPolygonBands <- function(potential, roads, weights,
                               types = registry("disturbanceTypes")) {
  w <- validateAccessWeights(weights, types)
  checkAccessLayers(potential, roads, "accessPolygonBands")
  polygonBands(potential, roads, w)
}

#' Access weight of each potential polygon
#'
#' The weight of each polygon's band ([accessPolygonBands()]): the largest
#' over the road-type sets.
#'
#' @inheritParams accessPolygonBands
#' @return A numeric vector, one weight per polygon of `potential`.
#' @export
accessPolygonWeights <- function(potential, roads, weights,
                                 types = registry("disturbanceTypes")) {
  accessPolygonBands(potential, roads, weights, types)$weight
}

#' Access bands of a potential layer and their draw probabilities
#'
#' One row per band, that is per row of the weights table, with the polygons
#' whose band it is ([accessPolygonBands()]). Rows of equal weight stay
#' separate bands. A band's **available area** is the area of the union of its
#' polygons of the highest base rank present anywhere in the layer (overlaps
#' count once, as the generator dissolves polygons of one rank; areas are
#' planar in the layer's CRS, as the generator measures them), so the draw
#' only redistributes siting within the ground the generator would have used:
#' a band holding none of the top rank is never drawn. The probability of a
#' band is its weight times its available area, over the sum of these over the
#' bands with both above 0 (normalised jointly in log space, so extreme weights
#' or areas stay finite and never erase a drawable band). Invalid polygons, such
#' as self-intersecting rings, are repaired with [terra::makeValid()] before the
#' union; the repair is used for areas only.
#'
#' The base rank is `PotentialBase` when the layer has it (a layer returned by
#' [accessBandDraw()]), else `Potential`.
#'
#' @inheritParams accessPolygonBands
#' @return A `data.table`, one row per band in the order of
#'   [validateAccessWeights()]: `band`, `roadTypes` (the set), `minKm`, `maxKm`,
#'   `weight`, `nPolygons`, `areaM2` (union of the band's polygons),
#'   `availableAreaM2` and `probability` (all 0 when no band has a weight above
#'   0 and available area).
#' @export
accessBandTable <- function(potential, roads, weights, types = registry("disturbanceTypes")) {
  w <- validateAccessWeights(weights, types)
  checkAccessLayers(potential, roads, "accessBandTable")
  bandTable(potential, polygonBands(potential, roads, w), w,
            baseRank(potential, "accessBandTable"))
}

#' Draw an access band and rank its top-rank ground first
#'
#' The access-weighted potential seam, one generator step at a time. It assigns
#' each polygon of a potential layer an access band ([accessPolygonBands()]),
#' draws one band with probability proportional to its weight times its
#' available area ([accessBandTable()]), and returns the layer with the drawn
#' band's polygons **of the global top base rank** ranked above every other
#' polygon: `Potential = PotentialBase + 1` for them and `Potential =
#' PotentialBase` for every other polygon, in or out of the band. Lower-ranked
#' polygons of the band are not promoted, so once the band's top-rank ground is
#' used, the generator falls back through its ordinary rank order (free
#' top-rank ground elsewhere before lower ranks). The base rank is kept in
#' `PotentialBase` and used by later calls, so offsets never stack.
#'
#' Limits:
#' * The seam is off unless a caller passes a weights table. It moves siting
#'   only; it does not model induced development (roads built to reach new
#'   sites). One draw per step gives few draws per replicate, so the effect is
#'   noisy across replicates.
#' * It suits origins the generator sites by rank order. Origins sited by
#'   probability (the generator's `siteSelectionAsDistributing`) look up
#'   weights by `Potential` value, which the promotion changes; callers must
#'   not reweight layers those origins use.
#' * When no band has a weight above 0 and available area, the base ranking is
#'   returned, with a message. When the top base rank plus 1 is not
#'   representable as a larger number (ranks beyond about 1e15), it stops.
#'
#' @inheritParams accessPolygonBands
#' @param seed A single seed, usually `streamSeed(runSeed, "accessBand")`.
#' @param step A single whole number at least 1: the draw is the `step`-th
#'   uniform of the stream started by `seed`, so successive generator steps of
#'   a run get independent draws from one stream. Pass the generator step index
#'   within the run. The caller's random state is left as it was
#'   ([withStream()]).
#' @return `potential` with `Potential` set as above and `PotentialBase` added
#'   (or kept).
#' @export
accessBandDraw <- function(potential, roads, weights, seed, step = 1L,
                           types = registry("disturbanceTypes")) {
  fail <- function(...) stop("accessBandDraw: ", ..., call. = FALSE)
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed != round(seed)) {
    fail("seed must be a single whole number")
  }
  if (!is.numeric(step) || length(step) != 1L || !is.finite(step) || step < 1 ||
      step != round(step)) {
    fail("step must be a single whole number at least 1")
  }
  w <- validateAccessWeights(weights, types)
  checkAccessLayers(potential, roads, "accessBandDraw")
  base <- baseRank(potential, "accessBandDraw")
  potential$PotentialBase <- base
  potential$Potential <- base
  if (!nrow(potential)) return(potential)
  top <- max(base)
  if (!(top + 1 > top)) {
    fail("the top base rank ", format(top), " is out of the supported range: ",
         "top + 1 is not a larger number, so a promotion cannot clear it")
  }
  pb <- polygonBands(potential, roads, w)
  tab <- bandTable(potential, pb, w, base)
  if (sum(tab$probability) == 0) {
    message("accessBandDraw: no band has a weight above 0 and area of the top rank; ",
            "the base ranking is kept")
    return(potential)
  }
  u <- withStream(seed, stats::runif(step))[step]
  hit <- which(cumsum(tab$probability) >= u)[1L]
  if (is.na(hit)) hit <- max(which(tab$probability > 0))
  promote <- pb$band == tab$band[hit] & base == top
  potential$Potential <- base + ifelse(promote, 1, 0)
  potential
}

# Checks shared by the access functions.
checkAccessLayers <- function(potential, roads, caller) {
  fail <- function(...) stop(caller, ": ", ..., call. = FALSE)
  if (!inherits(potential, "SpatVector") || terra::geomtype(potential) != "polygons") {
    fail("potential must be a polygon SpatVector")
  }
  if (!nzchar(terra::crs(potential))) fail("potential has no CRS")
  if (!is.null(roads)) {
    if (!inherits(roads, "SpatVector") || (nrow(roads) && terra::geomtype(roads) != "lines")) {
      fail("roads must be NULL or a line SpatVector")
    }
    if (!"type" %in% names(roads)) fail("roads must have a column type")
    if (nrow(roads) && !nzchar(terra::crs(roads))) fail("roads has no CRS")
  }
  invisible(TRUE)
}

# The base rank: PotentialBase when present, else Potential.
baseRank <- function(potential, caller) {
  col <- if ("PotentialBase" %in% names(potential)) "PotentialBase" else "Potential"
  if (!col %in% names(potential)) stop(caller, ": potential must have a column Potential", call. = FALSE)
  b <- potential[[col, drop = TRUE]]
  if (!is.numeric(b) || anyNA(b) || any(!is.finite(b))) {
    stop(caller, ": ", col, " must be finite numbers, never empty", call. = FALSE)
  }
  b
}

# Band of each polygon from a validated weights table: per set, the row the
# distance falls in; across sets, the largest weight, then the nearer road,
# then the first row.
polygonBands <- function(potential, roads, w) {
  n <- nrow(potential)
  if (!n) {
    return(data.table::data.table(band = integer(0), roadTypes = character(0), minKm = numeric(0),
                                  maxKm = numeric(0), weight = numeric(0), distanceKm = numeric(0)))
  }
  if (!is.null(roads) && nrow(roads) && !terra::same.crs(roads, potential)) {
    roads <- terra::project(roads, potential)
  }
  sets <- unique(w$set)
  cand <- lapply(sets, function(s) {
    b <- w[w$set == s]
    members <- strsplit(s, "|", fixed = TRUE)[[1]]
    r <- if (is.null(roads) || !nrow(roads)) NULL else roads[roads$type %in% members]
    d <- if (is.null(r) || !nrow(r)) {
      rep(Inf, n)
    } else {
      as.vector(terra::distance(potential, terra::aggregate(r))) / 1000
    }
    # Bands start at 0 and end at Inf, so every distance has a row.
    k <- findInterval(d, b$minKm)
    data.table::data.table(poly = seq_len(n), band = b$band[k], weight = b$weight[k],
                           distanceKm = d)
  })
  cand <- data.table::rbindlist(cand)
  data.table::setorderv(cand, c("poly", "weight", "distanceKm", "band"), order = c(1L, -1L, 1L, 1L))
  best <- cand[!duplicated(cand$poly)]
  out <- data.table::data.table(band = best$band, roadTypes = w$set[best$band],
                                minKm = w$minKm[best$band], maxKm = w$maxKm[best$band],
                                weight = best$weight, distanceKm = best$distanceKm)
  out[]
}

# Invalid polygons (such as self-intersecting rings) repaired with
# terra::makeValid(), so the union does not fail. Only for area: the returned
# layer keeps its own geometry.
repairPolygons <- function(potential) {
  if (all(terra::is.valid(potential))) return(potential)
  fixed <- terra::makeValid(potential)
  if (nrow(fixed) != nrow(potential)) {
    stop("access bands: terra::makeValid() changed the number of polygons (",
         nrow(potential), " to ", nrow(fixed), ")", call. = FALSE)
  }
  fixed
}

# Union of some polygons of a layer as one geometry (NULL when none).
unionOf <- function(potential, idx) {
  if (!length(idx)) return(NULL)
  x <- potential[idx]
  if (length(idx) > 1L) x <- terra::aggregate(x, dissolve = TRUE)
  x
}

# One row per band (row of the validated table), in table order. Union areas
# are planar in the layer CRS, as the generator measures them
# (rankWeights.R uses transform = FALSE).
bandTable <- function(potential, pb, w, base) {
  top <- base == max(base)
  potential <- repairPolygons(potential)
  geoms <- list()
  key <- character(0)
  for (k in w$band) {
    inBand <- which(pb$band == k)
    for (what in c("area", "avail")) {
      idx <- if (what == "area") inBand else inBand[top[inBand]]
      g <- unionOf(potential, idx)
      if (!is.null(g)) {
        terra::values(g) <- NULL
        geoms[[length(geoms) + 1L]] <- g
        key <- c(key, paste(what, k))
      }
    }
  }
  areas <- if (length(geoms)) terra::expanse(do.call(rbind, geoms), unit = "m", transform = FALSE) else numeric(0)
  areaOf <- function(what) {
    v <- areas[match(paste(what, w$band), key)]
    ifelse(is.na(v), 0, v)
  }
  tab <- data.table::data.table(band = w$band, roadTypes = w$set, minKm = w$minKm,
                                maxKm = w$maxKm, weight = w$weight,
                                nPolygons = tabulate(pb$band, nbins = nrow(w)),
                                areaM2 = areaOf("area"), availableAreaM2 = areaOf("avail"))
  # Only rows with a weight and available area above 0 can be drawn. Their
  # scores are normalised jointly in log space, so no row's extreme weight or
  # area (drawable or not) can overflow or erase another.
  ok <- tab$weight > 0 & tab$availableAreaM2 > 0
  p <- numeric(nrow(tab))
  if (any(ok)) {
    ls <- log(tab$weight[ok]) + log(tab$availableAreaM2[ok])
    e <- exp(ls - max(ls))
    p[ok] <- e / sum(e)
  }
  tab[, probability := p]
  tab[]
}
