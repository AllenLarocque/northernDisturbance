# Access-weighted potential: a seam that lets road access shift where the
# anthroDisturbance_Generator sites new disturbance. Off unless a caller passes
# a weights table. Induced development (new roads built because of new sites)
# is not modelled here.
#
# The generator reads `Potential` as a rank: every site of a step goes to the
# top-ranked polygons that can take it. Multiplying `Potential` by a weight
# would therefore be a hard mask, not a decay. The seam instead draws one
# access band per step, with probability proportional to its weight times its
# available area, and ranks that band top.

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
#'   0 and are contiguous: no gaps, no overlaps. The last band may end at `Inf`;
#'   if it ends before, a polygon farther away gets weight 0 from that set.
#' * `weight`: a finite number at least 0.
#' * `source`: where the weight comes from (may be empty).
#' * `evidence`: why the weight has this value; never empty (an assumption is
#'   stated as one).
#'
#' @param weights A `data.frame` (for example read from
#'   `config/accessWeights/<name>.csv`).
#' @param types A disturbanceTypes registry (see [registry()]).
#' @return Invisibly, the table as a `data.table` with a column `set` (the
#'   sorted types of the row joined by `|`), ordered by set and `minKm`. Stops,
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
  parts <- lapply(strsplit(w$roadTypes, "|", fixed = TRUE), function(p) sort(unique(trimws(p))))
  if (any(vapply(parts, function(p) !length(p) || any(!nzchar(p)), logical(1)))) {
    fail("roadTypes has an empty type in row(s) ",
         paste(which(vapply(parts, function(p) !length(p) || any(!nzchar(p)), logical(1))),
               collapse = ", "))
  }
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
  }
  invisible(w[])
}

#' Access weight of each potential polygon
#'
#' For each set of road types in `weights` (see [validateAccessWeights()]),
#' the distance from each polygon to the nearest road of that set (0 where a
#' road touches or crosses it; infinite where the set has no road) falls in one
#' band and takes its weight. A polygon's weight is the largest over the sets.
#' Roads of types in no set are ignored.
#'
#' @param potential A polygon `SpatVector`, such as a generator potential layer.
#' @param roads `NULL` or a line `SpatVector` with a column `type` (the
#'   effective type in the year, from [statusAt()]). Projected to the CRS of
#'   `potential` when they differ.
#' @inheritParams validateAccessWeights
#' @return A numeric vector, one weight per polygon of `potential`.
#' @export
accessPolygonWeights <- function(potential, roads, weights,
                                 types = registry("disturbanceTypes")) {
  w <- validateAccessWeights(weights, types)
  checkAccessLayers(potential, roads, "accessPolygonWeights")
  polygonWeights(potential, roads, w)
}

#' Access bands of a potential layer and their draw probabilities
#'
#' Groups the polygons of `potential` by their access weight
#' ([accessPolygonWeights()]): a band is the polygons that share a weight. Its
#' **available area** is the area, within the band, of the highest base rank
#' present anywhere in the layer, so the draw only redistributes siting within
#' the ground the generator would have used: a band holding none of the top rank
#' is never drawn. The probability of a band is its weight times its available
#' area, over the sum of these.
#'
#' The base rank is `PotentialBase` when the layer has it (a layer returned by
#' [accessBandDraw()]), else `Potential`.
#'
#' @inheritParams accessPolygonWeights
#' @return A `data.table`, one row per band in decreasing weight: `weight`,
#'   `nPolygons`, `areaM2`, `availableAreaM2` and `probability` (all 0 when no
#'   band has a weight above 0 and available area).
#' @export
accessBandTable <- function(potential, roads, weights, types = registry("disturbanceTypes")) {
  w <- validateAccessWeights(weights, types)
  checkAccessLayers(potential, roads, "accessBandTable")
  bandTable(potential, polygonWeights(potential, roads, w), baseRank(potential, "accessBandTable"))
}

#' Draw an access band and rank it top
#'
#' The access-weighted potential seam, one generator step at a time. It assigns
#' each polygon of a potential layer an access band ([accessPolygonWeights()]),
#' draws one band with probability proportional to its weight times its
#' available area ([accessBandTable()]), and returns the layer with that band
#' ranked top: `Potential = PotentialBase + offset` in the band, where the
#' offset puts every polygon of the band above every polygon outside it, and
#' `Potential = PotentialBase` elsewhere. Order within the band is preserved.
#' The base rank is kept in `PotentialBase` and used by later calls, so
#' offsets never stack.
#'
#' The seam is off unless a caller passes a weights table. It moves siting
#' only; it does not model induced development (roads built to reach new
#' sites). One draw per step gives few draws per replicate, so the effect is
#' noisy across replicates.
#'
#' When no band has a weight above 0 and available area, the base ranking is
#' returned, with a message.
#'
#' @inheritParams accessPolygonWeights
#' @param seed A single seed, usually `streamSeed(runSeed, "accessBand")`.
#' @param step A single whole number at least 1: the draw is the `step`-th
#'   uniform of the stream started by `seed`, so successive generator steps of
#'   a run get independent draws from one stream. The caller's random state is
#'   left as it was ([withStream()]).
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
  pw <- polygonWeights(potential, roads, w)
  tab <- bandTable(potential, pw, base)
  if (sum(tab$probability) == 0) {
    message("accessBandDraw: no band has a weight above 0 and area of the top rank; ",
            "the base ranking is kept")
    return(potential)
  }
  u <- withStream(seed, stats::runif(step))[step]
  drawn <- tab$weight[which(cumsum(tab$probability) >= u)[1L]]
  if (is.na(drawn)) drawn <- tab$weight[max(which(tab$probability > 0))]
  offset <- max(base) - min(base) + 1
  potential$Potential <- base + ifelse(pw == drawn, offset, 0)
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

# Weight of each polygon from a validated weights table.
polygonWeights <- function(potential, roads, w) {
  n <- nrow(potential)
  out <- numeric(n)
  if (!n) return(out)
  if (!is.null(roads) && nrow(roads) && !terra::same.crs(roads, potential)) {
    roads <- terra::project(roads, potential)
  }
  for (s in unique(w$set)) {
    b <- w[w$set == s]
    members <- strsplit(s, "|", fixed = TRUE)[[1]]
    r <- if (is.null(roads) || !nrow(roads)) NULL else roads[roads$type %in% members]
    d <- if (is.null(r) || !nrow(r)) {
      rep(Inf, n)
    } else {
      as.vector(terra::distance(potential, terra::aggregate(r))) / 1000
    }
    k <- findInterval(d, b$minKm)
    inBand <- k >= 1L & (d < b$maxKm[pmax(k, 1L)] | (is.infinite(d) & is.infinite(b$maxKm[pmax(k, 1L)])))
    ws <- ifelse(inBand, b$weight[pmax(k, 1L)], 0)
    out <- pmax(out, ws)
  }
  out
}

# One row per band (polygons sharing a weight), in decreasing weight.
bandTable <- function(potential, pw, base) {
  if (!nrow(potential)) {
    return(data.table::data.table(weight = numeric(0), nPolygons = integer(0), areaM2 = numeric(0),
                                  availableAreaM2 = numeric(0), probability = numeric(0)))
  }
  area <- terra::expanse(potential, unit = "m")
  top <- base == max(base)
  dt <- data.table::data.table(weight = pw, area = area, top = top)
  tab <- dt[, list(nPolygons = .N, areaM2 = sum(area), availableAreaM2 = sum(area[top])),
            by = "weight"]
  data.table::setorderv(tab, "weight", order = -1L)
  score <- tab$weight * tab$availableAreaM2
  tab[, probability := if (sum(score) > 0) score / sum(score) else 0]
  tab[]
}
