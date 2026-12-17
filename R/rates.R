# Observed disturbance rates in the generator's units: accountedArea() (the one
# implementation of the generator's area accounting) and observedRates().

# The classes ("<dataName>/<dataClass>") the generator only connects to existing
# disturbance: they have no rate of their own.
connectingClasses <- "roads/roads"

# Area in m2 of each row, in the vector's own (projected) CRS, as the generator
# measures it (`transform = FALSE`).
rowAreaM2 <- function(v) {
  if (!nrow(v)) return(numeric(0))
  as.numeric(terra::expanse(v, unit = "m", transform = FALSE))
}

# Groups the rows of `v` by `f` (an integer per row) into one geometry per value
# of f, and returns the area in m2 of each of `n` groups (0 if absent).
groupAreaM2 <- function(v, f, n) {
  out <- numeric(n)
  if (!nrow(v)) return(out)
  terra::values(v) <- data.frame(.f = f, stringsAsFactors = FALSE)
  if (anyDuplicated(f)) v <- terra::aggregate(v, by = ".f")
  out[v$.f] <- rowAreaM2(v)
  out
}

#' Area added by new disturbance features, as the generator accounts it
#'
#' The one implementation of the generator's area accounting, used by
#' [observedRates()] and by the connector's log and calibration. It mirrors the
#' mine accumulator of anthroDisturbance_Generator
#' (`R/generateDisturbancesShp.R:1512-1519`), which runs once per placed
#' feature:
#'
#' * `buffered`: each new feature is buffered by `bufferM`, clipped to the study
#'   area and dissolved within itself; its area is taken and the areas are
#'   **summed across features**. Overlap between different new features is
#'   therefore counted once per feature, and older features are not subtracted.
#' * `footprint`: the sum of the raw feature areas, **not clipped** (the
#'   generator does not clip at that site). Polygons only.
#'
#' `unionKm2` is the clipped union of all the new features' buffers (or
#' footprints) in the group. It is published beside `accountedKm2` so the
#' overlap can be read; it is never the rate.
#'
#' The generator's seismic path (a union across iterations, `clusterLines`) is
#' not mirrored: a `dataName` of `seismic` stops the call.
#'
#' A feature is a row of `newFeatures`, or the rows that share a `featureID`.
#' `buffered` dissolves the buffers of one feature's rows together; `footprint`
#' sums the raw row areas of the feature (overlapping rows count twice), while
#' `unionKm2` is always the clipped geometric union.
#'
#' Differences from the generator, for the comparison in Task 2a:
#' * A buffer wholly outside the study area counts 0. The generator's
#'   `clipToStudyArea` falls back to `terra::crop` when the intersection is empty
#'   or errors; if that also throws, it keeps the raw buffer. An empty or failed
#'   intersection here gives 0 (or propagates the error). The two differ only in
#'   that error path.
#' * Areas are measured in `ESRI:102002`, both inputs being projected to it when
#'   they are in another CRS. The generator measures in its own raster CRS, so
#'   compare the two in the same projection.
#'
#' @param newFeatures A `SpatVector`: the new features, one per row.
#' @param studyArea A polygon `SpatVector`.
#' @param accounting `"footprint"` or `"buffered"`.
#' @param bufferM The buffer width in metres (`buffered` only); the generator's
#'   is 500.
#' @param by `NULL`, or names of columns of `newFeatures` to report by. The
#'   values must be the same for every row of a feature.
#' @return A `data.table` of the `by` columns (if any), `accountedKm2` and
#'   `unionKm2`. With `by = NULL` it has one row.
#' @export
accountedArea <- function(newFeatures, studyArea, accounting = c("footprint", "buffered"),
                          bufferM = 500, by = NULL) {
  fail <- function(...) stop("accountedArea: ", ..., call. = FALSE)
  accounting <- checkAccounting(accounting, "accountedArea")
  if (!inherits(newFeatures, "SpatVector")) fail("newFeatures must be a SpatVector")
  if (!inherits(studyArea, "SpatVector") || terra::geomtype(studyArea) != "polygons") {
    fail("studyArea must be a polygon SpatVector")
  }
  if (!is.numeric(bufferM) || length(bufferM) != 1L || !is.finite(bufferM) || bufferM <= 0) {
    fail("bufferM must be a single positive number of metres")
  }
  vals <- as.data.frame(newFeatures)
  if (!is.null(by) && (!is.character(by) || anyNA(by) || !all(by %in% names(vals)))) {
    fail("by must be NULL or names of columns of newFeatures; missing: ",
         paste(setdiff(by, names(vals)), collapse = ", "))
  }
  if ("dataName" %in% names(vals) && any(vals$dataName %in% "seismic")) {
    fail("a seismic dataName is not supported: the generator's seismic accounting is a ",
         "union across iterations (clusterLines), which is not mirrored; CIMP does not ",
         "schedule seismic")
  }
  n <- nrow(newFeatures)
  if (n && accounting == "footprint" && terra::geomtype(newFeatures) != "polygons") {
    fail("footprint accounting needs polygons, not ", terra::geomtype(newFeatures),
         "; use accounting = \"buffered\"")
  }
  if (!terra::same.crs(studyArea, featureCRS)) studyArea <- terra::project(studyArea, featureCRS)
  area <- terra::aggregate(studyArea)[, 0]
  if (n && !terra::same.crs(newFeatures, featureCRS)) {
    if (!nzchar(terra::crs(newFeatures))) fail("newFeatures has no CRS")
    newFeatures <- terra::project(newFeatures, featureCRS)
  }

  fid <- if ("featureID" %in% names(vals)) as.character(vals$featureID) else as.character(seq_len(n))
  if (anyNA(fid)) fail("featureID has missing values")
  feat <- match(fid, unique(fid))
  nf <- max(feat, 0L)
  first <- !duplicated(feat)
  grp <- if (is.null(by)) rep(1L, nf) else {
    key <- do.call(paste, c(lapply(by, function(b) as.character(vals[[b]])), sep = "\r"))
    if (any(tapply(key, feat, function(k) length(unique(k))) > 1L)) {
      fail("the by columns must be the same for every row of a feature")
    }
    match(key[first], unique(key[first]))
  }
  ng <- if (is.null(by)) 1L else max(grp, 0L)
  grpLabels <- if (is.null(by)) NULL else vals[first, by, drop = FALSE][!duplicated(grp), , drop = FALSE]

  shape <- newFeatures[, 0]
  # Footprint: the raw row areas summed per feature, undissolved and unclipped,
  # as the generator sums them (generateDisturbancesShp.R:1520).
  raw <- if (accounting == "footprint") {
    as.numeric(rowsum(rowAreaM2(shape), feat, reorder = TRUE)[, 1])
  } else NULL
  if (n && accounting == "buffered") shape <- terra::buffer(shape, width = bufferM)
  # Clip to the study area, keeping the feature each piece came from. A feature
  # wholly outside has no piece (terra warns about it; that is not news here).
  clipped <- shape
  pf <- integer(0)
  if (n) {
    shape$.f <- feat
    clipped <- suppressWarnings(terra::intersect(shape[, ".f"], area))
    pf <- if (nrow(clipped)) clipped$.f else integer(0)
  }
  perFeature <- if (accounting == "buffered") groupAreaM2(clipped, pf, nf) else raw
  pieceGrp <- grp[pf]
  accounted <- vapply(seq_len(ng), function(g) sum(perFeature[grp == g]), 0)
  union <- groupAreaM2(clipped, pieceGrp, ng)
  out <- data.table::data.table(accountedKm2 = accounted / 1e6, unionKm2 = union / 1e6)
  if (!is.null(by)) {
    out <- data.table::data.table(data.table::as.data.table(grpLabels), out)
    names(out)[seq_along(by)] <- by
  }
  out
}

# accounting must be one of the two names.
checkAccounting <- function(accounting, caller) {
  ok <- c("footprint", "buffered")
  if (!is.character(accounting) || !length(accounting) || anyNA(accounting) ||
      !all(accounting %in% ok) || (length(accounting) > 1L && !identical(accounting, ok))) {
    stop(caller, ": accounting must be one of ", paste(ok, collapse = ", "), call. = FALSE)
  }
  accounting[1]
}

#' Observed disturbance rates in the generator's units
#'
#' For each generator class (`dataName`, `dataClass` of the `generatorMaps`
#' registry), the **gross added exposure** over `years`: the area of the
#' features that entered in `(years[1], years[2]]`, accounted as the generator
#' accounts it ([accountedArea()]), divided by the study-area area and the
#' number of years, times 100. This is the generator's own target (a percentage
#' of the study area per year), not net change: features removed in the period
#' do not lower it. They are reported as `departedKm2` (their raw footprint).
#'
#' Entry years come from [statusAt()] at `years[2]`. Only features whose date
#' is a true onset count: an observed feature counts when its `yearBasis` is
#' `onset`; a `simulated` or `scenario` feature always counts. An observed
#' feature in the period (or with no entry year) whose `yearBasis` is
#' `detection`, `vintage` or `NA` is excluded and counted. `missingYearShare` is
#' those over every feature of the class that entered in the period or has no
#' entry year (a `proposed` or `authorized` feature that never became active is
#' neither). It is checked against `maxMissingShare` per class, and a larger
#' share stops the call. `note` gives the excluded count per `yearBasis` and the
#' `unionKm2` of the accounted features.
#'
#' `missingYearShare` is the fraction unusable among the candidates selected by
#' their **recorded** dates. A feature whose true onset was in the period but
#' whose recorded date (a detection or vintage year) falls outside it is not a
#' candidate and so is not in the share; the share is a lower bound on the
#' dating problem, and should be confirmed as a gate before it is used for
#' historical calibration. A plan that never became active is not a candidate
#' and its removal is not a departure.
#'
#' A retired ILC record ([adaptILC()]) that starts or ends in the period stops the
#' call if its type has a class in `maps`: GNWT retired it, and why is not known to
#' be a change on the land, so its end may be no departure. Others are left alone.
#' Taking these records out does not repair the rate, because a Current record on
#' the same site often starts only when the retired one ends. Features saved from an
#' older [adaptILC()] have an end year on Current records too and may stop the call:
#' adapt the layers again.
#'
#' Connecting classes (roads) have no rate: `disturbanceRate`,
#' `addedKm2PerYear` and `meanSiteKm2` are `NA`; `nNewSites`, `missingYearShare`
#' and `note` are still reported. `nNewSites` and `meanSiteKm2` (mean raw
#' footprint of the counted features) support the choice of rate bounds.
#' Which classes are connecting is a constant (`roads/roads`) until a second
#' connecting class exists; then the purpose belongs in the registry.
#'
#' @param x A `disturbanceFeatures` object.
#' @param studyArea A polygon `SpatVector`.
#' @param years Two whole years, `years[1] < years[2]`: the period is
#'   `(years[1], years[2]]`.
#' @param accounting `"footprint"` or `"buffered"` (see [accountedArea()]).
#' @param bufferM Buffer width in metres for `buffered`; the generator's is 500.
#' @param maps A generatorMaps registry (see [registry()]). Required.
#' @param types A disturbanceTypes registry (see [registry()]). Required.
#' @param maxMissingShare The largest `missingYearShare` allowed, from 0 to 1.
#' @return A `data.table` with one row per class: `dataName`, `dataClass`,
#'   `accounting`, `disturbanceRate` (percent of the study area per year),
#'   `addedKm2PerYear`, `nNewSites`, `meanSiteKm2`, `missingYearShare`,
#'   `departedKm2` and `note`.
#' @export
observedRates <- function(x, studyArea, years, accounting = c("footprint", "buffered"),
                          bufferM = 500, maps, types, maxMissingShare = 0.1) {
  fail <- function(...) stop("observedRates: ", ..., call. = FALSE)
  if (missing(maps)) fail("maps (the generatorMaps registry) is required")
  if (missing(types)) fail("types (the disturbanceTypes registry) is required")
  stopifnot(inherits(x, "disturbanceFeatures"))
  accounting <- checkAccounting(accounting, "observedRates")
  if (!is.numeric(years) || length(years) != 2L || anyNA(years) || years[1] >= years[2]) {
    fail("years must be two whole years, years[1] < years[2]")
  }
  y1 <- checkYear(years[1], "observedRates", "years[1]")
  y2 <- checkYear(years[2], "observedRates", "years[2]")
  if (!is.numeric(maxMissingShare) || length(maxMissingShare) != 1L ||
      is.na(maxMissingShare) || maxMissingShare < 0 || maxMissingShare > 1) {
    fail("maxMissingShare must be a single number from 0 to 1")
  }
  if (!inherits(studyArea, "SpatVector") || terra::geomtype(studyArea) != "polygons") {
    fail("studyArea must be a polygon SpatVector")
  }
  if (!is.data.frame(maps)) fail("maps must be a generatorMaps registry")
  validateRegistry("generatorMaps", maps)
  maps <- data.table::as.data.table(maps)
  if (any(maps$dataName %in% "seismic")) {
    fail("maps has a seismic dataName: the generator's seismic accounting is not mirrored ",
         "(see accountedArea())")
  }
  x <- upgradeFeatures(x)
  if (!terra::same.crs(studyArea, featureCRS)) studyArea <- terra::project(studyArea, featureCRS)
  saKm2 <- sum(rowAreaM2(terra::aggregate(studyArea))) / 1e6
  nYears <- y2 - y1

  a <- x$attr
  st <- statusAt(x, y2, types)
  entry <- st$entryYear
  # Removal year: the first of yearOff and a removed transition.
  tr <- x$transitions
  rem <- rep(NA_integer_, nrow(a))
  if (nrow(tr)) {
    r <- tr[tr$status == "removed"]
    if (nrow(r)) {
      mn <- tapply(r$year, r$featureID, min)
      rem <- as.integer(mn[a$featureID])
    }
  }
  remYear <- pmin(a$yearOff, rem, na.rm = TRUE)
  remYear[is.nan(remYear) | is.infinite(remYear)] <- NA_integer_
  geomOf <- rep(NA_character_, nrow(a))
  for (set in c("lines", "polygons", "points")) {
    geomOf[a$featureID %in% x[[set]]$featureID] <- set
  }
  m <- match(paste(st$type, geomOf), paste(maps$type, maps$geometry))
  cls <- mapClassKey(maps)
  # Never activated: loaded as a plan and with no entry year (even if a later
  # transition cancelled it). Not an onset, not missing, not a departure.
  planned <- a$status %in% c("proposed", "authorized") & is.na(entry)
  # ILC records with an end year, that start or end in the period.
  inPeriod <- function(y) !is.na(y) & y > y1 & y <= y2
  versions <- a$source %in% versionedSources & !is.na(a$yearOff) &
    (inPeriod(entry) | inPeriod(remYear))
  onsetBasis <- !a$origin %in% "observed" | a$yearBasis %in% "onset"

  rows <- lapply(unique(cls), function(k) {
    row1 <- maps[match(k, cls), ]
    geom <- row1$geometry
    inClass <- which(!is.na(m) & cls[m] == k)
    ended <- inClass[versions[inClass]]
    if (length(ended)) {
      fail("class ", k, ": ", length(ended), " ILC record", if (length(ended) > 1L) "s",
           " with an end year start or end in the period. GNWT retired them, and why is not ",
           "known to be a change on the land, so a start or end may be no new site or ",
           "departure. Features from an older adaptILC() have an end year on Current records ",
           "too: this check cannot tell Current from Historic in them, so run adaptILC() again ",
           "on the layers. Features: ", idList(a$featureID[ended]))
    }
    candidate <- inClass[!planned[inClass] & (is.na(entry[inClass]) |
                                                (entry[inClass] > y1 & entry[inClass] <= y2))]
    counted <- candidate[!is.na(entry[candidate]) & onsetBasis[candidate]]
    excluded <- setdiff(candidate, counted)
    share <- if (length(candidate)) length(excluded) / length(candidate) else 0
    if (share > maxMissingShare) {
      lab <- ifelse(is.na(a$yearBasis[excluded]), "NA", a$yearBasis[excluded])
      fail("class ", k, ": ", length(excluded), " of ", length(candidate), " features (",
           format(share, digits = 3), ") have no usable entry year (yearBasis ",
           paste0(names(table(lab)), "=", as.integer(table(lab)), collapse = ", "),
           "), above maxMissingShare ", maxMissingShare, "; the missing-year share is ",
           "too large for a rate. Features: ", idList(a$featureID[excluded]))
    }
    basisNote <- if (length(excluded)) {
      lab <- ifelse(is.na(a$yearBasis[excluded]), "NA", a$yearBasis[excluded])
      paste0(names(table(lab)), "=", as.integer(table(lab)), collapse = ", ")
    } else "none"
    footprint <- function(ids) {
      if (!length(ids)) return(numeric(0))
      if (geom != "polygons") return(rep(NA_real_, length(ids)))
      g <- x[[geom]]
      rowAreaM2(g[match(a$featureID[ids], g$featureID), ]) / 1e6
    }
    departed <- inClass[!planned[inClass] & !is.na(remYear[inClass]) & remYear[inClass] > y1 & remYear[inClass] <= y2]
    departedKm2 <- if (geom == "polygons") sum(footprint(departed)) else NA_real_
    connecting <- k %in% connectingClasses
    km2 <- NA_real_
    union <- NA_real_
    site <- NA_real_
    if (!connecting) {
      if (length(counted)) {
        g <- x[[geom]]
        v <- g[match(a$featureID[counted], g$featureID), "featureID"]
        acc <- accountedArea(v, studyArea, accounting, bufferM)
        km2 <- acc$accountedKm2
        union <- acc$unionKm2
        site <- mean(footprint(counted))
      } else {
        km2 <- 0
        union <- 0
      }
    }
    data.table::data.table(
      dataName = row1$dataName, dataClass = row1$dataClass, accounting = accounting,
      disturbanceRate = if (connecting) NA_real_ else km2 / saKm2 / nYears * 100,
      addedKm2PerYear = if (connecting) NA_real_ else km2 / nYears,
      nNewSites = length(counted), meanSiteKm2 = site, missingYearShare = share,
      departedKm2 = departedKm2,
      note = paste0("excluded by yearBasis: ", basisNote,
                    if (connecting) "; connecting class, no rate" else
                      paste0("; unionKm2=", format(union, digits = 6))))
  })
  data.table::rbindlist(rows)
}
