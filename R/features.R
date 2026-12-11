# data.table syntax is used on attribute tables inside this namespace.
.datatable.aware <- TRUE

# The CRS of every geometry set.
featureCRS <- "ESRI:102002"

# Geometry set name for each terra geometry type.
geomSets <- c(lines = "lines", polygons = "polygons", points = "points")

#' Feature attribute schema
#'
#' The columns of the attribute table of a `disturbanceFeatures` object, in
#' order, with the R class of each.
#'
#' `yearBasis` says what `yearOn` is: `onset` (the source's primary date
#' field), `detection` (its fallback field, such as `HDYR`), `vintage` (the
#' vintage of a snapshot layer) or `NA` (simulated and scenario features, and
#' adapters that do not record it).
#'
#' @return A named character vector: column name to R class.
#' @export
featureColumns <- function() {
  c(
    featureID = "character", type = "character", sourceType = "character",
    status = "character", yearOn = "integer", yearOff = "integer",
    season = "character", widthM = "numeric", areaHa = "numeric",
    recovery = "numeric", origin = "character", originModule = "character",
    source = "character", sourceID = "character", sourceDate = "character",
    yearBasis = "character", jurisdiction = "character"
  )
}

#' Feature status vocabulary
#'
#' @return A character vector of the six allowed values of `status`.
#' @export
statusLevels <- function() {
  c("proposed", "authorized", "active", "inactive", "recovered", "removed")
}

#' Feature season vocabulary
#'
#' @return A character vector of the allowed values of `season`.
#' @export
seasonLevels <- function() {
  c("allYear", "winter")
}

# Brings a feature object made before `yearBasis` existed to the current
# schema (a character NA basis; every other column untouched). Anything else
# is returned as it is, for validateFeatures() to judge.
upgradeFeatures <- function(x) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  cols <- names(featureColumns())
  a <- x$attr
  if (data.table::is.data.table(a) && identical(names(a), setdiff(cols, "yearBasis"))) {
    a <- data.table::copy(a)
    data.table::set(a, j = "yearBasis", value = NA_character_)
    data.table::setcolorder(a, cols)
    x$attr <- a
  }
  x
}

# A 0-row attribute table with every schema column at its class.
emptyAttr <- function() {
  cols <- featureColumns()
  data.table::as.data.table(lapply(cols, function(cl) vector(cl, 0L)))
}

# An empty geometry set with a single featureID column in featureCRS.
# terra reports geomtype() "none" for an empty SpatVector of any type.
emptyGeom <- function(type) {
  v <- terra::vect(matrix(numeric(0), ncol = 2), type = type, crs = featureCRS)
  terra::values(v) <- data.frame(featureID = character(0))
  v
}

#' Create an empty set of disturbance features
#'
#' A `disturbanceFeatures` object holds one attribute table and three geometry
#' sets (lines, polygons, points) joined by `featureID`. Use the accessor
#' functions ([addFeatures()], [setStatus()], [queryFeatures()],
#' [featureGeoms()]) rather than the internals.
#'
#' @return A `disturbanceFeatures` object with no features: a list of `attr`
#'   (a 0-row `data.table` with the columns of [featureColumns()]) and `lines`,
#'   `polygons` and `points` (empty `SpatVector`s in `ESRI:102002`, each with a
#'   single `featureID` column).
#' @export
newFeatures <- function() {
  structure(
    list(
      attr = emptyAttr(),
      lines = emptyGeom("lines"),
      polygons = emptyGeom("polygons"),
      points = emptyGeom("points")
    ),
    class = "disturbanceFeatures"
  )
}

#' Add features
#'
#' Appends attribute rows and their geometry. Each geometry is routed to the
#' `lines`, `polygons` or `points` set by [terra::geomtype()]. Schema columns
#' missing from `attr` are filled with `NA` of the right class. The result is
#' checked with [validateFeatures()].
#'
#' @param x A `disturbanceFeatures` object.
#' @param attr A `data.frame` of attribute rows; its columns must be in
#'   [featureColumns()] and of the class given there.
#' @param geom A `SpatVector` in `ESRI:102002` with a `featureID` column; other
#'   columns are dropped.
#' @return `x` with the features appended.
#' @export
addFeatures <- function(x, attr, geom) {
  stopifnot(inherits(x, "disturbanceFeatures"), is.data.frame(attr),
            inherits(geom, "SpatVector"))
  x <- upgradeFeatures(x)
  cols <- featureColumns()
  attr <- data.table::as.data.table(attr)
  extra <- setdiff(names(attr), names(cols))
  if (length(extra)) {
    stop("addFeatures: columns not in the schema: ", paste(extra, collapse = ", "),
         call. = FALSE)
  }
  wrong <- names(attr)[vapply(names(attr), function(nm) {
    !hasColumnClass(attr[[nm]], cols[[nm]]) && !allNALogical(attr[[nm]])
  }, logical(1))]
  if (length(wrong)) {
    stop("addFeatures: column class: ",
         paste0(wrong, " should be ", cols[wrong], collapse = "; "), call. = FALSE)
  }
  # Omitted columns and all-NA logical columns become typed NA; integer
  # values in a numeric column become double.
  for (nm in names(cols)) {
    if (!nm %in% names(attr) || allNALogical(attr[[nm]])) {
      data.table::set(attr, j = nm, value = vector(cols[[nm]], 1L)[rep(NA, nrow(attr))])
    } else if (cols[[nm]] == "numeric") {
      data.table::set(attr, j = nm, value = as.double(attr[[nm]]))
    }
  }
  data.table::setcolorder(attr, names(cols))

  if (!"featureID" %in% names(geom)) {
    stop("addFeatures: geom has no featureID column", call. = FALSE)
  }
  if (nrow(geom) > 0L && !terra::same.crs(geom, featureCRS)) {
    stop("addFeatures: crs of geom is not ", featureCRS, call. = FALSE)
  }
  geom <- geom[, "featureID"]
  geom$featureID <- as.character(geom$featureID)

  out <- x
  out$attr <- rbind(x$attr, attr)
  if (nrow(geom) > 0L) {
    gt <- terra::geomtype(geom)
    if (!gt %in% names(geomSets)) {
      stop("addFeatures: unsupported geometry type: ", gt, call. = FALSE)
    }
    out[[geomSets[[gt]]]] <- rbind(x[[geomSets[[gt]]]], geom)
  }
  validateFeatures(out)
}

#' Change the status of features
#'
#' @param x A `disturbanceFeatures` object.
#' @param featureID Character vector of feature IDs to change.
#' @param status One value of [statusLevels()].
#' @param year Integer year of the change. Required for `removed` and
#'   `recovered`, which set `yearOff` to `year`; otherwise unused.
#' @return `x` with `status` and `yearOff` updated: `removed` and `recovered`
#'   set `yearOff` to `year`; every other status clears it to `NA`.
#' @export
setStatus <- function(x, featureID, status, year) {
  x <- upgradeFeatures(x)
  if (length(status) != 1L || !status %in% statusLevels()) {
    stop("setStatus: status must be one of ",
         paste(statusLevels(), collapse = ", "), call. = FALSE)
  }
  ids <- as.character(featureID)
  unknown <- setdiff(ids, x$attr$featureID)
  if (length(unknown)) {
    stop("setStatus: unknown featureID: ", idList(unknown), call. = FALSE)
  }
  attr <- data.table::copy(x$attr)
  rows <- which(attr$featureID %in% ids)
  data.table::set(attr, i = rows, j = "status", value = status)
  if (status %in% c("removed", "recovered")) {
    if (missing(year) || !is.numeric(year) || length(year) != 1L ||
        is.na(year) || year != round(year)) {
      stop("setStatus: a single whole year is required for status ", status,
           call. = FALSE)
    }
    data.table::set(attr, i = rows, j = "yearOff", value = as.integer(year))
  } else {
    data.table::set(attr, i = rows, j = "yearOff", value = NA_integer_)
  }
  x$attr <- attr
  validateFeatures(x)
}

#' Select features
#'
#' Keeps the features matching every supplied filter. `NULL` means no filter.
#'
#' @param x A `disturbanceFeatures` object.
#' @param type,status,featureID Character vectors of values to keep.
#' @return A `disturbanceFeatures` object with the matching attribute rows and
#'   their geometry.
#' @export
queryFeatures <- function(x, type = NULL, status = NULL, featureID = NULL) {
  x <- upgradeFeatures(x)
  keep <- rep(TRUE, nrow(x$attr))
  if (!is.null(type)) keep <- keep & x$attr$type %in% type
  if (!is.null(status)) keep <- keep & x$attr$status %in% status
  if (!is.null(featureID)) keep <- keep & x$attr$featureID %in% featureID
  ids <- x$attr$featureID[keep]
  x$attr <- x$attr[keep]
  for (set in geomSets) {
    g <- x[[set]]
    x[[set]] <- g[g$featureID %in% ids, ]
  }
  x
}

#' All feature geometry with attributes
#'
#' Combines the geometry sets into one `SpatVector` and joins the attribute
#' table on `featureID`. A `SpatVector` holds a single geometry type, so the
#' features must all be lines, all polygons or all points: select them first
#' with [queryFeatures()] if needed.
#'
#' @param x A `disturbanceFeatures` object.
#' @return A `SpatVector` in `ESRI:102002` with the columns of
#'   [featureColumns()]. With no features it has 0 rows.
#' @export
featureGeoms <- function(x) {
  x <- upgradeFeatures(x)
  sets <- Filter(function(g) nrow(g) > 0L, x[geomSets])
  if (length(sets) > 1L) {
    stop("featureGeoms: features of more than one geometry type (",
         paste(names(sets), collapse = ", "), "); a SpatVector holds one ",
         "geometry type, so select one with queryFeatures() first", call. = FALSE)
  }
  g <- if (length(sets)) sets[[1]] else x$polygons
  terra::values(g) <- as.data.frame(x$attr[match(g$featureID, x$attr$featureID)])
  g
}

# TRUE if a column holds the schema class. Integer is accepted for numeric.
hasColumnClass <- function(col, cl) {
  switch(cl,
    character = is.character(col),
    integer = is.integer(col),
    numeric = is.double(col) || is.integer(col),
    logical = is.logical(col),
    FALSE
  )
}

# TRUE for a logical column of NA only (what data.frame(x = NA) gives).
allNALogical <- function(col) is.logical(col) && all(is.na(col))

# Up to 10 IDs, with a count of the rest.
idList <- function(ids, max = 10L) {
  ids <- unique(ids)
  out <- paste(utils::head(ids, max), collapse = ", ")
  if (length(ids) > max) out <- paste0(out, " and ", length(ids) - max, " more")
  out
}
