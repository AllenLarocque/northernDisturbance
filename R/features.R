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
#' `status` is the feature's **baseline status at load**, as its source (or
#' the module that made it) gave it. It is never changed afterwards: later
#' changes are dated rows of the `transitions` table (see [setStatus()]), and
#' the status in a year, recovery included, is derived by [statusAt()]. No
#' derived value (such as a recovery fraction) is stored.
#'
#' `yearOff` is an **observed** removal year from the source; a scheduled
#' removal is a `removed` transition.
#'
#' `yearBasis` says what `yearOn` is: `onset` (the source's primary date
#' field), `detection` (its fallback field, such as `HDYR`), `vintage` (the
#' vintage of a snapshot layer) or `NA` (simulated and scenario features, and
#' adapters that do not record it).
#'
#' `corrected` names the fields of the feature that a correction of its source
#' record set (see [recordCorrections]), `"|"`-separated, such as `"type"`;
#' `NA` for an uncorrected feature. `sourceType` keeps the source's
#' own label, so the two together show what was corrected.
#'
#' @return A named character vector: column name to R class.
#' @export
featureColumns <- function() {
  c(
    featureID = "character", type = "character", sourceType = "character",
    status = "character", yearOn = "integer", yearOff = "integer",
    season = "character", widthM = "numeric", areaHa = "numeric",
    origin = "character", originModule = "character",
    source = "character", sourceID = "character", sourceDate = "character",
    yearBasis = "character", jurisdiction = "character", corrected = "character"
  )
}

# Attribute columns added to the schema after its first version: an object
# without them is upgraded with NA (see upgradeFeatures()).
addedColumns <- c("yearBasis", "corrected")

#' Transition table schema
#'
#' The columns of the `transitions` table of a `disturbanceFeatures` object,
#' in order, with the R class of each. Each row is a dated change of one
#' feature: from `year` on, its status is `status` and, when `type` is not
#' `NA`, its type is `type` (`NA` leaves the type unchanged). `source` says
#' where the change comes from (a scenario, a module, a document). See
#' [setStatus()] and [statusAt()].
#'
#' @return A named character vector: column name to R class.
#' @export
transitionColumns <- function() {
  c(featureID = "character", year = "integer", status = "character",
    type = "character", source = "character")
}

#' Feature status vocabulary
#'
#' @return A character vector of the six allowed values of `status`.
#'   `recovered` is derived by [statusAt()]; a source may load a feature as
#'   recovered, but a transition can never set it.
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

# Brings a feature object of an older schema to the current one, and returns
# any other object unchanged (for validateFeatures() to judge). A legacy
# object is one without a `transitions` component, with a `recovery` column or
# without a column of addedColumns. Before anything is changed, two kinds of legacy row stop
# the call, naming the features (the caller rebuilds them from source):
# * status `recovered` with a `yearOff`: written by the old ageFeatures(), so
#   the yearOff is not an observed removal;
# * status `removed` with a `yearOff` after `yearOn` (or with no `yearOn`):
#   written by the old setStatus(), which overwrote the status, so the feature
#   would read removed in the years before its removal.
# Those checks run only for the older lifecycle representation (no
# transitions, a recovery column, or no yearBasis); an object that only lacks
# `corrected` gets it as NA. Then: an empty transitions table is added, `recovery` is dropped and a
# missing added column becomes NA. Cheap for a current object (no copy).
upgradeFeatures <- function(x) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  if (!is.list(x) || !"attr" %in% names(x)) return(x)
  a <- x$attr
  if (!data.table::is.data.table(a)) return(x)
  cols <- names(featureColumns())
  have <- names(a)
  if (!is.null(x$transitions) && identical(have, cols)) return(x)
  if (anyDuplicated(have) ||
      !setequal(setdiff(have, c("recovery", addedColumns)), setdiff(cols, addedColumns))) {
    return(x)
  }
  # The old lifecycle checks only for the schemas before transitions and
  # yearBasis; an object of that schema that lacks `corrected` only gets it.
  if (is.null(x$transitions) || "recovery" %in% have || !"yearBasis" %in% have) {
    legacyRowStops(a)
  }
  if (is.null(x$transitions)) x$transitions <- emptyTransitions()
  if (identical(have, cols)) return(x)
  a <- data.table::copy(a)
  if ("recovery" %in% have) data.table::set(a, j = "recovery", value = NULL)
  for (nm in setdiff(addedColumns, names(a))) data.table::set(a, j = nm, value = NA_character_)
  data.table::setcolorder(a, cols)
  x$attr <- a
  x
}

# Stops on the rows of a legacy attribute table whose stored status and yearOff
# cannot be told apart from an observed removal (see upgradeFeatures()).
legacyRowStops <- function(a) {
  aged <- a$status %in% "recovered" & !is.na(a$yearOff)
  if (any(aged)) {
    stop("upgradeFeatures: legacy features stored as recovered with a yearOff by the old ",
         "ageFeatures() (", sum(aged), " features): ", idList(a$featureID[aged]),
         "; their yearOff is not an observed removal and their status is now ",
         "derived by statusAt(): rebuild them from their source", call. = FALSE)
  }
  lost <- a$status %in% "removed" & !is.na(a$yearOff) &
    (is.na(a$yearOn) | a$yearOff > a$yearOn)
  if (any(lost)) {
    stop("upgradeFeatures: legacy features stored as removed with a yearOff by the old ",
         "setStatus() (", sum(lost), " features): ", idList(a$featureID[lost]),
         "; they would read removed before their removal year: rebuild them from their ",
         "source (a scheduled removal is now a removed transition)", call. = FALSE)
  }
  invisible(TRUE)
}

# A 0-row attribute table with every schema column at its class.
emptyAttr <- function() {
  cols <- featureColumns()
  data.table::as.data.table(lapply(cols, function(cl) vector(cl, 0L)))
}

# A 0-row transitions table.
emptyTransitions <- function() {
  data.table::as.data.table(lapply(transitionColumns(), function(cl) vector(cl, 0L)))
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
#' A `disturbanceFeatures` object holds one attribute table, three geometry
#' sets (lines, polygons, points) joined by `featureID`, and a table of dated
#' status and type transitions. Use the accessor functions ([addFeatures()],
#' [mergeFeatures()], [setStatus()], [queryFeatures()], [statusAt()],
#' [featureGeoms()]) rather than the internals.
#'
#' @return A `disturbanceFeatures` object with no features: a list of `attr`
#'   (a 0-row `data.table` with the columns of [featureColumns()]), `lines`,
#'   `polygons` and `points` (empty `SpatVector`s in `ESRI:102002`, each with a
#'   single `featureID` column) and `transitions` (a 0-row `data.table` with
#'   the columns of [transitionColumns()]).
#' @export
newFeatures <- function() {
  structure(
    list(
      attr = emptyAttr(),
      lines = emptyGeom("lines"),
      polygons = emptyGeom("polygons"),
      points = emptyGeom("points"),
      transitions = emptyTransitions()
    ),
    class = "disturbanceFeatures"
  )
}

#' Add features
#'
#' Appends attribute rows and their geometry. Each geometry is routed to the
#' `lines`, `polygons` or `points` set by [terra::geomtype()]. Schema columns
#' missing from `attr` are filled with `NA` of the right class. The
#' transitions of `x` are kept. The result is checked with
#' [validateFeatures()].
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

#' Merge two sets of features
#'
#' Appends the features of `b` (attributes, geometry and transitions) to
#' those of `a`. The two must not share a `featureID`. Objects of an older
#' schema are upgraded first (see [validateFeatures()]). The result is
#' checked with [validateFeatures()]: this is the one validation after a
#' merge, so callers need not validate it again.
#'
#' @param a,b `disturbanceFeatures` objects.
#' @param types Passed to [validateFeatures()]: the effective disturbanceTypes
#'   registry, or `NULL` for the shipped one in the transition rules.
#' @return A `disturbanceFeatures` object with the features of both.
#' @export
mergeFeatures <- function(a, b, types = NULL) {
  stopifnot(inherits(a, "disturbanceFeatures"), inherits(b, "disturbanceFeatures"))
  a <- upgradeFeatures(a)
  b <- upgradeFeatures(b)
  out <- a
  out$attr <- rbind(a$attr, b$attr)
  for (set in geomSets) out[[set]] <- rbind(a[[set]], b[[set]])
  out$transitions <- rbind(a$transitions, b$transitions)
  validateFeatures(out, types = types)
}

#' Record a dated status or type change
#'
#' Appends one transition per feature to the `transitions` table: from
#' `year` on, the feature's status is `status` and, when `type` is not `NA`,
#' its type is `type`. The baseline attributes are never changed: not
#' `status`, not `type`, and never `yearOff` (an observed removal; a
#' scheduled removal is a `removed` transition). The status in a year is
#' read with [statusAt()].
#'
#' Refused (the call stops): `recovered` (it is derived by [statusAt()]); a
#' year before the feature's `yearOn`; a transition at or after a `removed`
#' transition or an observed `yearOff` of the feature (no resurrection), and a
#' `removed` transition before an existing later one; two different
#' transitions of one feature in one year. Repeating a transition that is
#' already recorded (same feature, year, status, type and source) is a no-op,
#' so a retry is safe.
#'
#' Also refused, checked against `types`: a `type` not in the registry; a
#' `type` that moves the feature into or out of the fire group of its baseline
#' type (fire comes from fire inputs); and an `active` status on a type with
#' `inUse = FALSE` set explicitly (in this transition, an earlier one, or the
#' baseline), which would silently read `inactive`: give the in-use type with
#' `type =`. After an operating-life expiry into such a type, a status-only
#' `active` is accepted: it takes back the type before the expiry and cancels
#' it (see [statusAt()]).
#'
#' @param x A `disturbanceFeatures` object.
#' @param featureID Character vector of feature IDs to change.
#' @param status One value of [statusLevels()] other than `recovered`.
#' @param year The year of the change: a single whole year from 1 to 9999.
#' @param type `NA` (the type is unchanged) or the new type.
#' @param source A single non-empty string: where the change comes from
#'   (scenario, module or document).
#' @param types The effective disturbanceTypes registry (see [registry()]).
#' @return `x` with the transitions appended, its transitions checked as in
#'   [validateFeatures()] with `types`.
#' @export
setStatus <- function(x, featureID, status, year, type = NA_character_, source,
                      types = registry("disturbanceTypes")) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  x <- upgradeFeatures(x)
  fail <- function(...) stop("setStatus: ", ..., call. = FALSE)
  allowed <- setdiff(statusLevels(), "recovered")
  if (length(status) != 1L || !is.character(status) || is.na(status)) {
    fail("status must be one of ", paste(allowed, collapse = ", "))
  }
  if (identical(status, "recovered")) {
    fail("status recovered is derived by statusAt() from the type's recoveryRule; ",
         "it cannot be set")
  }
  if (!status %in% allowed) fail("status must be one of ", paste(allowed, collapse = ", "))
  if (missing(year)) fail("year (the year of the change) is required")
  year <- checkYear(year, "setStatus")
  if (length(type) != 1L || !(is.character(type) || is.na(type)) ||
      (!is.na(type) && !nzchar(type))) {
    fail("type must be NA (unchanged) or a single type name")
  }
  if (missing(source) || length(source) != 1L || !is.character(source) || is.na(source) ||
      !nzchar(source)) {
    fail("source (where the change comes from) must be a single non-empty string")
  }
  ids <- unique(as.character(featureID))
  unknown <- setdiff(ids, x$attr$featureID)
  if (length(unknown)) fail("unknown featureID: ", idList(unknown))
  if (!length(ids)) return(x)
  new <- data.table::data.table(featureID = ids, year = year, status = status,
                                type = as.character(type), source = source)
  tr <- x$transitions
  # An identical row already recorded is a no-op (a same-year retry).
  done <- new[tr, on = names(transitionColumns()), which = TRUE, nomatch = NULL]
  if (length(done)) new <- new[-unique(done)]
  if (!nrow(new)) return(x)
  x$transitions <- rbind(tr, new)
  # Only the transitions changed: check them against the attributes, not the
  # whole object (the geometry checks are the costly part).
  if (!is.data.frame(types) || !all(c("type", "inUse", "metricGroup") %in% names(types))) {
    fail("types must be a disturbanceTypes registry (columns type, inUse, metricGroup)")
  }
  checkTransitions(x$transitions, x$attr, fail = fail, types = types)
  x
}

#' Select features
#'
#' Keeps the features matching every supplied filter, with their geometry
#' and their transitions. `NULL` means no filter.
#'
#' @param x A `disturbanceFeatures` object.
#' @param type Character vector of baseline types to keep (the `type`
#'   column; the type in a year is given by [statusAt()]).
#' @param status Character vector of statuses to keep: the status in `year`
#'   from [statusAt()], so `year` is required with it.
#' @param featureID Character vector of feature IDs to keep.
#' @param year The year `status` refers to.
#' @param types A disturbanceTypes registry, for [statusAt()].
#' @return A `disturbanceFeatures` object with the matching attribute rows,
#'   their geometry, and the transitions of the kept features.
#' @export
queryFeatures <- function(x, type = NULL, status = NULL, featureID = NULL, year = NULL,
                          types = NULL) {
  x <- upgradeFeatures(x)
  keep <- rep(TRUE, nrow(x$attr))
  if (!is.null(type)) keep <- keep & x$attr$type %in% type
  if (!is.null(status)) {
    if (is.null(year)) {
      stop("queryFeatures: year is needed with status: status is derived for a year ",
           "(see statusAt())", call. = FALSE)
    }
    if (is.null(types)) types <- registry("disturbanceTypes")
    keep <- keep & statusAt(x, year, types)$status %in% status
  }
  if (!is.null(featureID)) keep <- keep & x$attr$featureID %in% featureID
  if (all(keep)) return(x)
  ids <- x$attr$featureID[keep]
  x$attr <- x$attr[keep]
  for (set in geomSets) {
    g <- x[[set]]
    x[[set]] <- g[g$featureID %in% ids, ]
  }
  tr <- x$transitions
  x$transitions <- tr[tr$featureID %in% ids]
  x
}

#' All feature geometry with attributes
#'
#' Combines the geometry sets into one `SpatVector` and joins the attribute
#' table on `featureID`. A `SpatVector` holds a single geometry type, so the
#' features must all be lines, all polygons or all points: select them first
#' with [queryFeatures()] if needed. The attributes are the baseline ones;
#' the status and type in a year come from [statusAt()].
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

# The bounds of a public year (statusAt(), setStatus(), buildInfluence()).
publicYearBounds <- c(1L, 9999L)

# Stops unless `year` is a single finite whole number within publicYearBounds;
# returns it as integer.
checkYear <- function(year, caller, what = "year") {
  b <- publicYearBounds
  if (length(year) != 1L || !is.numeric(year) || is.na(year) || !is.finite(year) ||
      year != round(year) || year < b[1] || year > b[2]) {
    stop(caller, ": ", what, " must be a single whole year from ", b[1], " to ", b[2],
         ", not ", paste(format(year), collapse = ", "), call. = FALSE)
  }
  as.integer(year)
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
