#' Check a set of disturbance features
#'
#' Checks the schema and the rules that join attributes, geometry and
#' transitions. Stops at the first failing rule, with a message that names the
#' rule and up to 10 offending `featureID`s.
#'
#' Rules: the object structure; the attribute columns and their classes; a
#' non-empty, unique `featureID`; `status` in [statusLevels()]; `season` in
#' [seasonLevels()] or `NA`; `yearBasis` `onset`, `detection`, `vintage` or
#' `NA`; `corrected` `NA` or `"|"`-separated values of [correctionFields()];
#' `yearOff` not before `yearOn`; each geometry set in `ESRI:102002`, of
#' its own geometry type, with a single `featureID` column and no empty
#' geometry; every attribute row has exactly one geometry and every geometry
#' has an attribute row; the transitions table (see [transitionColumns()]):
#' its columns and classes, a known `featureID`, a whole `year` from 1 to
#' 9999 not before the feature's `yearOn` and before its observed `yearOff`,
#' a `status` in [statusLevels()] other than `recovered`, a non-empty
#' `source`, at most one transition per feature and year, and none after a
#' `removed` transition; and, if `types` is given, every `type` (baseline and
#' transition) is one of them. When `types` is a disturbanceTypes registry
#' (with `inUse` and `metricGroup`), two more rules apply to the transitions:
#' an `active` transition whose type (its own, or the one carried from the
#' baseline or an earlier transition) has `inUse = FALSE` stops ("needs type
#' ="), since it would silently read `inactive`; and no transition may move a
#' feature into or out of the fire group (`metricGroup` `fire`) of its baseline
#' type: fire comes from fire inputs, not from lifecycle transitions.
#'
#' Validate an object once, when it is loaded or built and after each merge
#' ([addFeatures()] and [mergeFeatures()] do it); the readers
#' ([statusAt()], [buildInfluence()]) do not validate again.
#'
#' @param x A `disturbanceFeatures` object in the current schema. This check is
#'   strict: an object of an older schema (no `transitions`, a stored
#'   `recovery` column, or no `yearBasis` or `corrected`) fails it unless
#'   `upgrade` is `TRUE`.
#'   The package's readers ([statusAt()], [buildInfluence()], [queryFeatures()]
#'   and the other accessors) bring such an object up to date when they read
#'   it, with the same stop on rows stored recovered by the old ageing.
#' @param types Optional allowed values of `type`: a character vector, or a
#'   `data.frame` with a `type` column (such as a disturbance-type registry).
#'   The transition rules that need the registry (inUse, fire group) always
#'   run: with the table given, or else (`NULL`, a character vector, or a
#'   table without `inUse` and `metricGroup`) with the shipped registry. Pass
#'   the effective registry when the project adds or changes types.
#' @param upgrade `TRUE` to bring an object of an older schema to the current
#'   one first: an empty transitions table is added, the `recovery` column is
#'   dropped and a missing `yearBasis` or `corrected` becomes `NA`. A row with status
#'   `recovered` and a `yearOff` (written by the old `ageFeatures()`, so not
#'   an observed removal) stops the call, naming the features: rebuild them
#'   from source.
#' @return `x` (upgraded when `upgrade` is `TRUE`), invisibly.
#' @export
validateFeatures <- function(x, types = NULL, upgrade = FALSE) {
  fail <- function(rule, ids = character(0)) {
    msg <- paste0("validateFeatures: ", rule)
    if (length(ids)) {
      msg <- paste0(msg, " (", length(unique(ids)), " features): ", idList(ids))
    }
    stop(msg, call. = FALSE)
  }

  if (!inherits(x, "disturbanceFeatures") || !is.list(x) ||
      !all(c("attr", geomSets) %in% names(x))) {
    fail("structure: not a disturbanceFeatures object with attr, lines, polygons, points")
  }
  if (!isTRUE(upgrade) && !isFALSE(upgrade)) fail("upgrade must be TRUE or FALSE")
  if (upgrade) x <- upgradeFeatures(x)
  a <- x$attr
  if (!data.table::is.data.table(a)) fail("structure: attr is not a data.table")

  cols <- featureColumns()
  if (is.null(x$transitions) || "recovery" %in% names(a) || !all(addedColumns %in% names(a))) {
    fail(paste0("schema: an object of an older schema (no transitions table, a stored ",
                "recovery column, or no ", paste(addedColumns, collapse = " or "),
                "); pass upgrade = TRUE to bring it to the current schema"))
  }
  if (!identical(names(a), names(cols))) {
    fail(paste0("columns: attr columns must be, in order: ",
                paste(names(cols), collapse = ", ")))
  }
  badClass <- names(cols)[!mapply(function(col, cl) {
    switch(cl, character = is.character(col), integer = is.integer(col),
           numeric = is.double(col))
  }, a, cols)]
  if (length(badClass)) {
    fail(paste0("column class: ", paste0(badClass, " should be ", cols[badClass],
                                         collapse = "; ")))
  }

  id <- a$featureID
  if (anyNA(id) || any(!nzchar(id))) {
    fail(paste0("missing featureID in ", sum(is.na(id) | !nzchar(id)), " rows"))
  }
  if (anyDuplicated(id)) fail("duplicate featureID", id[duplicated(id)])

  bad <- !a$status %in% statusLevels()
  if (any(bad)) {
    fail(paste0("status must be one of ", paste(statusLevels(), collapse = ", ")),
         id[bad])
  }
  bad <- !is.na(a$season) & !a$season %in% seasonLevels()
  if (any(bad)) {
    fail(paste0("season must be NA or one of ", paste(seasonLevels(), collapse = ", ")),
         id[bad])
  }
  bad <- !is.na(a$yearBasis) & !a$yearBasis %in% yearBasisLevels()
  if (any(bad)) {
    fail(paste0("yearBasis must be NA or one of ",
                paste(yearBasisLevels(), collapse = ", ")), id[bad])
  }
  bad <- !is.na(a$corrected) & !vapply(strsplit(a$corrected, "|", fixed = TRUE), function(f) {
    length(f) > 0L && all(f %in% correctionFields())
  }, logical(1))
  if (any(bad)) {
    fail(paste0("corrected must be NA or \"|\"-separated values of ",
                paste(correctionFields(), collapse = ", ")), id[bad])
  }
  bad <- !is.na(a$yearOn) & !is.na(a$yearOff) & a$yearOff < a$yearOn
  if (any(bad)) fail("yearOff is before yearOn", id[bad])

  geomIDs <- character(0)
  for (set in geomSets) {
    g <- x[[set]]
    if (!inherits(g, "SpatVector")) fail(paste0("structure: ", set, " is not a SpatVector"))
    if (!identical(names(g), "featureID")) {
      fail(paste0("geometry columns: ", set, " must have exactly one column, featureID"))
    }
    if (!terra::same.crs(g, featureCRS)) {
      fail(paste0("crs: ", set, " is not in ", featureCRS))
    }
    if (nrow(g) > 0L && terra::geomtype(g) != set) {
      fail(paste0("geometry type: ", set, " holds ", terra::geomtype(g)), g$featureID)
    }
    empty <- emptyGeoms(g)
    if (any(empty)) fail(paste0("empty geometry in ", set), g$featureID[empty])
    geomIDs <- c(geomIDs, g$featureID)
  }
  if (anyDuplicated(geomIDs)) {
    fail("duplicate featureID in the geometry sets", geomIDs[duplicated(geomIDs)])
  }
  noAttr <- setdiff(geomIDs, id)
  if (length(noAttr)) fail("geometry with no attribute row", noAttr)
  noGeom <- setdiff(id, geomIDs)
  if (length(noGeom)) fail("attribute row with no geometry", noGeom)

  if (!is.null(types)) {
    if (is.data.frame(types) && !"type" %in% names(types)) fail("types has no type column")
    known <- if (is.data.frame(types)) types[["type"]] else types
    bad <- !a$type %in% known
    if (any(bad)) fail("unknown type", id[bad])
  }
  checkTransitions(x$transitions, a, fail = function(...) fail(...), types = types)
  invisible(x)
}

# Checks a transitions table against the attribute table `a` (see
# validateFeatures() for the rules). `fail(rule)` stops; `types` is NULL, a
# character vector of allowed types, or a disturbanceTypes registry (then the
# inUse and fire-group rules apply too).
checkTransitions <- function(tr, a, fail, types = NULL) {
  reg <- if (is.data.frame(types) && all(c("type", "inUse", "metricGroup") %in% names(types))) {
    types
  }
  if (is.data.frame(types)) types <- types[["type"]]
  # Without the registry table, the shipped one (read only when needed).
  if (is.null(reg) && is.data.frame(tr) && nrow(tr)) reg <- registry("disturbanceTypes")
  stopRule <- function(rule, ids = character(0)) {
    if (length(ids)) {
      rule <- paste0(rule, " (", length(unique(ids)), " features): ", idList(ids))
    }
    fail(paste0("transitions: ", rule))
  }
  if (!data.table::is.data.table(tr)) stopRule("not a data.table")
  cols <- transitionColumns()
  if (!identical(names(tr), names(cols))) {
    stopRule(paste0("columns must be, in order: ", paste(names(cols), collapse = ", ")))
  }
  badClass <- names(cols)[!mapply(function(col, cl) {
    switch(cl, character = is.character(col), integer = is.integer(col))
  }, tr, cols)]
  if (length(badClass)) {
    stopRule(paste0("column class: ", paste0(badClass, " should be ", cols[badClass],
                                             collapse = "; ")))
  }
  if (!nrow(tr)) return(invisible(TRUE))
  id <- tr$featureID
  bad <- is.na(id) | !id %in% a$featureID
  if (any(bad)) stopRule("featureID not in the attribute table", id[bad])
  b <- publicYearBounds
  bad <- is.na(tr$year) | tr$year < b[1] | tr$year > b[2]
  if (any(bad)) stopRule(paste0("year must be a whole year from ", b[1], " to ", b[2]), id[bad])
  bad <- is.na(tr$status) | !tr$status %in% setdiff(statusLevels(), "recovered")
  if (any(bad)) {
    stopRule(paste0("status must be one of ",
                    paste(setdiff(statusLevels(), "recovered"), collapse = ", "),
                    " (recovered is derived by statusAt())"), id[bad])
  }
  bad <- !is.na(tr$type) & !nzchar(tr$type)
  if (any(bad)) stopRule("type must be NA (unchanged) or a type name", id[bad])
  if (!is.null(types)) {
    bad <- !is.na(tr$type) & !tr$type %in% types
    if (any(bad)) {
      stopRule(paste0("unknown type ", idList(unique(tr$type[bad]))), id[bad])
    }
  }
  bad <- is.na(tr$source) | !nzchar(tr$source)
  if (any(bad)) stopRule("source (where the change comes from) is missing", id[bad])
  bad <- duplicated(tr, by = c("featureID", "year"))
  if (any(bad)) {
    stopRule("two different transitions of one feature in one year", id[bad])
  }
  m <- match(id, a$featureID)
  on <- a$yearOn[m]
  bad <- !is.na(on) & tr$year < on
  if (any(bad)) stopRule("a transition before the feature's entry (yearOn)", id[bad])
  off <- a$yearOff[m]
  bad <- !is.na(off) & tr$year >= off
  if (any(bad)) {
    stopRule("a transition at or after the feature's observed yearOff (no resurrection)",
             id[bad])
  }
  rem <- tr[tr$status == "removed"]
  if (nrow(rem)) {
    rem <- rem[order(rem$year)]
    rem <- rem[!duplicated(rem$featureID)]
    ry <- rem$year[match(id, rem$featureID)]
    bad <- !is.na(ry) & tr$year > ry
    if (any(bad)) {
      stopRule("a transition after a removed transition (no resurrection)", id[bad])
    }
  }
  if (!is.null(reg)) checkTransitionTypes(tr, a, reg, stopRule)
  invisible(TRUE)
}

# The registry-dependent rules of checkTransitions(): no transition crosses the
# fire group of the feature's baseline type, and no active transition reads
# inactive because its type is not in use.
checkTransitionTypes <- function(tr, a, reg, stopRule) {
  isFire <- function(t) reg$metricGroup[match(t, reg$type)] %in% "fire"
  base <- a$type[match(tr$featureID, a$featureID)]
  unknown <- setdiff(c(base, tr$type[!is.na(tr$type)]), reg$type)
  if (length(unknown)) {
    stopRule(paste0("type(s) ", idList(unknown), " not in the disturbanceTypes registry; ",
                    "pass the effective registry as types ="),
             tr$featureID[base %in% unknown | tr$type %in% unknown])
  }
  bad <- !is.na(tr$type) & isFire(tr$type) != isFire(base)
  if (any(bad)) {
    stopRule(paste0("a transition may not change the fire group (metricGroup fire) of a ",
                    "feature's baseline type: fire comes from fire inputs, not from ",
                    "transitions"), tr$featureID[bad])
  }
  # The type each transition leaves the feature with, from the baseline and
  # the explicit transitions in year order.
  o <- order(tr$featureID, tr$year)
  ft <- tr$featureID[o]
  tp <- tr$type[o]
  b <- base[o]
  grpStart <- !duplicated(ft)
  idx <- ifelse(is.na(tp), NA_integer_, seq_along(tp))
  idx[grpStart & is.na(tp)] <- 0L
  idx <- data.table::nafill(idx, type = "locf")
  eff <- ifelse(idx == 0L, b, tp[pmax(idx, 1L)])
  # A 0 marker at a group start means "the baseline type"; carried forward it
  # must not cross into the next feature (every group starts with a marker or a type).
  closedType <- !reg$inUse[match(eff, reg$type)]
  bad <- tr$status[o] == "active" & closedType
  if (any(bad)) {
    t1 <- eff[bad][1L]
    stopRule(paste0("status active on inUse = FALSE type ", t1, " needs type = (an in-use ",
                    "type), or give status inactive"), ft[bad])
  }
  invisible(TRUE)
}

#' Check a feature override table
#'
#' Overrides set a zone of influence or priority for single features, per
#' framework and variant. The key is `featureID`, `framework`, `variant`.
#'
#' An `NA` in `zoiM` or `priority` means the override does not set that
#' value: the feature's type rule from [resolveZoiRules()] applies (the
#' zone-of-influence step uses the rule priority when the override's is
#' `NA`). `resolveZoiRules()` itself does not read overrides.
#'
#' @param ov A `data.frame` with columns `featureID`, `framework`, `variant`,
#'   `zoiM`, `priority`, `source`, `evidence`.
#' @param x The `disturbanceFeatures` object the overrides refer to.
#' @return `ov`, invisibly. Stops on missing columns, a duplicate key, a
#'   non-numeric or negative `zoiM`, a non-numeric `priority`, or a
#'   `featureID` not in `x`.
#' @export
validateOverrides <- function(ov, x) {
  stopifnot(is.data.frame(ov), inherits(x, "disturbanceFeatures"))
  need <- c("featureID", "framework", "variant", "zoiM", "priority", "source",
            "evidence")
  missingCols <- setdiff(need, names(ov))
  if (length(missingCols)) {
    stop("validateOverrides: missing columns: ", paste(missingCols, collapse = ", "),
         call. = FALSE)
  }
  key <- paste(ov$featureID, ov$framework, ov$variant, sep = " / ")
  if (anyDuplicated(key)) {
    stop("validateOverrides: duplicate key (featureID / framework / variant): ",
         idList(key[duplicated(key)]), call. = FALSE)
  }
  if (!is.numeric(ov$zoiM)) {
    stop("validateOverrides: zoiM must be numeric", call. = FALSE)
  }
  bad <- !is.na(ov$zoiM) & ov$zoiM < 0
  if (any(bad)) {
    stop("validateOverrides: zoiM must be >= 0: ", idList(ov$featureID[bad]),
         call. = FALSE)
  }
  if (!is.numeric(ov$priority)) {
    stop("validateOverrides: priority must be numeric or integer", call. = FALSE)
  }
  unknown <- setdiff(ov$featureID, x$attr$featureID)
  if (length(unknown)) {
    stop("validateOverrides: unknown featureID: ", idList(unknown), call. = FALSE)
  }
  invisible(ov)
}

# TRUE for each empty geometry (terra gives it one NaN coordinate row).
emptyGeoms <- function(g) {
  if (!nrow(g)) return(logical(0))
  gm <- terra::geom(g)
  seq_len(nrow(g)) %in% gm[is.nan(gm[, "x"]), "geom"]
}

# The allowed values of yearBasis (see featureColumns()).
yearBasisLevels <- function() c("onset", "detection", "vintage")
