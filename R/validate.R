#' Check a set of disturbance features
#'
#' Checks the schema and the rules that join attributes and geometry. Stops at
#' the first failing rule, with a message that names the rule and up to 10
#' offending `featureID`s.
#'
#' Rules: the object structure; the attribute columns and their classes; a
#' non-empty, unique `featureID`; `status` in [statusLevels()]; `season` in
#' [seasonLevels()] or `NA`; `recovery` in 0-1 or `NA`; `yearBasis` `onset`, `detection`, `vintage` or `NA`; `yearOff` not before
#' `yearOn`; each geometry set in `ESRI:102002`, of its own geometry type,
#' with a single `featureID` column and no empty geometry; every attribute
#' row has exactly one geometry and every geometry has an attribute row; and,
#' if `types` is given, `type` is one of them.
#'
#' @param x A `disturbanceFeatures` object in the current schema. This check is
#'   strict: an object made before `yearBasis` existed fails it. The package's
#'   own functions upgrade such objects when they process them (`NA` basis);
#'   to validate one first, pass it through [queryFeatures()] or [addFeatures()]
#'   with no change.
#' @param types Optional allowed values of `type`: a character vector, or a
#'   `data.frame` with a `type` column (such as a disturbance-type registry).
#' @return `x`, invisibly.
#' @export
validateFeatures <- function(x, types = NULL) {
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
  a <- x$attr
  if (!data.table::is.data.table(a)) fail("structure: attr is not a data.table")

  cols <- featureColumns()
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
  bad <- !is.na(a$recovery) & (a$recovery < 0 | a$recovery > 1)
  if (any(bad)) fail("recovery must be NA or within 0-1", id[bad])
  bad <- !is.na(a$yearBasis) & !a$yearBasis %in% yearBasisLevels()
  if (any(bad)) {
    fail(paste0("yearBasis must be NA or one of ",
                paste(yearBasisLevels(), collapse = ", ")), id[bad])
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
    if (is.data.frame(types)) {
      if (!"type" %in% names(types)) fail("types has no type column")
      types <- types[["type"]]
    }
    bad <- !a$type %in% types
    if (any(bad)) fail("unknown type", id[bad])
  }
  invisible(x)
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
