#' Map source labels to disturbance types
#'
#' Looks each label up in the `typeMaps` registry rows of one source family.
#' A label with no row stops the call: features are never dropped or typed
#' by default.
#'
#' @param labels Character vector of source labels (codes or names).
#' @param sourceFamily The `sourceFamily` of the `typeMaps` rows to use, such
#'   as `"cldf"` or `"ilc"`.
#' @param maps A typeMaps registry (see [registry()]).
#' @return A character vector of disturbance types, one per label. Stops with
#'   `"unmapped source labels: "` and every unmapped label, quoted (`NA`
#'   unquoted), if any label has no row.
#' @export
mapSourceTypes <- function(labels, sourceFamily, maps = registry("typeMaps")) {
  stopifnot(length(sourceFamily) == 1L)
  validateRegistry("typeMaps", maps)
  labels <- as.character(labels)
  # Plain vectors: inside `[.data.table`, `sourceFamily` would be the column.
  inFamily <- maps$sourceFamily == sourceFamily
  hit <- match(labels, maps$sourceType[inFamily])
  if (anyNA(hit)) {
    stop("mapSourceTypes: unmapped source labels: ",
         paste(quoteLabels(unique(labels[is.na(hit)])), collapse = ", "),
         " (sourceFamily ", sourceFamily, "); add them to the typeMaps registry",
         call. = FALSE)
  }
  maps$type[inFamily][hit]
}

#' Adapt the CLDF footprint layer
#'
#' Turns the GNWT Bathurst CLDF footprint layer (source `cldfFootprint`,
#' layer 116) into disturbance features. Each feature also gets an override
#' for the Bathurst CLDF plan variant: its own zone of influence from
#' `T1_ZOI`, and the priority of its type's rule.
#'
#' @param v A polygon `SpatVector` with fields `OBJECTID`, `T1_FCODE`,
#'   `T1_SEASON` (`A` or `W`) and `T1_ZOI` (m). It is projected to
#'   `ESRI:102002` if needed.
#' @param maps A typeMaps registry; `T1_FCODE` is mapped with the `cldf`
#'   family.
#' @param rules Resolved zone-of-influence rules (see [resolveZoiRules()]).
#' @param sources A sources registry; the layer URL becomes the override
#'   `source`.
#' @return A list of `features` (a `disturbanceFeatures` object) and
#'   `overrides` (a `data.table` that passes [validateOverrides()]). Stops on
#'   missing fields, a missing or empty `OBJECTID`, unmapped codes, an unknown
#'   season, a type with no rule, or a feature with a zone of influence but no
#'   priority (see the check shared with [adaptILC()]). Warns on a missing
#'   `T1_SEASON` (the feature's season stays `NA`).
#' @export
adaptCLDFFootprint <- function(v, maps = registry("typeMaps"),
                               rules = resolveZoiRules("bathurstCLDF", "plan"),
                               sources = registry("sources")) {
  key <- "cldfFootprint"
  v <- checkLayer(v, "polygons", c("OBJECTID", "T1_FCODE", "T1_SEASON", "T1_ZOI"),
                  "adaptCLDFFootprint")
  d <- terra::values(v)
  checkIDs(d$OBJECTID, "OBJECTID", "adaptCLDFFootprint")
  type <- mapSourceTypes(d$T1_FCODE, "cldf", maps)
  if (anyNA(d$T1_SEASON)) {
    warning("adaptCLDFFootprint: T1_SEASON is missing for OBJECTIDs: ",
            idList(d$OBJECTID[is.na(d$T1_SEASON)]), "; their season is NA",
            call. = FALSE)
  }
  season <- c(A = "allYear", W = "winter")[d$T1_SEASON]
  bad <- !is.na(d$T1_SEASON) & is.na(season)
  if (any(bad)) {
    stop("adaptCLDFFootprint: unknown T1_SEASON values (expected A or W): ",
         idList(d$T1_SEASON[bad]), call. = FALSE)
  }
  noRule <- setdiff(type, rules$type)
  if (length(noRule)) {
    stop("adaptCLDFFootprint: no zoiRules row for types: ", idList(noRule),
         call. = FALSE)
  }
  priority <- as.double(rules$priority[match(type, rules$type)])
  id <- paste0(key, ":", d$OBJECTID)
  attr <- data.table::data.table(
    featureID = id, type = type, sourceType = as.character(d$T1_FCODE),
    status = "active", yearOn = NA_integer_, season = unname(season),
    origin = "observed", source = key, sourceID = as.character(d$OBJECTID),
    jurisdiction = "NT"
  )
  features <- addAdapted(attr, v, id)
  overrides <- data.table::data.table(
    featureID = id, framework = "bathurstCLDF", variant = "plan",
    zoiM = as.double(d$T1_ZOI), priority = priority,
    source = sourceUrl(key, sources),
    evidence = paste0("zoiM from attribute T1_ZOI; priority from the zoiRules row ",
                      "of type ", type, " (bathurstCLDF/", rules$variant[match(type, rules$type)], ")")
  )
  validateOverrides(overrides, features)
  checkPriorities(features, overrides, rules, "adaptCLDFFootprint")
  list(features = features, overrides = overrides)
}

#' Adapt the ILC disturbance layers
#'
#' Turns the GNWT Inventory of Landscape Change lines (source `ilcLines`,
#' layer 213) and areas (source `ilcAreas`, layer 214) into disturbance
#' features. Types come from `DisturbanceType` (the `ilc` typeMaps family).
#' Where a line also has an `FCODE`, that code is mapped with the `cldf`
#' family and the two types must agree, with one data-driven exception: if
#' the label's typeMaps row names the class of the code's type in
#' `defersToCodeClass` (a bridge on a road, say), the feature takes the
#' code's type. Lines stay lines: their width is kept in `widthM` and applied
#' later.
#'
#' Line widths come from the record: `widthM` is `LinearWidth_m`, or, where that
#' is missing or 0, twice the `half_width` GNWT gives the same line. With neither,
#' `widthM` is `NA` if the type has a `defaultWidthM`, and the call stops if not.
#'
#' The ILC is versioned: `Version` is `Current`, or `Historic` for a retired
#' record, whose `HistoricReason` says why it was retired. `YearOffOrChanged` is
#' not always an end: on a Current record it is the year of the inventory. So
#' `yearOff` is set as follows.
#' * **Current**: `NA`, the feature is still there.
#' * **Retired, `effect` `removal`** in `reasons` (revegetation):
#'   `YearOffOrChanged`.
#' * **Retired, `effect` `edit`** (a duplicate removed, a shape redrawn): the
#'   record changed, not the land. It is kept until the first year in which
#'   Current records cover its site. If they cover it from its own start year on,
#'   it is dropped. If they never do, it ends in `YearOffOrChanged`.
#'
#' The start year of the Current record is often the year after the edit, not the
#' year the disturbance began, so dropping every retired record would lose the
#' years before it. Current records cover a site when those on the landscape, of
#' either layer and any type, together lie within `coverDistM` of at least
#' `coverShare` of the retired record's length or area. The default is high on
#' purpose: the Current outline of the Ekati mine covers 88-89 % of two retired
#' ones from 2017, and the rest, which GNWT's 2019 footprint also has, only from
#' 2024. Only the layers given are searched, so give both. A message counts the
#' retired records by outcome and reason.
#'
#' @param lines A line `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FCODE`, `ZOI`, `Priority`, `LinearWidth_m`, `YearOnLandscape`,
#'   `YearOffOrChanged`, `Version`, `HistoricReason`, or `NULL`. An optional
#'   field `half_width` fills missing widths.
#' @param areas A polygon `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FootprintArea_Ha`, `YearOnLandscape`, `YearOffOrChanged`, `Version`,
#'   `HistoricReason`, or `NULL`.
#' @param maps A typeMaps registry.
#' @param sources A sources registry; the layer URL becomes the override
#'   `source`.
#' @param types A disturbanceTypes registry, for the class of code types and
#'   whether a type has a `defaultWidthM`.
#' @param rules Resolved zone-of-influence rules (see [resolveZoiRules()]),
#'   for the priority check.
#' @param reasons A retiredReasons registry; its `ilc` rows give the `effect` of
#'   each `HistoricReason`, and the row `(none)` that of a missing one.
#' @param coverShare The share of a retired record, above 0 and at most 1, that
#'   Current records must cover to replace it.
#' @param coverDistM The distance in metres, above 0, within which a Current
#'   record covers a retired one (the same feature is seldom redrawn exactly).
#' @return A list of `features` and `overrides` as for
#'   [adaptCLDFFootprint()]. Overrides (framework `bathurstCLDF`, variant
#'   `plan`) carry the line `ZOI` where it is not `NA`. Their `priority` is
#'   always `NA`: the ILC `Priority` field is GNWT's own scale, so the
#'   priority comes from the feature's type rule instead, if the type counts
#'   (a `countsStatus` `none` rule needs no priority).
#'   Stops on missing fields, a missing or empty `UID`, an unknown `Version`, a
#'   `HistoricReason` with no row in `reasons`, a retired record that ends in
#'   `YearOffOrChanged` but has none, unmapped labels or codes, lines whose
#'   `FCODE` and `DisturbanceType` give different types (naming their UIDs), lines with no width (see above), and features of a counting type with a zone of
#'   influence but no priority from either their override or their type's rule.
#' @export
adaptILC <- function(lines = NULL, areas = NULL, maps = registry("typeMaps"),
                     sources = registry("sources"),
                     types = registry("disturbanceTypes"),
                     rules = resolveZoiRules("bathurstCLDF", "plan"),
                     reasons = registry("retiredReasons"), coverShare = 0.9,
                     coverDistM = 30) {
  if (is.null(lines) && is.null(areas)) {
    stop("adaptILC: give at least one of lines and areas", call. = FALSE)
  }
  versioned <- c("YearOnLandscape", "YearOffOrChanged", "Version", "HistoricReason")
  layers <- list()
  if (!is.null(lines)) {
    layers$lines <- checkLayer(lines, "lines", c("UID", "DisturbanceType", "FCODE", "ZOI",
                                                 "Priority", "LinearWidth_m", versioned),
                               "adaptILC")
    checkIDs(layers$lines$UID, "UID", "adaptILC (lines)")
  }
  if (!is.null(areas)) {
    layers$areas <- checkLayer(areas, "polygons", c("UID", "DisturbanceType",
                                                    "FootprintArea_Ha", versioned), "adaptILC")
    checkIDs(layers$areas$UID, "UID", "adaptILC (areas)")
  }
  records <- ilcRecords(layers, reasons, coverShare, coverDistM)
  features <- newFeatures()
  overrides <- emptyOverrides()
  # A layer may have no record left: none given, or every one dropped.
  if (NROW(records$lines$v)) {
    lines <- records$lines$v
    d <- terra::values(lines)
    type <- mapSourceTypes(d$DisturbanceType, "ilc", maps)
    code <- as.character(d$FCODE)
    coded <- !is.na(code) & nzchar(code)
    codeType <- rep(NA_character_, length(code))
    codeType[coded] <- mapSourceTypes(code[coded], "cldf", maps)
    differ <- coded & codeType != type
    defer <- differ & defersToCode(d$DisturbanceType, codeType, maps, types)
    type[defer] <- codeType[defer]
    bad <- differ & !defer
    if (any(bad)) {
      stop("adaptILC: FCODE and DisturbanceType disagree for UIDs: ",
           idList(paste0(d$UID[bad], " (FCODE ", code[bad], " -> ", codeType[bad],
                         ", DisturbanceType ", d$DisturbanceType[bad], " -> ",
                         type[bad], ")")), call. = FALSE)
    }
    id <- paste0("ilcLines:", d$UID)
    attr <- ilcAttr(d, id, type, "ilcLines", records$lines$yearOff)
    data.table::set(attr, j = "widthM", value = ilcLineWidth(d, type, types))
    features <- addAdapted(attr, lines, id, features)
    has <- !is.na(d$ZOI)
    overrides <- data.table::data.table(
      featureID = id[has], framework = "bathurstCLDF", variant = "plan",
      zoiM = as.double(d$ZOI[has]), priority = NA_real_,
      source = rep(sourceUrl("ilcLines", sources), sum(has)),
      evidence = rep(paste("zoiM from attribute ZOI of the ILC line; priority NA on purpose:",
                           "the ILC Priority attribute is GNWT's own scale. Any priority comes",
                           "from the type's zoiRules row, if it has one"), sum(has))
    )
  }
  if (NROW(records$areas$v)) {
    areas <- records$areas$v
    d <- terra::values(areas)
    type <- mapSourceTypes(d$DisturbanceType, "ilc", maps)
    id <- paste0("ilcAreas:", d$UID)
    attr <- ilcAttr(d, id, type, "ilcAreas", records$areas$yearOff)
    data.table::set(attr, j = "areaHa", value = as.double(d$FootprintArea_Ha))
    features <- addAdapted(attr, areas, id, features)
  }
  validateOverrides(overrides, features)
  checkPriorities(features, overrides, rules, "adaptILC")
  list(features = features, overrides = overrides)
}

#' Adapt the ECCC boreal caribou disturbance layers
#'
#' Turns the GNWT copies of the ECCC human disturbance lines (source
#' `ecccHumanLines`, layer 181) and polygons (`ecccHumanPolys`, layer 182),
#' and of the ECCC fire layers, into disturbance features for the
#' `ecccBoreal` framework.
#'
#' Human features: `Class` is mapped to a type with the `eccc` typeMaps
#' family (unmapped labels stop the call, as in [adaptILC()]); `status` is
#' `"active"`; `yearOn` is `Year_added`, and `HDYR` for features where `Year_added` is
#' `NA` or the layer has no such field (a layer with neither stops). Lines get `widthM` 0: the framework's
#' uniform buffer runs from the centreline (see [buildInfluence()]).
#'
#' Dates are read strictly. A blank (`NA` or empty) `Year_added` falls back to
#' `HDYR` per feature, and `HDYR` is parsed only where `Year_added` is blank.
#' A nonblank value that is not a whole year from 1900 to the current year
#' stops the call, naming the feature IDs and values. `yearBasis` is `onset`
#' where `Year_added` gave the year and `detection` where `HDYR` did.
#'
#' Fire (layer 103, source `ecccFire40`) is a snapshot of the last 40 years:
#' its features have type `fireSnapshot` (`status` `"active"`), `yearOn` is
#' the layer's **vintage** (`coverageEnd` of the source in `sources`; a missing
#' vintage stops the call), `sourceDate` is the raw `FIRE_YR_PD` period such as
#' `"1985-1989"`, and `yearBasis` is `vintage`. A missing or unreadable period
#' stops the call. Annual fire (layer 109) is [adaptECCCFireHistory()].
#'
#' @param lines,polys,fire Polygon or line `SpatVector`s (lines for `lines`,
#'   polygons for `polys` and `fire`), or `NULL`; at least one is needed.
#'   Human layers need the fields `Class` and `Year_added` or `HDYR`.
#' @param fireYearField The period field of `fire`: `"FIRE_YR_PD"` (the only
#'   one this function takes; `NULL` is the same).
#' @param maps A typeMaps registry; `Class` is mapped with the `eccc` family.
#' @param sources A sources registry; `ecccFire40`'s `coverageEnd` is the
#'   fire snapshot's vintage.
#' @param idField The field holding each feature's unique ID within its
#'   layer; it becomes `sourceID`. Defaults to `"OBJECTID"`; to verify against
#'   the live layers.
#' @return A list of `features` and `overrides` as for [adaptILC()]; the
#'   overrides table has no rows (the framework's rules apply as they are).
#'   Stops on missing fields, a missing or empty ID, unmapped `Class` labels,
#'   an invalid date (see above), an unknown fire period field, or a missing
#'   snapshot vintage.
#' @export
adaptECCC <- function(lines = NULL, polys = NULL, fire = NULL,
                      fireYearField = NULL, maps = registry("typeMaps"),
                      sources = registry("sources"), idField = "OBJECTID") {
  caller <- "adaptECCC"
  if (is.null(lines) && is.null(polys) && is.null(fire)) {
    stop(caller, ": give at least one of lines, polys and fire", call. = FALSE)
  }
  features <- newFeatures()
  human <- function(v, geom, key) {
    v <- checkLayer(v, geom, c(idField, "Class"), caller)
    d <- terra::values(v)
    yf <- intersect(c("Year_added", "HDYR"), names(d))
    if (!length(yf)) {
      stop(caller, ": ", key, " needs a Year_added or HDYR field", call. = FALSE)
    }
    if (!nrow(d)) return(NULL)
    checkIDs(d[[idField]], idField, paste0(caller, " (", key, ")"))
    id <- paste0(key, ":", d[[idField]])
    # Per feature: Year_added, and HDYR only where Year_added is blank.
    yr <- yearFromFields(d, yf, id, paste0(caller, " (", key, ")"))
    basis <- ifelse(is.na(yr$from), NA_character_,
                    ifelse(yr$from == yf[1] & yf[1] == "Year_added", "onset", "detection"))
    type <- mapSourceTypes(d$Class, "eccc", maps)
    attr <- data.table::data.table(
      featureID = id, type = type, sourceType = as.character(d$Class),
      status = "active", yearOn = yr$year, yearBasis = basis, origin = "observed",
      source = key, sourceID = as.character(d[[idField]]), jurisdiction = "NT")
    if (geom == "lines") data.table::set(attr, j = "widthM", value = 0)
    list(attr = attr, v = v, id = id)
  }
  for (spec in list(list(lines, "lines", "ecccHumanLines"),
                    list(polys, "polygons", "ecccHumanPolys"))) {
    if (is.null(spec[[1]])) next
    h <- human(spec[[1]], spec[[2]], spec[[3]])
    if (is.null(h)) next
    features <- addAdapted(h$attr, h$v, h$id, features)
  }
  if (!is.null(fire)) {
    if (!is.null(fireYearField) && identical(fireYearField, "YEAR")) {
      stop(caller, ": annual fire (YEAR, layer 109) is adapted by adaptECCCFireHistory()",
           call. = FALSE)
    }
    if (!is.null(fireYearField) && !identical(fireYearField, "FIRE_YR_PD")) {
      stop(caller, ": fire year field must be FIRE_YR_PD (or YEAR, with adaptECCCFireHistory())",
           call. = FALSE)
    }
    key <- "ecccFire40"
    vintage <- sourceCoverage(key, sources, "coverageEnd", caller)
    v <- checkLayer(fire, "polygons", c(idField, "FIRE_YR_PD"), caller)
    d <- terra::values(v)
    if (nrow(d)) features <- adaptSnapshot(d, v, key, vintage, idField, caller, features)
  }
  list(features = features, overrides = emptyOverrides())
}

# The fireSnapshot features of a non-empty layer-103 table.
adaptSnapshot <- function(d, v, key, vintage, idField, caller, features) {
  {
    checkIDs(d[[idField]], idField, paste0(caller, " (", key, ")"))
    id <- paste0(key, ":", d[[idField]])
    rawField <- as.character(d$FIRE_YR_PD)
    raw <- trimws(rawField)
    # The period is "<first>-<last>" or one year; both ends are real years.
    ends <- regmatches(raw, regexec("^([0-9]{4})(?:\\s*-\\s*([0-9]{4}))?$", raw))
    first <- suppressWarnings(as.integer(vapply(ends, function(m) m[2L] %||% NA_character_, "")))
    last <- suppressWarnings(as.integer(vapply(ends, function(m) {
      if (length(m) < 3L || !nzchar(m[3L])) m[2L] %||% NA_character_ else m[3L]
    }, "")))
    blank <- is.na(d$FIRE_YR_PD) | !nzchar(raw)
    if (any(blank)) {
      stop(caller, ": FIRE_YR_PD is missing for fire records: ", idList(id[blank]),
           "; a fire record needs its period", call. = FALSE)
    }
    b <- yearBounds()
    bad <- is.na(first) | first < b[1] | last > b[2] | last < first
    if (any(bad)) {
      stop(caller, ": FIRE_YR_PD must be <year> or <first>-<last> within ", b[1], " to ",
           b[2], ", not: ", idList(paste0(id[bad], " = ", raw[bad])), call. = FALSE)
    }
    attr <- data.table::data.table(
      featureID = id, type = "fireSnapshot", sourceType = raw, status = "active",
      yearOn = rep(as.integer(vintage), length(id)), origin = "observed",
      source = key, sourceID = as.character(d[[idField]]), sourceDate = rawField,
      yearBasis = "vintage", jurisdiction = "NT")
    addAdapted(attr, v, id, features)
  }
}

#' Adapt the ECCC annual fire history layer
#'
#' Turns the GNWT copy of the ECCC fire history (source `ecccFireHistory`,
#' layer 109) into `fire` features: `status` `"active"`, `yearOn` the
#' record's `YEAR`, `yearBasis` `onset`. Every record must have a whole year
#' from 1900 to the current year; a missing or invalid year stops the call,
#' naming the feature IDs and values (a fire is never left undated).
#'
#' @param fire A polygon `SpatVector` with the ID field and `yearField`.
#' @param sources A sources registry (kept for [runAdapters()]; the coverage of
#'   this source is checked by [checkFireInputs()]).
#' @param yearField The year field, `"YEAR"` by default.
#' @param idField The field holding each feature's unique ID within its layer;
#'   it becomes `sourceID`. Defaults to `"OBJECTID"`.
#' @return A list of `features` and `overrides` (no rows) as for [adaptECCC()].
#' @export
adaptECCCFireHistory <- function(fire, sources = registry("sources"),
                                 yearField = "YEAR", idField = "OBJECTID") {
  caller <- "adaptECCCFireHistory"
  key <- "ecccFireHistory"
  v <- checkLayer(fire, "polygons", c(idField, yearField), caller)
  d <- terra::values(v)
  if (!nrow(d)) return(list(features = newFeatures(), overrides = emptyOverrides()))
  checkIDs(d[[idField]], idField, paste0(caller, " (", key, ")"))
  id <- paste0(key, ":", d[[idField]])
  blank <- is.na(d[[yearField]]) | !nzchar(trimws(as.character(d[[yearField]])))
  if (any(blank)) {
    stop(caller, ": ", yearField, " is missing for fire records: ", idList(id[blank]),
         "; a fire record needs its year", call. = FALSE)
  }
  yr <- asYear(d[[yearField]], yearField, caller, ids = id, bounds = yearBounds())
  attr <- data.table::data.table(
    featureID = id, type = "fire", sourceType = as.character(d[[yearField]]),
    status = "active", yearOn = yr, yearBasis = "onset", origin = "observed",
    source = key, sourceID = as.character(d[[idField]]), jurisdiction = "NT")
  list(features = addAdapted(attr, v, id, newFeatures()), overrides = emptyOverrides())
}

#' Adapters of sources
#'
#' Reads the `adapter` column of the sources registry. Each entry is
#' `<function>:<argument>`: the exported function of this package that
#' adapts the source, and the argument the source's layer is passed as.
#' Sources that share a function are adapted in one call (for example
#' `adaptILC:lines` and `adaptILC:areas`).
#'
#' @param sourceKeys Character vector of source keys.
#' @param sources A sources registry.
#' @return A `data.table` with columns `sourceKey`, `fun` and `arg`, in the
#'   order of `sourceKeys`. Stops on an unknown source or one with no adapter.
#' @export
sourceAdapters <- function(sourceKeys, sources = registry("sources")) {
  validateRegistry("sources", sources)
  hit <- match(sourceKeys, sources$sourceKey)
  if (anyNA(hit)) {
    stop("sourceAdapters: unknown source: ", idList(sourceKeys[is.na(hit)]),
         call. = FALSE)
  }
  ad <- sources$adapter[hit]
  if (anyNA(ad)) {
    stop("sourceAdapters: no adapter for source: ", idList(sourceKeys[is.na(ad)]),
         call. = FALSE)
  }
  parts <- strsplit(ad, ":", fixed = TRUE)
  data.table::data.table(sourceKey = sourceKeys,
                         fun = vapply(parts, `[`, "", 1L),
                         arg = vapply(parts, `[`, "", 2L))
}

#' Run the adapters of a set of source layers
#'
#' Groups the layers by adapter function (see [sourceAdapters()]), calls
#' each function once with its layers as the named arguments, and combines
#' the results.
#'
#' @param layers A named list of `SpatVector`s, named by source key.
#' @param sources A sources registry.
#' @param ... Further named arguments for the adapters (such as `maps` or
#'   `rules`). Each adapter gets those among its own arguments; a name no
#'   adapter takes is an error.
#' @return A list of `features` (one `disturbanceFeatures` object) and
#'   `overrides` (one `data.table`), both validated.
#' @export
runAdapters <- function(layers, sources = registry("sources"), ...) {
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    stop("runAdapters: arguments in ... must be named", call. = FALSE)
  }
  if (!is.list(layers) || is.null(names(layers)) || any(!nzchar(names(layers)))) {
    stop("runAdapters: layers must be a list named by sourceKey", call. = FALSE)
  }
  a <- sourceAdapters(names(layers), sources)
  features <- newFeatures()
  overrides <- emptyOverrides()
  funs <- lapply(stats::setNames(nm = unique(a$fun)), getExportedValue,
                 ns = "northernDisturbance")
  unused <- setdiff(names(dots), unlist(lapply(funs, function(f) names(formals(f)))))
  if (length(unused)) {
    stop("runAdapters: no adapter takes the arguments: ", idList(unused), call. = FALSE)
  }
  for (fn in names(funs)) {
    f <- funs[[fn]]
    rows <- a[a$fun == fn, , drop = FALSE]
    args <- stats::setNames(layers[rows$sourceKey], rows$arg)
    extra <- dots[names(dots) %in% names(formals(f))]
    out <- do.call(f, c(args, list(sources = sources), extra))
    features <- mergeFeatures(features, out$features)
    overrides <- rbind(overrides, out$overrides)
  }
  validateOverrides(overrides, features)
  list(features = features, overrides = overrides)
}

# "<function>:<argument>", both syntactic R names.
adapterPattern <- "^[A-Za-z.][A-Za-z0-9._]*:[A-Za-z.][A-Za-z0-9._]*$"

# A 0-row override table with the validateOverrides() columns.
emptyOverrides <- function() {
  data.table::data.table(featureID = character(0), framework = character(0),
                         variant = character(0), zoiM = numeric(0),
                         priority = numeric(0), source = character(0),
                         evidence = character(0))
}

# Checks a source layer's geometry type and fields; returns it in featureCRS.
checkLayer <- function(v, geom, fields, caller) {
  if (!inherits(v, "SpatVector")) {
    stop(caller, ": layer is not a SpatVector", call. = FALSE)
  }
  if (nrow(v) > 0L && terra::geomtype(v) != geom) {
    stop(caller, ": expected ", geom, ", got ", terra::geomtype(v), call. = FALSE)
  }
  missingFields <- setdiff(fields, names(v))
  if (length(missingFields)) {
    stop(caller, ": missing fields: ", paste(missingFields, collapse = ", "),
         call. = FALSE)
  }
  if (terra::crs(v) == "") stop(caller, ": layer has no CRS", call. = FALSE)
  if (!terra::same.crs(v, featureCRS)) v <- terra::project(v, featureCRS)
  v
}

# Whole-number years as integer; stops on fractional values. With `bounds`
# (c(lower, upper)) and `ids`, a blank value (NA, or empty text) is NA and any
# other value that is not a whole year within the bounds stops the call,
# naming the IDs and the values.
asYear <- function(x, field, caller = "adaptILC", ids = NULL, bounds = NULL) {
  if (is.null(bounds)) {
    x <- as.double(x)
    bad <- !is.na(x) & x != round(x)
    if (any(bad)) {
      stop(caller, ": ", field, " must hold whole years: ", idList(x[bad]), call. = FALSE)
    }
    return(as.integer(x))
  }
  if (is.null(ids)) ids <- seq_along(x)
  txt <- trimws(as.character(x))
  blank <- is.na(x) | is.na(txt) | !nzchar(txt)
  num <- suppressWarnings(as.double(txt))
  bad <- !blank & (!is.finite(num) | num != round(num) | num < bounds[1] | num > bounds[2])
  if (any(bad)) {
    stop(caller, ": ", field, " must hold whole years from ", bounds[1], " to ",
         bounds[2], ", not: ", idList(paste0(ids[bad], " = ", txt[bad])), call. = FALSE)
  }
  num[blank] <- NA_real_
  as.integer(num)
}

# The years an ECCC date field may hold: 1900 to the current year.
yearBounds <- function() c(1900L, as.integer(format(Sys.Date(), "%Y")))

# The year of each row from the first of `fields` that is not blank there; a
# later field is parsed only where every earlier one is blank. Returns the
# year and the field it came from (NA where all are blank).
yearFromFields <- function(d, fields, ids, caller) {
  year <- rep(NA_integer_, nrow(d))
  from <- rep(NA_character_, nrow(d))
  for (f in fields) {
    todo <- is.na(year)
    if (!any(todo)) break
    y <- asYear(d[[f]][todo], f, caller, ids = ids[todo], bounds = yearBounds())
    year[todo] <- y
    from[which(todo)[!is.na(y)]] <- f
  }
  list(year = year, from = from)
}

# Widths (m) of ILC lines: LinearWidth_m, else twice the half_width of the same
# record (layer 213 fills it on every line, with the plan's class width where
# there is one). 0 is no width. With neither, NA if the type has a
# defaultWidthM (buildInfluence() applies it); otherwise stops.
ilcLineWidth <- function(d, type, types) {
  known <- function(w) {
    w <- as.double(w)
    ifelse(is.na(w) | w <= 0, NA_real_, w)
  }
  width <- known(d$LinearWidth_m)
  if ("half_width" %in% names(d)) {
    width <- ifelse(is.na(width), 2 * known(d$half_width), width)
  }
  bad <- is.na(width) & is.na(types$defaultWidthM[match(type, types$type)])
  if (any(bad)) {
    stop("adaptILC: lines with no width (LinearWidth_m and half_width are missing or 0) ",
         "of types with no defaultWidthM: ", idList(unique(type[bad])), " (UIDs ",
         idList(d$UID[bad]), ")", call. = FALSE)
  }
  width
}

# The records of the ILC layers (a named list of checked SpatVectors) that are
# features, and the year each leaves the landscape: per layer, `v` (the rows
# kept) and `yearOff`. The rules are in the adaptILC() documentation.
ilcRecords <- function(layers, reasons, coverShare, coverDistM) {
  fail <- function(...) stop("adaptILC: ", ..., call. = FALSE)
  number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (!number(coverShare) || coverShare > 1) {
    fail("coverShare must be a single number above 0 and at most 1")
  }
  if (!number(coverDistM)) fail("coverDistM must be a single number of metres above 0")
  validateRegistry("retiredReasons", reasons)
  inFamily <- reasons$sourceFamily == "ilc"
  known <- reasons$reason[inFamily]
  effects <- reasons$effect[inFamily]
  rec <- lapply(layers, function(v) {
    d <- terra::values(v)
    version <- as.character(d$Version)
    bad <- !version %in% c("Current", "Historic")
    if (any(bad)) {
      fail("Version must be Current or Historic, not: ",
           idList(paste0(d$UID[bad], " = ", version[bad])))
    }
    reason <- trimws(as.character(d$HistoricReason))
    reason[is.na(reason) | !nzchar(reason)] <- "(none)"
    retired <- version == "Historic"
    bad <- retired & !reason %in% known
    if (any(bad)) {
      fail("HistoricReason with no retiredReasons row (sourceFamily ilc): ",
           idList(quoteLabels(unique(reason[bad]))), " (UIDs ", idList(d$UID[bad]),
           "); add a row that says whether it is a removal or an edit")
    }
    data.table::data.table(
      UID = as.character(d$UID), retired = retired, reason = reason,
      effect = ifelse(retired, effects[match(reason, known)], NA_character_),
      on = asYear(d$YearOnLandscape, "YearOnLandscape"),
      off = asYear(d$YearOffOrChanged, "YearOffOrChanged"))
  })
  current <- Map(function(v, r) v[!r$retired], layers, rec)
  currentOn <- lapply(rec, function(r) r$on[!r$retired])
  # An undated record is on the landscape in every year.
  always <- function(y) ifelse(is.na(y), -Inf, y)
  outcome <- list()
  for (k in names(rec)) {
    r <- rec[[k]]
    isEdit <- r$effect %in% "edit"
    covered <- rep(Inf, nrow(r))
    covered[isEdit] <- coveredFrom(layers[[k]][isEdit], current, lapply(currentOn, always),
                                   coverShare, coverDistM)
    what <- rep(NA_character_, nrow(r))
    what[r$effect %in% "removal"] <- "removed"
    what[isEdit] <- "uncovered"
    what[isEdit & is.finite(covered)] <- "untilCovered"
    what[isEdit & covered <= always(r$on)] <- "dropped"
    yearOff <- rep(NA_integer_, nrow(r))
    ends <- what %in% c("removed", "uncovered")
    if (anyNA(r$off[ends])) {
      fail("retired records that end in YearOffOrChanged but have none: ",
           idList(r$UID[ends & is.na(r$off)]))
    }
    yearOff[ends] <- r$off[ends]
    later <- what %in% "untilCovered"
    yearOff[later] <- as.integer(covered[later])
    keep <- !what %in% "dropped"
    outcome[[k]] <- data.table::data.table(what = what, reason = r$reason)[r$retired]
    rec[[k]] <- list(v = layers[[k]][keep], yearOff = yearOff[keep])
  }
  ilcRetiredMessage(data.table::rbindlist(outcome))
  rec
}

# Says what became of the retired records: one line per outcome, with the number
# per reason. Silent when there are none.
ilcRetiredMessage <- function(x) {
  if (!nrow(x)) return(invisible())
  lines <- c(
    dropped = "dropped %d, Current records cover their site from their start: ",
    untilCovered = "kept %d until Current records cover their site: ",
    uncovered = "kept %d until YearOffOrChanged, Current records never cover their site: ",
    removed = "kept %d until YearOffOrChanged, removed from the landscape: ")
  said <- vapply(intersect(names(lines), x$what), function(w) {
    n <- table(x$reason[x$what == w])
    paste0("  ", sprintf(lines[[w]], sum(n)), paste0(names(n), " (", n, ")", collapse = ", "))
  }, "")
  message("adaptILC: ", nrow(x), " retired (Historic) records\n", paste(said, collapse = "\n"))
}

# For each feature of `x` (lines or polygons), the first year in which the
# features of `current` (a list of SpatVectors, with their start years in
# `years`; -Inf is always) that have started lie within `distM` of at least
# `share` of its length or area. Inf if they never do.
coveredFrom <- function(x, current, years, share, distM) {
  out <- rep(Inf, nrow(x))
  if (!nrow(x)) return(out)
  isLine <- terra::geomtype(x) == "lines"
  # Invalid outlines (the live layer has some) are repaired for this test only.
  if (!isLine) x <- terra::makeValid(x)
  size <- function(v) {
    if (!nrow(v)) return(0)
    sum(if (isLine) terra::perim(v) else terra::expanse(v, unit = "m", transform = FALSE))
  }
  near <- terra::buffer(x, distM)
  zones <- list()
  from <- numeric(0)
  for (k in seq_along(current)) {
    hit <- if (nrow(current[[k]])) {
      which(terra::is.related(current[[k]], near, "intersects"))
    } else integer(0)
    if (!length(hit)) next
    zones <- c(zones, list(terra::buffer(current[[k]][hit][, 0], distM)))
    from <- c(from, years[[k]][hit])
  }
  if (!length(zones)) return(out)
  zones <- do.call(rbind, zones)
  for (i in seq_len(nrow(x))) {
    hit <- which(terra::is.related(zones, x[i], "intersects"))
    # The last digits of an intersection are not exact; coverShare may be 1.
    enough <- share * size(x[i]) * (1 - 1e-9)
    for (y in sort(unique(from[hit]))) {
      started <- terra::aggregate(zones[hit[from[hit] <= y]])
      # terra warns when the two only touch; that is a share of 0.
      covered <- suppressWarnings(terra::intersect(x[i][, 0], started[, 0]))
      if (size(covered) >= enough) {
        out[i] <- y
        break
      }
    }
  }
  out
}

# Attribute rows shared by ILC lines and areas; `yearOff` from ilcRecords().
ilcAttr <- function(d, id, type, key, yearOff) {
  data.table::data.table(
    featureID = id, type = type, sourceType = as.character(d$DisturbanceType),
    status = "active", yearOn = asYear(d$YearOnLandscape, "YearOnLandscape"),
    yearOff = yearOff,
    origin = "observed", source = key, sourceID = as.character(d$UID),
    jurisdiction = "NT"
  )
}

# Adds adapted rows and their geometry to x.
addAdapted <- function(attr, v, id, x = newFeatures()) {
  g <- v[, 0]
  g$featureID <- id
  addFeatures(x, attr, g)
}

# TRUE where the typeMaps row of an ILC label defers to a code type of one of
# the classes in its defersToCodeClass ("|"-separated).
defersToCode <- function(labels, codeType, maps, types) {
  row <- match(labels, maps$sourceType[maps$sourceFamily == "ilc"])
  classes <- maps$defersToCodeClass[maps$sourceFamily == "ilc"][row]
  codeClass <- types$class[match(codeType, types$type)]
  ok <- !is.na(classes) & nzchar(classes) & !is.na(codeClass)
  for (i in which(ok)) {
    ok[i] <- codeClass[i] %in% strsplit(classes[i], "|", fixed = TRUE)[[1]]
  }
  ok
}

# Stops on missing or empty feature IDs.
checkIDs <- function(ids, field, caller) {
  bad <- is.na(ids) | !nzchar(trimws(as.character(ids)))
  if (any(bad)) {
    stop(caller, ": ", field, " is missing or empty in rows: ", idList(which(bad)),
         call. = FALSE)
  }
  invisible(ids)
}

# Stops when a feature has a zone of influence (> 0, from its override or its
# type's rule) but no priority from either. An override's NA means "use the
# rule". A type that never counts (countsStatus none) needs no priority.
checkPriorities <- function(features, overrides, rules, caller) {
  a <- features$attr
  r <- match(a$type, rules$type)
  o <- match(a$featureID, overrides$featureID)
  ruleZoi <- pmax(rules$zoiM[r], rules$zoiMaxM[r], na.rm = TRUE)
  zoi <- ifelse(is.na(overrides$zoiM[o]), ruleZoi, overrides$zoiM[o])
  priority <- ifelse(is.na(overrides$priority[o]), rules$priority[r],
                     overrides$priority[o])
  bad <- !is.na(zoi) & zoi > 0 & is.na(priority) & !neverCounts(rules$countsStatus[r])
  if (any(bad)) {
    stop(caller, ": features with a zone of influence but no priority (types ",
         idList(unique(a$type[bad])), "; featureIDs ", idList(a$featureID[bad]),
         "); give their type's zoiRules row a priority", call. = FALSE)
  }
  invisible(TRUE)
}

# Labels quoted for messages; NA stays unquoted.
quoteLabels <- function(x) {
  ifelse(is.na(x), "NA", encodeString(x, quote = "\""))
}

# The URL of a source, or its key if the registry has none.
sourceUrl <- function(key, sources) {
  u <- sources$url[sources$sourceKey == key]
  if (length(u) == 1L && !is.na(u)) u else key
}

# One coverage value (coverageStart or coverageEnd) of a source; stops with the
# source named when it is missing.
sourceCoverage <- function(key, sources, col, caller) {
  v <- sources[[col]][match(key, sources$sourceKey)]
  if (length(v) && !is.na(v)) {
    b <- yearBounds()
    if (!is.finite(v) || v != round(v) || v < b[1] || v > b[2]) {
      stop(caller, ": ", col, " of source ", key, " must be a whole year from ", b[1],
           " to ", b[2], ", not ", v, call. = FALSE)
    }
  }
  if (!length(v) || is.na(v)) {
    stop(caller, ": source ", key, " has no ", col, if (col == "coverageEnd") " (the snapshot vintage)",
         " in the sources registry; fill it from the layer's metadata, never from its records",
         call. = FALSE)
  }
  v
}
