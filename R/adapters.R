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
#' @param lines A line `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FCODE`, `ZOI`, `Priority`, `LinearWidth_m`, `YearOnLandscape`,
#'   `YearOffOrChanged`, or `NULL`.
#' @param areas A polygon `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FootprintArea_Ha`, `YearOnLandscape`, `YearOffOrChanged`, or `NULL`.
#' @param maps A typeMaps registry.
#' @param sources A sources registry; the layer URL becomes the override
#'   `source`.
#' @param types A disturbanceTypes registry, for the class of code types.
#' @param rules Resolved zone-of-influence rules (see [resolveZoiRules()]),
#'   for the priority check.
#' @return A list of `features` and `overrides` as for
#'   [adaptCLDFFootprint()]. Overrides (framework `bathurstCLDF`, variant
#'   `plan`) carry the line `ZOI` where it is not `NA`. Their `priority` is
#'   always `NA`: the ILC `Priority` field is GNWT's own scale, so the
#'   priority of the feature's type rule (App. B Table 3) applies instead.
#'   Stops on missing fields, a missing or empty `UID`, unmapped labels or
#'   codes, lines whose `FCODE` and `DisturbanceType` give different types
#'   (naming their UIDs), and features with a zone of influence but no
#'   priority from either their override or their type's rule.
#' @export
adaptILC <- function(lines = NULL, areas = NULL, maps = registry("typeMaps"),
                     sources = registry("sources"),
                     types = registry("disturbanceTypes"),
                     rules = resolveZoiRules("bathurstCLDF", "plan")) {
  if (is.null(lines) && is.null(areas)) {
    stop("adaptILC: give at least one of lines and areas", call. = FALSE)
  }
  features <- newFeatures()
  overrides <- emptyOverrides()
  if (!is.null(lines)) {
    lines <- checkLayer(lines, "lines", c("UID", "DisturbanceType", "FCODE", "ZOI",
                                          "Priority", "LinearWidth_m", "YearOnLandscape",
                                          "YearOffOrChanged"), "adaptILC")
    d <- terra::values(lines)
    checkIDs(d$UID, "UID", "adaptILC (lines)")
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
    attr <- ilcAttr(d, id, type, "ilcLines")
    data.table::set(attr, j = "widthM", value = as.double(d$LinearWidth_m))
    features <- addAdapted(attr, lines, id, features)
    has <- !is.na(d$ZOI)
    overrides <- data.table::data.table(
      featureID = id[has], framework = "bathurstCLDF", variant = "plan",
      zoiM = as.double(d$ZOI[has]), priority = NA_real_,
      source = rep(sourceUrl("ilcLines", sources), sum(has)),
      evidence = rep(paste("zoiM from attribute ZOI of the ILC line; priority NA on purpose:",
                           "the ILC Priority attribute is GNWT's own scale, so the type rule's",
                           "priority (CLDF App. B Table 3) applies"), sum(has))
    )
  }
  if (!is.null(areas)) {
    areas <- checkLayer(areas, "polygons", c("UID", "DisturbanceType",
                                             "FootprintArea_Ha", "YearOnLandscape",
                                             "YearOffOrChanged"), "adaptILC")
    d <- terra::values(areas)
    checkIDs(d$UID, "UID", "adaptILC (areas)")
    type <- mapSourceTypes(d$DisturbanceType, "ilc", maps)
    id <- paste0("ilcAreas:", d$UID)
    attr <- ilcAttr(d, id, type, "ilcAreas")
    data.table::set(attr, j = "areaHa", value = as.double(d$FootprintArea_Ha))
    features <- addAdapted(attr, areas, id, features)
  }
  validateOverrides(overrides, features)
  checkPriorities(features, overrides, rules, "adaptILC")
  list(features = features, overrides = overrides)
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
    features <- combineFeatures(features, out$features)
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

# Whole-number years as integer; stops on fractional values.
asYear <- function(x, field) {
  x <- as.double(x)
  bad <- !is.na(x) & x != round(x)
  if (any(bad)) {
    stop("adaptILC: ", field, " must hold whole years: ", idList(x[bad]), call. = FALSE)
  }
  as.integer(x)
}

# Attribute rows shared by ILC lines and areas.
ilcAttr <- function(d, id, type, key) {
  data.table::data.table(
    featureID = id, type = type, sourceType = as.character(d$DisturbanceType),
    status = "active", yearOn = asYear(d$YearOnLandscape, "YearOnLandscape"),
    yearOff = asYear(d$YearOffOrChanged, "YearOffOrChanged"),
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

# Appends the features of b to a.
combineFeatures <- function(a, b) {
  out <- a
  out$attr <- rbind(a$attr, b$attr)
  for (set in geomSets) out[[set]] <- rbind(a[[set]], b[[set]])
  validateFeatures(out)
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
# rule".
checkPriorities <- function(features, overrides, rules, caller) {
  a <- features$attr
  r <- match(a$type, rules$type)
  o <- match(a$featureID, overrides$featureID)
  ruleZoi <- pmax(rules$zoiM[r], rules$zoiMaxM[r], na.rm = TRUE)
  zoi <- ifelse(is.na(overrides$zoiM[o]), ruleZoi, overrides$zoiM[o])
  priority <- ifelse(is.na(overrides$priority[o]), rules$priority[r],
                     overrides$priority[o])
  bad <- !is.na(zoi) & zoi > 0 & is.na(priority)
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
