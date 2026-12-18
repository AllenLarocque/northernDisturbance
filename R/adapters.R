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
#' @param types A disturbanceTypes registry, for the corrected types.
#' @param corrections Corrections of single records (see
#'   [recordCorrections]): `NULL` for the shipped registry, or a
#'   recordCorrections table. They apply before the rule lookup; a feature
#'   whose type a correction changed gets no override (its zone and priority
#'   come from its new type's rule).
#' @return A list of `features` (a `disturbanceFeatures` object) and
#'   `overrides` (a `data.table` that passes [validateOverrides()]). Stops on
#'   missing fields, a missing or empty `OBJECTID`, unmapped codes, an unknown
#'   season, a type with no rule, or a feature with a zone of influence but no
#'   priority (see the check shared with [adaptILC()]). Warns on a missing
#'   `T1_SEASON` (the feature's season stays `NA`).
#' @export
adaptCLDFFootprint <- function(v, maps = registry("typeMaps"),
                               rules = resolveZoiRules("bathurstCLDF", "plan"),
                               sources = registry("sources"),
                               types = registry("disturbanceTypes"),
                               corrections = NULL) {
  rc <- resolveCorrections(corrections, sources, types, "adaptCLDFFootprint")
  cldfFootprintAdapt(v, maps, rules, sources, types, rc)
}

# adaptCLDFFootprint() with the corrections already resolved (`rc`, see
# resolveCorrections()). The exported adapter resolves its own argument;
# runAdapters() resolves once for the build (see adapterImplementations()).
cldfFootprintAdapt <- function(v, maps, rules, sources, types, rc) {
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
  id <- paste0(key, ":", d$OBJECTID)
  attr <- data.table::data.table(
    featureID = id, type = type, sourceType = as.character(d$T1_FCODE),
    status = "active", yearOn = NA_integer_, season = unname(season),
    origin = "observed", source = key, sourceID = as.character(d$OBJECTID),
    jurisdiction = "NT"
  )
  cr <- correctRecords(attr, rc, sources, types, "adaptCLDFFootprint")
  attr <- cr$attr
  type <- attr$type
  own <- !typeChanged(cr) # the record's T1_ZOI is for its own code's type
  noRule <- setdiff(type, rules$type)
  if (length(noRule)) {
    stop("adaptCLDFFootprint: no zoiRules row for types: ", idList(noRule),
         call. = FALSE)
  }
  priority <- as.double(rules$priority[match(type, rules$type)])
  features <- addAdapted(attr, v, id)
  overrides <- data.table::data.table(
    featureID = id[own], framework = "bathurstCLDF", variant = "plan",
    zoiM = as.double(d$T1_ZOI[own]), priority = priority[own],
    source = rep(sourceUrl(key, sources), sum(own)),
    evidence = paste0("zoiM from attribute T1_ZOI; priority from the zoiRules row ",
                      "of type ", type[own], " (bathurstCLDF/",
                      rules$variant[match(type[own], rules$type)], ")")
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
#' The ILC is versioned (`Version`): a `Current` record, or a `Historic` one that
#' GNWT has retired. A Historic record is counted from `YearOnLandscape` to
#' `YearOffOrChanged`, both included, whatever the reason it was retired: its
#' `yearOff`, the first year no longer counted, is `YearOffOrChanged + 1`. A
#' Current record is counted from `YearOnLandscape` on, and its `yearOff` is `NA`.
#' * **Documented by GNWT:** only that the date fields serve to query the
#'   disturbance of a period (the description of layers 213 and 214). No field
#'   is defined there.
#' * **Inferred from the data (read 2026-12-16):** `YearOffOrChanged` is not an
#'   end on a Current record: it is 2025 on every Current record. On a Historic
#'   record it is read as the last year the record describes: where Current records come to cover its site later, they do so
#'   most often in the next year (115 of 250), as at the Diavik mine, 2001 to
#'   2008 and then from 2009.
#'
#' The old and new versions of a disturbance may both be present in some years,
#' and a site may have no version in others. A zone of influence is a union
#' ([buildInfluence()]), so an overlap does not add area twice. Counts of
#' features, sums over features and rates are **not** safe on ILC history: a
#' retired record is one GNWT took out of its current inventory, and why is not
#' known to be a change on the land ([observedRates()] refuses those that bear on
#' its period).
#'
#' A record with no `YearOnLandscape`, or -999, is undated: `yearOn` is `NA` and it
#' is counted in every year up to its end. That is an assumption, and a message
#' gives the number per label.
#'
#' @param lines A line `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FCODE`, `ZOI`, `Priority`, `LinearWidth_m`, `YearOnLandscape`,
#'   `YearOffOrChanged`, `Version`, or `NULL`. Optional fields: `half_width`
#'   fills missing widths; `HistoricReason` is only counted in a message.
#' @param areas A polygon `SpatVector` with fields `UID`, `DisturbanceType`,
#'   `FootprintArea_Ha`, `YearOnLandscape`, `YearOffOrChanged`, `Version`, or
#'   `NULL`. `HistoricReason` is optional, as for `lines`.
#' @param maps A typeMaps registry.
#' @param sources A sources registry; the layer URL becomes the override
#'   `source`.
#' @param types A disturbanceTypes registry, for the class of code types and
#'   whether a type has a `defaultWidthM`.
#' @param rules Resolved zone-of-influence rules (see [resolveZoiRules()]),
#'   for the priority check.
#' @param corrections Corrections of single records (see
#'   [recordCorrections]): `NULL` for the shipped registry, or a
#'   recordCorrections table. They apply once the labels are mapped and before
#'   the label and code agreement check (a corrected line is not checked), the
#'   widths and the priority check. A line whose type a correction changed gets
#'   no `ZOI` override.
#' @return A list of `features` and `overrides` as for
#'   [adaptCLDFFootprint()]. Overrides (framework `bathurstCLDF`, variant
#'   `plan`) carry the line `ZOI` where it is not `NA`. Their `priority` is
#'   always `NA`: the ILC `Priority` field is GNWT's own scale, so the
#'   priority comes from the feature's type rule instead, if the type counts
#'   (a `countsStatus` `none` rule needs no priority).
#'   Stops on missing fields, a missing or empty `UID`, an unknown `Version`, a
#'   layer that has records but no Current one, a Historic record with no
#'   `YearOffOrChanged` (or one before its start), a `YearOnLandscape` outside
#'   1900 to the inventory year, an unclear inventory year (it is the one
#'   `YearOffOrChanged` that the Current records of the layers given state,
#'   blanks ignored; none or several stops the call), unmapped labels or codes,
#'   lines whose `FCODE` and `DisturbanceType` give different types (naming their UIDs), lines with no width (see above), and features of a counting type with a zone of
#'   influence but no priority from either their override or their type's rule.
#' @export
adaptILC <- function(lines = NULL, areas = NULL, maps = registry("typeMaps"),
                     sources = registry("sources"),
                     types = registry("disturbanceTypes"),
                     rules = resolveZoiRules("bathurstCLDF", "plan"),
                     corrections = NULL) {
  rc <- resolveCorrections(corrections, sources, types, "adaptILC")
  ilcAdapt(lines, areas, maps, sources, types, rules, rc)
}

# adaptILC() with the corrections already resolved (`rc`, see
# resolveCorrections()), for the sources `keys` (lines, areas): their keys
# become the features' source and featureID prefix, and corrections apply in
# their record namespaces.
ilcAdapt <- function(lines = NULL, areas = NULL, maps, sources, types, rules, rc,
                     keys = c(lines = "ilcLines", areas = "ilcAreas")) {
  if (is.null(lines) && is.null(areas)) {
    stop("adaptILC: give at least one of lines and areas", call. = FALSE)
  }
  if (!is.null(lines)) {
    lines <- checkLayer(lines, "lines", c("UID", "DisturbanceType", "FCODE", "ZOI",
                                          "Priority", "LinearWidth_m", "YearOnLandscape",
                                          "YearOffOrChanged", "Version"), "adaptILC")
  }
  if (!is.null(areas)) {
    areas <- checkLayer(areas, "polygons", c("UID", "DisturbanceType",
                                             "FootprintArea_Ha", "YearOnLandscape",
                                             "YearOffOrChanged", "Version"), "adaptILC")
  }
  inventory <- ilcInventoryYear(stats::setNames(list(lines, areas), keys))
  features <- newFeatures()
  overrides <- emptyOverrides()
  if (NROW(lines)) {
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
    id <- paste0(keys[["lines"]], ":", d$UID)
    cr <- correctRecords(ilcAttr(d, id, type, keys[["lines"]], inventory), rc, sources,
                         types, "adaptILC")
    attr <- cr$attr
    # A corrected type settles a disagreement of label and code.
    fixed <- grepl("(^|\\|)type(\\||$)", attr$corrected)
    bad <- differ & !defer & !fixed
    if (any(bad)) {
      stop("adaptILC: FCODE and DisturbanceType disagree for UIDs: ",
           idList(paste0(d$UID[bad], " (FCODE ", code[bad], " -> ", codeType[bad],
                         ", DisturbanceType ", d$DisturbanceType[bad], " -> ",
                         type[bad], ")")), call. = FALSE)
    }
    type <- attr$type
    data.table::set(attr, j = "widthM", value = ilcLineWidth(d, type, types))
    features <- addAdapted(attr, lines, id, features)
    # The record's ZOI is for its own type: not kept where a correction changed it.
    has <- !is.na(d$ZOI) & !typeChanged(cr)
    overrides <- data.table::data.table(
      featureID = id[has], framework = "bathurstCLDF", variant = "plan",
      zoiM = as.double(d$ZOI[has]), priority = NA_real_,
      source = rep(sourceUrl(keys[["lines"]], sources), sum(has)),
      evidence = rep(paste("zoiM from attribute ZOI of the ILC line; priority NA on purpose:",
                           "the ILC Priority attribute is GNWT's own scale. Any priority comes",
                           "from the type's zoiRules row, if it has one"), sum(has))
    )
  }
  if (NROW(areas)) {
    d <- terra::values(areas)
    checkIDs(d$UID, "UID", "adaptILC (areas)")
    type <- mapSourceTypes(d$DisturbanceType, "ilc", maps)
    id <- paste0(keys[["areas"]], ":", d$UID)
    attr <- correctRecords(ilcAttr(d, id, type, keys[["areas"]], inventory), rc, sources,
                           types, "adaptILC")$attr
    data.table::set(attr, j = "areaHa", value = as.double(d$FootprintArea_Ha))
    features <- addAdapted(attr, areas, id, features)
  }
  validateOverrides(overrides, features)
  checkPriorities(features, overrides, rules, "adaptILC")
  list(features = features, overrides = overrides)
}

#' Adapt the ILC records that are newer than the ECCC mapping
#'
#' The ECCC human disturbance (inventory `ecccHuman2020`) shows one year. This
#' adapter makes the inventory `ilcAfterECCC`, the Inventory of Landscape
#' Change records to count on top of it: those that are `Current` and have a
#' `YearOnLandscape` after ECCC's year. Both layers go through the code of
#' [adaptILC()] whole, so all its checks apply, but under this inventory's own
#' source keys from the start: the features carry the sources
#' `ilcLinesAfterECCC` and `ilcAreasAfterECCC`, also in their `featureID`, so
#' results tell them from ECCC's and from the whole ILC's, and corrections
#' (see [recordCorrections]) resolve in these sources' record namespaces (in
#' the shipped registry, those of `ilcLines` and `ilcAreas`). The filter below
#' then keeps the newer records.
#'
#' The cut-off is the `coverageEnd` that the sources registry gives the
#' `ecccHuman2020` sources; none, or two different ones, stops the call. The
#' features do not carry the cut-off: after a change of that `coverageEnd`,
#' adapt the ILC and ECCC layers again. Features adapted under another registry
#' are not detected.
#'
#' `YearOnLandscape` is often the year of the imagery or of the database entry,
#' so a kept record is newly **mapped**, not always newly built. Many lie on
#' ground ECCC already has; zones are unions ([buildInfluence()]), so that
#' ground counts once. Records with no start year are left out, since nothing
#' shows that they are newer. A message counts what was kept and left out.
#'
#' @inheritParams adaptILC
#' @return A list of `features` and `overrides` as for [adaptILC()]. The
#'   overrides table has no rows: the ILC's own zones are for the Bathurst
#'   framework, which does not count this inventory.
#' @export
adaptILCAfterECCC <- function(lines = NULL, areas = NULL, maps = registry("typeMaps"),
                              sources = registry("sources"),
                              types = registry("disturbanceTypes"),
                              rules = resolveZoiRules("bathurstCLDF", "plan"),
                              corrections = NULL) {
  rc <- resolveCorrections(corrections, sources, types, "adaptILCAfterECCC")
  ilcAfterECCCAdapt(lines, areas, maps, sources, types, rules, rc)
}

# adaptILCAfterECCC() with the corrections already resolved (`rc`).
ilcAfterECCCAdapt <- function(lines = NULL, areas = NULL, maps, sources, types, rules, rc) {
  base <- supplementInventories[["ilcAfterECCC"]]
  inBase <- sourceInventories(sources)$inventory == base
  cutoff <- unique(sources$coverageEnd[inBase])
  if (length(cutoff) != 1L || is.na(cutoff)) {
    stop("adaptILCAfterECCC: the sources of inventory ", base, " need one coverageEnd in the ",
         "sources registry (the year the mapping shows); they have: ",
         if (length(cutoff)) idList(cutoff) else "no source", call. = FALSE)
  }
  # Its messages say how the whole ILC counts retired and undated records; here
  # they are left out, as the message below says.
  # Adapted as the whole ILC, under this inventory's own source keys (corrections
  # apply in their record namespaces).
  x <- suppressMessages(ilcAdapt(lines, areas, maps, sources, types, rules, rc,
                                 keys = c(lines = "ilcLinesAfterECCC",
                                          areas = "ilcAreasAfterECCC")))$features
  a <- x$attr
  retired <- !is.na(a$yearOff) # only Historic records have an end (see adaptILC())
  undated <- !retired & is.na(a$yearOn)
  older <- !retired & !undated & a$yearOn <= cutoff
  keep <- !retired & !undated & !older
  message("adaptILCAfterECCC: ILC records that start after ", cutoff, ": ", sum(keep),
          " kept; left out: ", sum(older), " that start in ", cutoff, " or earlier, ",
          sum(undated), " with no start year, ", sum(retired), " retired")
  x <- queryFeatures(x, featureID = a$featureID[keep])
  list(features = x, overrides = emptyOverrides())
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
#' blank or the layer has no such field. `HDYR`, the year the mapping shows, must
#' be the source's `coverageEnd` in `sources` on every record: another copy of
#' the layer, of another year, stops the call. Lines get `widthM` 0: the framework's
#' uniform buffer runs from the centreline (see [buildInfluence()]).
#'
#' Dates are read strictly. A blank (`NA` or empty) `Year_added` falls back to
#' `HDYR` per feature. A nonblank value that is not a whole year from 1900 to the current year
#' stops the call, naming the feature IDs and values. `yearBasis` is `onset`
#' where `Year_added` gave the year and `detection` where `HDYR` did.
#'
#' Fire (layer 103, source `ecccFire40`) is a snapshot of the last 40 years:
#' its features have type `fireSnapshot` (`status` `"active"`), `yearOn` is
#' the layer's **vintage** (`coverageEnd` of the source in `sources`; a missing
#' vintage stops the call), `sourceDate` is the raw `FIRE_YR_PD` period such as
#' `"1985-1989"`, and `yearBasis` is `vintage`. A missing or unreadable period
#' stops the call. The first and last year of all the periods together must be
#' the source's `coverageStart` and `coverageEnd`: another copy of the layer, of
#' other years, stops the call instead of passing for the registered one. A
#' single record may state a narrower period. Annual fire (layer 109) is [adaptECCCFireHistory()].
#'
#' @param lines,polys,fire Polygon or line `SpatVector`s (lines for `lines`,
#'   polygons for `polys` and `fire`), or `NULL`; at least one is needed.
#'   Human layers need the fields `Class` and `HDYR`.
#' @param fireYearField The period field of `fire`: `"FIRE_YR_PD"` (the only
#'   one this function takes; `NULL` is the same).
#' @param maps A typeMaps registry; `Class` is mapped with the `eccc` family.
#' @param sources A sources registry; `ecccFire40`'s `coverageStart` and
#'   `coverageEnd` are the fire snapshot's period, `coverageEnd` its vintage;
#'   `coverageEnd` of the human sources is the year their mapping shows.
#' @param idField The field holding each feature's unique ID within its
#'   layer; it becomes `sourceID`. Defaults to `"OBJECTID"`; to verify against
#'   the live layers.
#' @param types A disturbanceTypes registry, for the corrected types.
#' @param corrections Corrections of single records (see
#'   [recordCorrections]): `NULL` for the shipped registry, or a
#'   recordCorrections table.
#' @return A list of `features` and `overrides` as for [adaptILC()]; the
#'   overrides table has no rows (the framework's rules apply as they are).
#'   Stops on missing fields, a missing or empty ID, unmapped `Class` labels,
#'   an invalid date (see above), an unknown fire period field, or a missing
#'   snapshot vintage.
#' @export
adaptECCC <- function(lines = NULL, polys = NULL, fire = NULL,
                      fireYearField = NULL, maps = registry("typeMaps"),
                      sources = registry("sources"), idField = "OBJECTID",
                      types = registry("disturbanceTypes"), corrections = NULL) {
  rc <- resolveCorrections(corrections, sources, types, "adaptECCC")
  ecccAdapt(lines, polys, fire, fireYearField, maps, sources, idField, types, rc)
}

# adaptECCC() with the corrections already resolved (`rc`).
ecccAdapt <- function(lines = NULL, polys = NULL, fire = NULL, fireYearField = NULL, maps,
                      sources, idField = "OBJECTID", types, rc) {
  caller <- "adaptECCC"
  if (is.null(lines) && is.null(polys) && is.null(fire)) {
    stop(caller, ": give at least one of lines, polys and fire", call. = FALSE)
  }
  features <- newFeatures()
  human <- function(v, geom, key) {
    v <- checkLayer(v, geom, c(idField, "Class", "HDYR"), caller)
    d <- terra::values(v)
    yf <- intersect(c("Year_added", "HDYR"), names(d))
    if (!nrow(d)) return(NULL)
    checkIDs(d[[idField]], idField, paste0(caller, " (", key, ")"))
    id <- paste0(key, ":", d[[idField]])
    # Per feature: Year_added, and HDYR only where Year_added is blank.
    yr <- yearFromFields(d, yf, id, paste0(caller, " (", key, ")"))
    mapped <- sourceCoverage(key, sources, "coverageEnd", caller)
    bad <- !trimws(as.character(d$HDYR)) %in% as.character(mapped)
    if (any(bad)) {
      stop(caller, ": HDYR (the year the mapping shows) must be ", mapped, ", the coverageEnd of ",
           key, " in the sources registry, not: ", idList(paste0(id[bad], " = ", d$HDYR[bad])),
           "; this is not the layer that the row describes. Correct the row or use the right copy",
           call. = FALSE)
    }
    basis <- ifelse(yr$from == "Year_added", "onset", "detection")
    type <- mapSourceTypes(d$Class, "eccc", maps)
    attr <- data.table::data.table(
      featureID = id, type = type, sourceType = as.character(d$Class),
      status = "active", yearOn = yr$year, yearBasis = basis, origin = "observed",
      source = key, sourceID = as.character(d[[idField]]), jurisdiction = "NT")
    if (geom == "lines") data.table::set(attr, j = "widthM", value = 0)
    attr <- correctRecords(attr, rc, sources, types, caller)$attr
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
    if (nrow(d)) {
      start <- sourceCoverage(key, sources, "coverageStart", caller)
      features <- adaptSnapshot(d, v, key, start, vintage, idField, caller, features,
                                function(a) correctRecords(a, rc, sources, types,
                                                           caller)$attr)
    }
  }
  list(features = features, overrides = emptyOverrides())
}

# The fireSnapshot features of a non-empty layer-103 table, whose registered
# period is `start` to `vintage`.
adaptSnapshot <- function(d, v, key, start, vintage, idField, caller, features,
                          correct = identity) {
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
    if (min(first) != start || max(last) != vintage) {
      stop(caller, ": the records of ", key, " state the period (FIRE_YR_PD) ", min(first),
           " to ", max(last), ", but its row in the sources registry says ", start, " to ",
           vintage, "; this is not the layer that the row describes. Check which years the ",
           "layer holds, then correct the row or use the right copy", call. = FALSE)
    }
    attr <- data.table::data.table(
      featureID = id, type = "fireSnapshot", sourceType = raw, status = "active",
      yearOn = rep(as.integer(vintage), length(id)), origin = "observed",
      source = key, sourceID = as.character(d[[idField]]), sourceDate = rawField,
      yearBasis = "vintage", jurisdiction = "NT")
    addAdapted(correct(attr), v, id, features)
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
#' @param types A disturbanceTypes registry, for the corrected types.
#' @param corrections Corrections of single records (see
#'   [recordCorrections]): `NULL` for the shipped registry, or a
#'   recordCorrections table.
#' @return A list of `features` and `overrides` (no rows) as for [adaptECCC()].
#' @export
adaptECCCFireHistory <- function(fire, sources = registry("sources"),
                                 yearField = "YEAR", idField = "OBJECTID",
                                 types = registry("disturbanceTypes"), corrections = NULL) {
  rc <- resolveCorrections(corrections, sources, types, "adaptECCCFireHistory")
  ecccFireHistoryAdapt(fire, sources, yearField, idField, types, rc)
}

# adaptECCCFireHistory() with the corrections already resolved (`rc`).
ecccFireHistoryAdapt <- function(fire, sources, yearField = "YEAR", idField = "OBJECTID",
                                 types, rc) {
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
  attr <- correctRecords(attr, rc, sources, types, caller)$attr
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
#' the results. Each adapter applies the corrections of single source records
#' (see [recordCorrections]); this function checks them once for the build,
#' hands that checked copy to every adapter and reports their use. A call of
#' an adapter outside the build, also while the build runs, checks and uses
#' its own `corrections`.
#'
#' @param layers A named list of `SpatVector`s, named by source key.
#' @param sources A sources registry.
#' @param ... Further named arguments for the adapters (such as `maps` or
#'   `rules`). Each adapter gets those among its own arguments; a name no
#'   adapter takes is an error.
#' @param corrections Corrections of single records, for every adapter:
#'   `NULL` for the shipped registry, or a recordCorrections table (one with no
#'   rows applies none). Give it by name.
#' @return A list of `features` (one `disturbanceFeatures` object) and
#'   `overrides` (one `data.table`), both validated, and `corrections`: the
#'   corrections table with `nFeatures`, the features of each row's record
#'   that it corrected, and `usage`: `applied`, `noFeatureRetained` (a layer
#'   of its record namespace was adapted, but no feature of the record came
#'   out: the record was absent, or the adapter left it out, as the supplement
#'   leaves out retired records) or `sourceNotInBuild`. One message lists the unused rows.
#' @export
runAdapters <- function(layers, sources = registry("sources"), ...,
                        corrections = NULL) {
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    stop("runAdapters: arguments in ... must be named", call. = FALSE)
  }
  if (!is.list(layers) || is.null(names(layers)) || any(!nzchar(names(layers)))) {
    stop("runAdapters: layers must be a list named by sourceKey", call. = FALSE)
  }
  a <- sourceAdapters(names(layers), sources)
  # Checked once for the build, also when every layer is empty. The adapters'
  # implementations take this copy as an argument (see adapterImplementations()).
  rc <- resolveCorrections(corrections, sources, dots$types, "runAdapters")
  features <- newFeatures()
  overrides <- emptyOverrides()
  funs <- lapply(stats::setNames(nm = unique(a$fun)), getExportedValue,
                 ns = "northernDisturbance")
  unused <- setdiff(names(dots), unlist(lapply(funs, function(f) names(formals(f)))))
  if (length(unused)) {
    stop("runAdapters: no adapter takes the arguments: ", idList(unused), call. = FALSE)
  }
  impl <- adapterImplementations()
  noImpl <- setdiff(names(funs), names(impl))
  if (length(noImpl)) {
    stop("runAdapters: no implementation for the adapters: ", idList(noImpl),
         " (see adapterImplementations())", call. = FALSE)
  }
  for (fn in names(funs)) {
    f <- funs[[fn]]
    rows <- a[a$fun == fn, , drop = FALSE]
    args <- stats::setNames(layers[rows$sourceKey], rows$arg)
    extra <- dots[names(dots) %in% names(formals(f))]
    # Matched as a call of the exported adapter would be (a catalog may
    # abbreviate an argument; one the adapter does not take stops), then
    # handed to its implementation under the adapter's own argument names.
    given <- matchAdapterArgs(f, fn, c(args, list(sources = sources, corrections = NULL), extra),
                              c(rows$sourceKey, "sources", "corrections", names(extra)))
    given <- given[names(given) != "corrections"]
    # The exported adapter's defaults (registries, rules) for what is not given.
    fm <- formals(f)
    open <- setdiff(names(fm), c(names(given), "corrections"))
    open <- open[!vapply(open, function(n) identical(fm[[n]], quote(expr = )), logical(1))]
    defaults <- lapply(fm[open], eval, envir = environment(f))
    out <- do.call(impl[[fn]], c(given, list(rc = rc), defaults))
    features <- mergeFeatures(features, out$features)
    overrides <- rbind(overrides, out$overrides)
  }
  validateOverrides(overrides, features)
  list(features = features, overrides = overrides,
       corrections = correctionUsage(features, rc, sources, names(layers),
                                     "runAdapters"))
}

# The arguments `args` (a named list) of a call of the exported adapter `f`
# (named `fn`), under the names R matches them to: exact, then partial, and an
# argument `f` does not take stops, as that call would. `labels` name the
# values in the error (a layer by its source key).
matchAdapterArgs <- function(f, fn, args, labels) {
  syms <- make.unique(labels)
  call <- as.call(c(list(as.name(fn)), stats::setNames(lapply(syms, as.name), names(args))))
  matched <- tryCatch(as.list(match.call(f, call))[-1],
                      error = function(e) {
                        stop("runAdapters: ", fn, ": ", conditionMessage(e), call. = FALSE)
                      })
  stats::setNames(args[match(vapply(matched, as.character, ""), syms)], names(matched))
}

# The implementation of each exported adapter: the same arguments, with `rc`
# (corrections resolved by resolveCorrections()) in place of `corrections`.
# The exported adapter resolves its own `corrections` and calls it;
# runAdapters() calls it with the table it resolved for the build. A new
# adapter needs its row here.
adapterImplementations <- function() {
  list(adaptCLDFFootprint = cldfFootprintAdapt,
       adaptILC = ilcAdapt,
       adaptILCAfterECCC = ilcAfterECCCAdapt,
       adaptECCC = ecccAdapt,
       adaptECCCFireHistory = ecccFireHistoryAdapt)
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

# Whole-number years as integer. A blank value (NA, or empty text) is NA; any
# other value that is not a whole year within `bounds` (c(lower, upper)) stops
# the call, naming the `ids` and the values.
asYear <- function(x, field, caller, ids, bounds) {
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

# The years a source's date field may hold: 1900 to the current year.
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

# The sources whose records have versions: the end year of a retired one is not
# known to be a departure from the land.
versionedSources <- c("ilcLines", "ilcAreas")

# The inventory year of the ILC layers (a list named by source key, NULL for a
# layer not given): the one year their Current records state in
# YearOffOrChanged, blanks ignored. Stops if they state none or several, on an
# unknown Version, and on a layer that has records but no Current one.
ilcInventoryYear <- function(layers) {
  stated <- integer(0)
  blank <- 0L
  for (key in names(layers)) {
    if (!NROW(layers[[key]])) next
    d <- terra::values(layers[[key]])
    caller <- paste0("adaptILC: ", key)
    current <- d$Version %in% "Current"
    bad <- !current & !d$Version %in% "Historic"
    if (any(bad)) {
      stop(caller, ": Version must be Current or Historic, not: ",
           idList(paste0(d$UID[bad], " = ", d$Version[bad])), call. = FALSE)
    }
    if (!any(current)) {
      stop(caller, ": no Current record among ", nrow(d), ", so the layer would end with ",
           "its retired records: check that it was fetched whole", call. = FALSE)
    }
    # The last year for which the first year absent is still a public year.
    y <- asYear(ilcBlank(d$YearOffOrChanged[current]), "YearOffOrChanged", caller,
                d$UID[current], c(yearBounds()[1], publicYearBounds[2] - 1L))
    stated <- c(stated, y[!is.na(y)])
    blank <- blank + sum(is.na(y))
  }
  n <- table(stated)
  if (!length(n) && blank) {
    stop("adaptILC: none of the ", blank, " Current records states a YearOffOrChanged, so the ",
         "inventory year that start years are checked against is unknown", call. = FALSE)
  }
  if (length(n) > 1L) {
    stop("adaptILC: the Current records state more than one YearOffOrChanged, so the ",
         "inventory year is not clear: ",
         paste0(names(n), " (", n, ifelse(n == 1L, " record)", " records)"), collapse = ", "),
         call. = FALSE)
  }
  as.integer(names(n))
}

# An ILC year field with its sentinel -999 (no date) as NA.
ilcBlank <- function(x) {
  x[trimws(as.character(x)) %in% "-999"] <- NA
  x
}

# The first year counted (`on`, NA for an undated record) and the first year no
# longer counted (`off`) of the rows of an ILC layer. The reading of the date
# fields is in the adaptILC() documentation.
ilcYears <- function(d, key, inventory) {
  caller <- paste0("adaptILC: ", key)
  retired <- d$Version %in% "Historic"
  bounds <- c(yearBounds()[1], inventory)
  last <- asYear(ilcBlank(d$YearOffOrChanged), "YearOffOrChanged", caller, d$UID, bounds)
  on <- ilcBlank(d$YearOnLandscape)
  minus <- is.na(on) & !is.na(d$YearOnLandscape)
  on <- asYear(on, "YearOnLandscape", caller, d$UID, bounds)
  bad <- retired & (is.na(last) | (!is.na(on) & last < on))
  if (any(bad)) {
    stop(caller, ": Historic records need a YearOffOrChanged not before YearOnLandscape: ",
         idList(d$UID[bad]), call. = FALSE)
  }
  perLabel <- function(x) {
    n <- table(x)
    paste0(names(n), " (", n, ")", collapse = ", ")
  }
  if (any(retired)) {
    reason <- if (is.null(d$HistoricReason)) NA else trimws(as.character(d$HistoricReason))
    reason <- rep_len(reason, nrow(d))[retired]
    reason[is.na(reason) | !nzchar(reason)] <- "no reason given"
    message(caller, ": ", sum(retired), " retired (Historic) records, counted up ",
            "to YearOffOrChanged, by reason: ", perLabel(reason))
  }
  if (anyNA(on)) {
    message(caller, ": ", sum(is.na(on)), " records with no YearOnLandscape, ",
            "counted in every year before their end, by label: ",
            perLabel(d$DisturbanceType[is.na(on)]),
            if (any(minus)) paste0("; of these, -999 in UIDs ", idList(d$UID[minus])))
  }
  list(on = on, off = ifelse(retired, last + 1L, NA_integer_))
}

# Attribute rows shared by ILC lines and areas.
ilcAttr <- function(d, id, type, key, inventory) {
  years <- ilcYears(d, key, inventory)
  data.table::data.table(
    featureID = id, type = type, sourceType = as.character(d$DisturbanceType),
    status = "active", yearOn = years$on, yearOff = years$off,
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
