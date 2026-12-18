# Translation between typed disturbance features and the `disturbanceList` of the
# anthroDisturbance_Generator module. Two functions, both pure: features in,
# list out ([featuresToDisturbanceList()]); the layers the generator made in a
# step in, the new features out ([disturbanceListToFeatures()]). The class of a
# type and the geometry it is sent as are data: the generatorMaps registry.

# The message raised when a generator layer is not a flagged vector layer.
rasterModeMessage <- paste0("raster-mode generator layers are not supported; ",
                            "use vector generation")

# The classes the generator may simulate this contract year, and the geometry
# each takes. Fixed in code: a registry row cannot widen it.
contractSimClasses <- c("mining/mining" = "polygons", "roads/roads" = "lines")

# The class key ("<dataName>/<dataClass>") of each generatorMaps row.
mapClassKey <- function(maps) paste0(maps$dataName, "/", maps$dataClass)

# An empty layer of the given geometry with the columns the generator reads.
emptyGeneratorLayer <- function(geometry) {
  v <- emptyGeom(geometry)
  terra::values(v) <- data.frame(featureID = character(0), Class = character(0),
                                 createdInSimulationTime = integer(0),
                                 stringsAsFactors = FALSE)
  v
}

#' Send features to the generator as a `disturbanceList`
#'
#' Builds the nested list `disturbanceList[[dataName]][[dataClass]]` of
#' `SpatVector`s that the anthroDisturbance_Generator module reads as the
#' existing disturbance in `year`. Which class a type belongs to, and which
#' geometry set it is sent from, is the `generatorMaps` registry. Every class in
#' `maps` is present in the result, with zero rows if nothing is selected.
#'
#' A feature is sent when it is present in `year` and its status in `year` is in
#' `statuses` ([statusAt()]), its **effective** type (after any type
#' transition, not the baseline `type`) has a map for its geometry set, and it
#' comes from one of `inventories` when they are given. It is clipped to
#' `studyArea`. Each layer has the columns `featureID`, `Class` (the
#' `dataClass`) and `createdInSimulationTime` (the entry year of the feature
#' from [statusAt()]; `NA` when unknown).
#'
#' Records of every inventory that counts are sent as they are. Under the boreal
#' frameworks `ecccHuman2020` and `ilcAfterECCC` both count, and many newer ILC
#' records map again what ECCC has, so one road can reach the generator as two
#' records. Zones of influence are unions and count it once; a number of records
#' or a summed length counts it twice.
#'
#' Geometry policy: send, never coerce. A selected feature whose effective type
#' has no map, or whose geometry set is not the one the class takes (a road
#' drawn as a polygon), is not sent. It stays in the features. One message says
#' how many of each, by type, so the omission is visible.
#'
#' @param x A `disturbanceFeatures` object.
#' @param year A single whole year from 1 to 9999.
#' @param studyArea A polygon `SpatVector`; features are clipped to it. It is
#'   projected to `ESRI:102002` when it is in another CRS.
#' @param maps A generatorMaps registry (see [registry()]).
#' @param types A disturbanceTypes registry (see [registry()]); every type of
#'   `maps` must be in it.
#' @param statuses The statuses in `year` that are sent: values of
#'   [statusLevels()].
#' @param inventories `NULL` (no selection), or the inventories to send
#'   **observed** features from (the `inventory` of the sources registry, see
#'   [sourceInventories()]). Simulated and scenario features are always kept
#'   (subject to status, presence and the map), so the features the generator
#'   made earlier return to it. An observed feature whose `source` is empty or
#'   not in `sources` stops the call (as in [checkInventories()]).
#' @param sources The sources registry that gives each source its inventory.
#'   Used only when `inventories` is given. The caller passes the effective
#'   registry, with its overrides applied.
#' @return A named list of sectors (`dataName`), each a named list of
#'   `SpatVector`s (`dataClass`) in `ESRI:102002`.
#' @export
featuresToDisturbanceList <- function(x, year, studyArea, maps, types,
                                      statuses = c("active", "inactive"),
                                      inventories = NULL, sources = registry("sources")) {
  fail <- function(...) stop("featuresToDisturbanceList: ", ..., call. = FALSE)
  if (missing(types)) fail("types (the disturbanceTypes registry) is required")
  if (missing(maps)) fail("maps (the generatorMaps registry) is required")
  stopifnot(inherits(x, "disturbanceFeatures"))
  x <- upgradeFeatures(x)
  Y <- checkYear(year, "featuresToDisturbanceList")
  if (!inherits(studyArea, "SpatVector") || terra::geomtype(studyArea) != "polygons") {
    fail("studyArea must be a polygon SpatVector")
  }
  if (!is.data.frame(maps)) fail("maps must be a generatorMaps registry")
  validateRegistry("generatorMaps", maps)
  maps <- data.table::as.data.table(maps)
  if (!is.data.frame(types) || !"type" %in% names(types)) {
    fail("types must be a disturbanceTypes registry")
  }
  unknown <- setdiff(maps$type, types$type)
  if (length(unknown)) {
    fail("maps has type(s) not in the disturbanceTypes registry: ", idList(unknown))
  }
  if (!is.character(statuses) || !length(statuses) || anyNA(statuses) ||
      !all(statuses %in% statusLevels())) {
    fail("statuses must be values of statusLevels(): ", paste(statusLevels(), collapse = ", "))
  }
  if (!is.null(inventories) &&
      (!is.character(inventories) || !length(inventories) || anyNA(inventories))) {
    fail("inventories must be NULL or a non-empty character vector of inventory names")
  }
  if (!terra::same.crs(studyArea, featureCRS)) studyArea <- terra::project(studyArea, featureCRS)
  area <- terra::aggregate(studyArea)[, 0]

  a <- x$attr
  st <- statusAt(x, Y, types)
  keep <- st$present & st$status %in% statuses
  if (!is.null(inventories)) {
    si <- sourceInventories(sources)
    inv <- si$inventory[match(a$source, si$sourceKey)]
    observed <- a$origin %in% "observed"
    noInv <- keep & observed & is.na(inv)
    if (any(noInv)) {
      fail("observed features whose source is not in the sources registry: ",
           idList(a$featureID[noInv]), " (sources ",
           idList(ifelse(is.na(a$source[noInv]), "NA", a$source[noInv])), ")")
    }
    keep <- keep & (!observed | inv %in% inventories)
  }
  geomOf <- rep(NA_character_, nrow(a))
  for (set in c("lines", "polygons", "points")) {
    geomOf[a$featureID %in% x[[set]]$featureID] <- set
  }
  effType <- st$type
  m <- match(paste(effType, geomOf), paste(maps$type, maps$geometry))
  sent <- keep & !is.na(m)
  left <- keep & !sent
  if (any(left)) {
    noMap <- left & !effType %in% maps$type
    lab <- ifelse(noMap, effType, paste0(effType, " (", geomOf, ")"))
    tab <- table(lab[left])
    message("featuresToDisturbanceList: ", sum(left), " features present in ", Y,
            " are not sent to the generator (a type with no generator mapping, or a ",
            "geometry the class does not take) and stay in the features: ",
            paste0(names(tab), ": ", as.integer(tab), collapse = "; "))
  }

  cls <- mapClassKey(maps)
  out <- list()
  for (k in unique(cls)) {
    row1 <- maps[match(k, cls), ]
    geom <- row1$geometry
    ids <- a$featureID[sent][cls[m[sent]] == k]
    lay <- emptyGeneratorLayer(geom)
    if (length(ids)) {
      v <- x[[geom]]
      v <- v[match(ids, v$featureID), "featureID"]
      v <- terra::intersect(v, area)
      v <- v[!terra::is.empty(v), "featureID"]
      if (anyDuplicated(v$featureID)) v <- terra::aggregate(v, by = "featureID")[, "featureID"]
      if (nrow(v)) {
        v <- v[order(match(v$featureID, ids)), ]
        i <- match(v$featureID, a$featureID)
        terra::values(v) <- data.frame(featureID = v$featureID, Class = row1$dataClass,
                                       createdInSimulationTime = as.integer(st$entryYear[i]),
                                       stringsAsFactors = FALSE)
        lay <- v
      }
    }
    if (is.null(out[[row1$dataName]])) out[[row1$dataName]] <- list()
    out[[row1$dataName]][[row1$dataClass]] <- lay
  }
  out
}

#' Take the features the generator made in a step
#'
#' Converts the layers of one generator step, `currentDisturbanceLayer[["Year<t>"]]`,
#' into a `disturbanceFeatures` object of **new** features only: the delta the
#' caller merges with [mergeFeatures()]. A row is new when its
#' `generatedThisStep` is `TRUE` and it carries no `featureID` (the features
#' that went in, [featuresToDisturbanceList()], keep theirs). Retained and
#' unchanged layers contribute nothing.
#'
#' New features get `origin` `simulated`, `originModule` `module`, status
#' `active`, `yearOn` `year`, the type that `simTypes` gives their class, and,
#' for lines, `widthM` equal to the `defaultWidthM` of that type. Their IDs
#' are `"<module>:<year>:<n>"`, with `n` counting from 1 over the sectors, then
#' the classes, then the rows of each layer, in the order of `layers`. The same
#' `layers` always give the same IDs.
#'
#' Only the class and geometry pairs of this contract year may be simulated,
#' `mining/mining` (polygons) and `roads/roads` (lines), whatever `maps` says: a
#' `simulatable` row for any other pair stops the call. Repeated sector or class
#' names in `layers` stop it too.
#'
#' Stops, naming the layer, and never coerces:
#' * a layer that is a `SpatRaster` (raster-mode generation), is not a
#'   `SpatVector`, or lacks the logical `generatedThisStep` column (a layer
#'   from a generator without it, or a raster-mode result);
#' * a class with new rows that is not a key of `simTypes`;
#' * a new row of a geometry other than the class takes;
#' * a generated row that carries one of our `featureID`s: an existing feature
#'   was enlarged, and its growth cannot be a new feature (Enlarging classes
#'   are not supported).
#'
#' @param layers The list `currentDisturbanceLayer[["Year<t>"]]`: sectors of
#'   classes of `SpatVector`s with a `generatedThisStep` column. `NULL` or an
#'   empty list gives a delta with no features.
#' @param year A single whole year from 1 to 9999.
#' @param simTypes A required named character vector: names are class keys
#'   `"<dataName>/<dataClass>"`, values the type given to the new features.
#'   Each key must be a class with a simulatable map and each value a type that
#'   is `simulatable` for that class in `maps`.
#' @param maps A generatorMaps registry.
#' @param types A disturbanceTypes registry; every type of `maps` must be in it.
#' @param module The generator module name, used in the IDs and `originModule`.
#' @return A `disturbanceFeatures` object in `ESRI:102002`.
#' @export
disturbanceListToFeatures <- function(layers, year, simTypes, maps, types,
                                      module = "anthroDisturbance_Generator") {
  fail <- function(...) stop("disturbanceListToFeatures: ", ..., call. = FALSE)
  if (missing(simTypes)) fail("simTypes is required: a named character vector, e.g. ",
                              "c(\"mining/mining\" = \"mineActive\")")
  if (missing(maps)) fail("maps (the generatorMaps registry) is required")
  if (missing(types)) fail("types (the disturbanceTypes registry) is required")
  Y <- checkYear(year, "disturbanceListToFeatures")
  if (length(module) != 1L || !is.character(module) || is.na(module) || !nzchar(module)) {
    fail("module must be a single non-empty string")
  }
  if (!is.data.frame(maps)) fail("maps must be a generatorMaps registry")
  validateRegistry("generatorMaps", maps)
  maps <- data.table::as.data.table(maps)
  if (!is.data.frame(types) || !"type" %in% names(types)) {
    fail("types must be a disturbanceTypes registry")
  }
  unknown <- setdiff(maps$type, types$type)
  if (length(unknown)) {
    fail("maps has type(s) not in the disturbanceTypes registry: ", idList(unknown))
  }
  cls <- mapClassKey(maps)
  # each row against the geometry of its own class
  expected <- unname(contractSimClasses[cls])
  offContract <- maps$simulatable & (is.na(expected) | maps$geometry != expected)
  if (any(offContract)) {
    fail("maps marks simulatable a class and geometry outside this contract year (",
         paste0(names(contractSimClasses), " ", contractSimClasses, collapse = ", "), "): ",
         idList(paste0(cls[offContract], " ", maps$geometry[offContract])))
  }
  simClasses <- unique(cls[maps$simulatable])
  if (!is.character(simTypes) || (length(simTypes) && (is.null(names(simTypes)) ||
      anyNA(names(simTypes)) || any(!nzchar(names(simTypes))) || anyNA(simTypes)))) {
    fail("simTypes must be a named character vector (class key to type) with no NA")
  }
  if (anyDuplicated(names(simTypes))) {
    fail("duplicate class key in simTypes: ", idList(names(simTypes)[duplicated(names(simTypes))]))
  }
  for (k in names(simTypes)) {
    if (!k %in% simClasses) {
      fail("simTypes key ", k, " is not a class the generator may simulate (classes with a ",
           "simulatable map: ", paste(simClasses, collapse = ", "), ")")
    }
    ok <- maps$simulatable & cls == k & maps$type == simTypes[[k]]
    if (!any(ok)) {
      fail("simTypes: type ", simTypes[[k]], " is not simulatable for ", k, " (simulatable: ",
           paste(maps$type[maps$simulatable & cls == k], collapse = ", "), ")")
    }
  }

  if (is.null(layers)) layers <- list()
  if (!is.list(layers) || inherits(layers, c("SpatVector", "SpatRaster"))) {
    fail(rasterModeMessage, " (layers must be a list of sectors of classes)")
  }
  if (length(layers) && (is.null(names(layers)) || any(!nzchar(names(layers))))) {
    fail("layers must be a named list of sectors")
  }
  if (anyDuplicated(names(layers))) {
    fail("repeated sector in layers: ", idList(names(layers)[duplicated(names(layers))]))
  }
  attrs <- list()
  geoms <- list()
  n <- 0L
  for (sec in names(layers)) {
    classes <- layers[[sec]]
    if (is.null(classes)) next
    if (!is.list(classes) || inherits(classes, c("SpatVector", "SpatRaster"))) {
      fail(sec, ": ", rasterModeMessage, " (the sector must be a list of classes)")
    }
    if (length(classes) && (is.null(names(classes)) || any(!nzchar(names(classes))))) {
      fail(sec, ": the sector must be a named list of classes")
    }
    if (anyDuplicated(names(classes))) {
      fail(sec, ": repeated class in the sector: ", idList(names(classes)[duplicated(names(classes))]))
    }
    for (cl in names(classes)) {
      lay <- classes[[cl]]
      if (is.null(lay)) next
      key <- paste0(sec, "/", cl)
      if (!inherits(lay, "SpatVector")) {
        fail(key, ": ", rasterModeMessage, " (", paste(class(lay), collapse = "/"),
             " is not a SpatVector)")
      }
      vals <- terra::values(lay)
      if (!"generatedThisStep" %in% names(vals) || !is.logical(vals$generatedThisStep)) {
        fail(key, ": ", rasterModeMessage, " (the layer has no logical generatedThisStep ",
             "column: a generator without the marked deltas, or raster-mode output)")
      }
      flag <- vals$generatedThisStep
      if (anyNA(flag)) fail(key, ": generatedThisStep has NA values")
      if (!any(flag)) next
      fid <- if ("featureID" %in% names(vals)) as.character(vals$featureID) else rep(NA_character_, nrow(lay))
      has <- !is.na(fid) & nzchar(fid)
      grew <- flag & has
      if (any(grew)) {
        fail(key, ": ", sum(grew), " generated rows carry a featureID (", idList(fid[grew]),
             "): an existing feature was enlarged. Enlarging classes are not supported, ",
             "their growth would be lost")
      }
      if (!key %in% names(simTypes)) {
        fail(key, ": the generator made ", sum(flag), " new rows in a class that is not in ",
             "simTypes (", paste(names(simTypes), collapse = ", "), ")")
      }
      geom <- contractSimClasses[[key]]
      if (terra::geomtype(lay) != geom) {
        fail(key, ": new rows are ", terra::geomtype(lay), " but the class takes ", geom,
             " (geometry mismatch)")
      }
      if (!nzchar(terra::crs(lay))) fail(key, ": the layer has no CRS")
      sel <- lay[flag, 0]
      if (!terra::same.crs(sel, featureCRS)) sel <- terra::project(sel, featureCRS)
      k <- nrow(sel)
      ids <- paste0(module, ":", Y, ":", n + seq_len(k))
      n <- n + k
      type <- simTypes[[key]]
      width <- rep(NA_real_, k)
      if (geom == "lines") {
        width[] <- types$defaultWidthM[match(type, types$type)]
      }
      attrs[[key]] <- data.frame(
        featureID = ids, type = type, status = "active", yearOn = Y, origin = "simulated",
        originModule = module, widthM = width, stringsAsFactors = FALSE)
      sel$featureID <- ids
      geoms[[key]] <- sel
    }
  }
  out <- newFeatures()
  for (key in names(attrs)) {
    attr <- attrs[[key]]
    attr$yearOn <- as.integer(attr$yearOn)
    out <- addFeatures(out, attr, geoms[[key]])
  }
  validateFeatures(out, types = types)
  out
}
