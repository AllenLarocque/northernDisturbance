# Translation between typed features and the generator's disturbanceList (Task 4).
# Hand-built fixtures in ESRI:102002; no network, no generator module.
gnCrs <- "ESRI:102002"
gnMaps <- function() registry("generatorMaps")
gnTypes <- function(...) registry("disturbanceTypes", data.frame(..., stringsAsFactors = FALSE))

# A study area: the square 0..10000 m.
gnArea <- function(x0 = 0, x1 = 10000) {
  terra::vect(sprintf("POLYGON ((%s 0, %s 0, %s 10000, %s 10000, %s 0))", x0, x1, x1, x0, x0),
              crs = gnCrs)
}
gnWkt <- function(kind, x0, y0 = 1000, s = 500) {
  if (kind == "line") return(sprintf("LINESTRING (%s %s, %s %s)", x0, y0, x0 + s, y0))
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x0 + s, y0, x0 + s, y0 + s,
          x0, y0 + s, x0, y0)
}
# One feature per row of `d` (id, type, kind line|poly, x0, yearOn, source, y0), added by geometry set.
gnFeats <- function(d) {
  d$kind <- if (is.null(d$kind)) "poly" else d$kind
  if (is.null(d$x0)) d$x0 <- seq_len(nrow(d)) * 1000
  if (is.null(d$yearOn)) d$yearOn <- 2010L
  if (is.null(d$source)) d$source <- NA_character_
  x <- newFeatures()
  for (k in unique(d$kind)) {
    s <- d[d$kind == k, , drop = FALSE]
    attr <- data.frame(featureID = s$id, type = s$type, status = "active",
                       yearOn = as.integer(s$yearOn), origin = "observed",
                       source = as.character(s$source), stringsAsFactors = FALSE)
    g <- terra::vect(vapply(seq_len(nrow(s)), function(i) gnWkt(k, s$x0[i], if (is.null(s$y0)) 1000 else s$y0[i]), ""),
                     crs = gnCrs)
    g$featureID <- s$id
    x <- addFeatures(x, attr, g)
  }
  x
}
gnInV <- function(x, year = 2019L, area = gnArea(), types = registry("disturbanceTypes"), ...) {
  featuresToDisturbanceList(x, year, area, gnMaps(), types, ...)
}
gnIn <- function(...) suppressMessages(gnInV(...))   # gnInV keeps the message

test_that("the generatorMaps registry ships, validates and keys on type and geometry", {
  expect_identical(registryKeys()$generatorMaps, c("type", "geometry"))
  expect_identical(names(registryColumns("generatorMaps")),
                   c("type", "geometry", "dataName", "dataClass", "simulatable", "source", "evidence"))
  m <- gnMaps()
  expect_invisible(validateRegistry("generatorMaps", m))
  sim <- m[simulatable == TRUE]
  expect_setequal(paste(sim$dataName, sim$dataClass, sim$geometry), c("mining mining polygons", "roads roads lines"))
  expect_true(all(m$type %in% registry("disturbanceTypes")$type))
  expect_false("marinePort" %in% m$type)
})

test_that("generatorMaps validation refuses an unmappable table", {
  m <- data.table::copy(gnMaps())
  bad <- data.table::copy(m); bad$geometry[1] <- "points"
  expect_error(validateRegistry("generatorMaps", bad), "geometry must be")
  bad <- data.table::copy(m); bad$simulatable[1] <- NA
  expect_error(validateRegistry("generatorMaps", bad), "simulatable must be TRUE or FALSE")
  # one class holds one geometry (a SpatVector holds one)
  bad <- rbind(m, data.table::data.table(type = "mineActive", geometry = "lines", dataName = "mining",
                                         dataClass = "mining", simulatable = FALSE, source = NA_character_,
                                         evidence = "Assumption: test"))
  expect_error(validateRegistry("generatorMaps", bad), "one geometry")
  # one type maps to one class
  bad <- rbind(m, data.table::data.table(type = "mineActive", geometry = "lines", dataName = "roads",
                                         dataClass = "roads", simulatable = FALSE, source = NA_character_,
                                         evidence = "Assumption: test"))
  expect_error(validateRegistry("generatorMaps", bad), "one class")
  bad <- data.table::copy(m); bad$dataName[1] <- "mining/x"
  expect_error(validateRegistry("generatorMaps", bad), "dataName and dataClass")
})

test_that("in: a road and a mine at 2019 become one line and one polygon", {
  x <- gnFeats(data.frame(id = c("r1", "m1"), type = c("allSeasonRoad", "mineActive"),
                          kind = c("line", "poly"), yearOn = c(2015L, 2012L)))
  dl <- gnIn(x)
  expect_setequal(names(dl), c("mining", "roads"))
  roads <- dl$roads$roads
  mines <- dl$mining$mining
  expect_s4_class(roads, "SpatVector")
  expect_identical(terra::geomtype(roads), "lines")
  expect_identical(terra::geomtype(mines), "polygons")
  expect_identical(names(roads), c("featureID", "Class", "createdInSimulationTime"))
  expect_identical(names(mines), c("featureID", "Class", "createdInSimulationTime"))
  expect_identical(roads$featureID, "r1")
  expect_identical(roads$Class, "roads")
  expect_identical(roads$createdInSimulationTime, 2015L)
  expect_identical(mines$featureID, "m1")
  expect_identical(mines$Class, "mining")
  expect_identical(mines$createdInSimulationTime, 2012L)
  expect_true(terra::same.crs(roads, gnCrs))
})

test_that("in: a recovered or removed road is absent; yearOn after the year is absent", {
  x <- gnFeats(data.frame(id = c("rec", "rem", "fut", "ok"), type = "allSeasonRoad", kind = "line",
                          yearOn = c(2015L, 2012L, 2025L, 2012L)))
  x <- setStatus(x, "rem", "removed", 2017L, source = "test")
  tp <- gnTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:3@yearOn")
  # rec: entry 2015, recovered from 2018. ok has the same rule: entry 2012, recovered 2015 -> absent too
  dl <- gnIn(x, 2019L, types = tp)
  expect_equal(nrow(dl$roads$roads), 0L)
  tp2 <- gnTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:30@yearOn")
  dl <- gnIn(x, 2019L, types = tp2)
  expect_setequal(dl$roads$roads$featureID, c("rec", "ok"))     # removed 2017, not yet on in 2019
  dl <- gnIn(x, 2026L, types = tp2)
  expect_setequal(dl$roads$roads$featureID, c("rec", "fut", "ok"))
  # the recovered one is absent once its rule says so
  tp3 <- gnTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:5@yearOn")
  tp4 <- gnTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:4@yearOn")
  expect_identical(gnIn(x, 2019L, types = tp4)$roads$roads$featureID, character(0))   # rec 2015+4
  y <- gnFeats(data.frame(id = c("a", "b"), type = "allSeasonRoad", kind = "line", yearOn = c(2015L, 2000L)))
  expect_identical(gnIn(y, 2019L, types = tp3)$roads$roads$featureID, "a")
})

test_that("in: statuses selects, and an inUse = FALSE type reads inactive", {
  x <- gnFeats(data.frame(id = c("open", "closed"), type = c("mineActive", "mineClosed")))
  expect_setequal(gnIn(x)$mining$mining$featureID, c("open", "closed"))
  expect_identical(gnIn(x, statuses = "active")$mining$mining$featureID, "open")
  expect_identical(gnIn(x, statuses = "inactive")$mining$mining$featureID, "closed")
})

test_that("in: the effective type, not the baseline type, picks the class", {
  x <- gnFeats(data.frame(id = c("cut", "road"), type = c("cutline", "winterRoad"), kind = "line"))
  expect_equal(nrow(gnIn(x)$roads$roads), 1L)
  expect_identical(gnIn(x)$roads$roads$featureID, "road")
  x <- setStatus(x, "cut", "active", 2016L, type = "winterRoad", source = "test")
  x <- setStatus(x, "road", "active", 2016L, type = "cutline", source = "test")
  expect_identical(gnIn(x, 2019L)$roads$roads$featureID, "cut")
  expect_identical(sort(gnIn(x, 2015L)$roads$roads$featureID), "road")
})

test_that("in: a geometry not mapped is not sent and is counted; so is a type with no mapping", {
  x <- gnFeats(data.frame(id = c("rp", "r1", "mp1", "mp2", "pl"),
                          type = c("allSeasonRoad", "allSeasonRoad", "marinePort", "marinePort", "powerline"),
                          kind = c("poly", "line", "poly", "poly", "line")))
  msgs <- testthat::capture_messages(dl <- gnInV(x))
  txt <- paste(msgs, collapse = "\n")
  expect_identical(dl$roads$roads$featureID, "r1")
  expect_equal(nrow(dl$mining$mining), 0L)
  expect_match(txt, "allSeasonRoad \\(polygons\\): 1")
  expect_match(txt, "marinePort: 2")
  expect_match(txt, "powerline: 1")
  expect_match(txt, "stay in the features")
  # features that are not selected (not present) are not counted
  y <- gnFeats(data.frame(id = "mp", type = "marinePort", yearOn = 2030L))
  expect_silent(gnInV(y, 2019L))
})

test_that("in: a feature half outside the study area is clipped; one outside is dropped", {
  x <- gnFeats(data.frame(id = c("half", "out", "poly"), type = c("allSeasonRoad", "allSeasonRoad", "mineActive"),
                          kind = c("line", "line", "poly"), x0 = c(9800, 20000, 9800)))
  dl <- gnIn(x)
  expect_identical(dl$roads$roads$featureID, "half")
  expect_equal(as.numeric(terra::perim(dl$roads$roads)), 200, tolerance = 1e-6)
  expect_equal(as.numeric(terra::expanse(dl$mining$mining, transform = FALSE)), 200 * 500, tolerance = 1e-6)
  # a study area given in another CRS is projected
  sa <- terra::project(gnArea(), "EPSG:4326")
  expect_equal(nrow(gnIn(x, area = sa)$roads$roads), 1L)
})

test_that("in: empty input gives every mapped class with zero rows, typed", {
  dl <- gnIn(newFeatures())
  expect_setequal(names(dl), c("mining", "roads"))
  for (lay in list(dl$mining$mining, dl$roads$roads)) {
    expect_s4_class(lay, "SpatVector")
    expect_equal(nrow(lay), 0L)
    expect_identical(names(lay), c("featureID", "Class", "createdInSimulationTime"))
  }
  # features present but none selected: the same
  x <- gnFeats(data.frame(id = "m", type = "mineActive", yearOn = 2030L))
  expect_equal(nrow(gnIn(x, 2019L)$mining$mining), 0L)
})

test_that("in: inventories select observed features by source; other origins are kept", {
  x <- gnFeats(data.frame(id = c("a", "b"), type = "allSeasonRoad", kind = "line",
                          source = c("ilcLines", "ecccHumanLines")))
  expect_setequal(gnIn(x)$roads$roads$featureID, c("a", "b"))
  expect_identical(gnIn(x, inventories = "ilc")$roads$roads$featureID, "a")
  expect_setequal(gnIn(x, inventories = c("ilc", "ecccHuman2020"))$roads$roads$featureID, c("a", "b"))
  expect_equal(nrow(gnIn(x, inventories = "cldf2019")$roads$roads), 0L)
  expect_error(gnIn(x, inventories = character(0)), "inventories")
  # an observed feature whose source is empty or unknown stops, as in checkInventories()
  y <- gnFeats(data.frame(id = c("a", "c"), type = "allSeasonRoad", kind = "line",
                          source = c("ilcLines", NA)))
  expect_error(gnIn(y, inventories = "ilc"), "source.*not in the sources registry")
  z <- gnFeats(data.frame(id = "d", type = "allSeasonRoad", kind = "line", source = "nope"))
  expect_error(gnIn(z, inventories = "ilc"), "nope")
  expect_equal(nrow(gnIn(y)$roads$roads), 2L)    # no filter, no check
  # simulated and scenario features are kept whatever their source
  s <- gnFeats(data.frame(id = c("a", "sim", "scn"), type = "allSeasonRoad", kind = "line",
                          source = c("ilcLines", NA, NA)))
  s$attr[featureID == "sim", origin := "simulated"]
  s$attr[featureID == "scn", origin := "scenario"]
  expect_setequal(gnIn(s, inventories = "cldf2019")$roads$roads$featureID, c("sim", "scn"))
  expect_setequal(gnIn(s, inventories = "ilc")$roads$roads$featureID, c("a", "sim", "scn"))
})

test_that("in: arguments are checked", {
  x <- gnFeats(data.frame(id = "m", type = "mineActive"))
  expect_error(featuresToDisturbanceList(x, 2019L, gnArea(), gnMaps()), "types")
  expect_error(gnIn(x, year = c(2019L, 2020L)), "year")
  m <- data.table::copy(gnMaps()); m$type[1] <- "notAType"
  expect_error(featuresToDisturbanceList(x, 2019L, gnArea(), m, registry("disturbanceTypes")), "notAType")
  expect_error(gnIn(x, statuses = "gone"), "statuses")
  expect_error(featuresToDisturbanceList(x, 2019L, "area", gnMaps(), registry("disturbanceTypes")), "studyArea")
})

# ---- out ---------------------------------------------------------------

gnSim <- c("mining/mining" = "mineActive", "roads/roads" = "winterRoad")
gnLayer <- function(kind, ids = NA_character_, flag = TRUE, x0 = 2000, class = "roads", n = max(1L, length(flag))) {
  wkt <- vapply(seq_len(n), function(i) gnWkt(kind, x0 + (i - 1) * 1000, 3000), "")
  v <- terra::vect(wkt, crs = gnCrs)
  v$Class <- rep(class, n)
  v$featureID <- rep(ids, length.out = n)
  v$createdInSimulationTime <- rep(2025L, n)
  if (!is.null(flag)) v$generatedThisStep <- rep(flag, length.out = n)
  v
}
gnOutList <- function() {
  list(mining = list(mining = gnLayer("poly", flag = TRUE, class = "mining"),
                     potentialMining = gnLayer("poly", flag = FALSE, class = "potentialMining")),
       roads = list(roads = rbind(gnLayer("line", flag = TRUE, x0 = 4000),
                                  gnLayer("line", ids = "old1", flag = FALSE, x0 = 6000))))
}
gnOut <- function(layers, year = 2029L, simTypes = gnSim, ...) {
  disturbanceListToFeatures(layers, year, simTypes, gnMaps(), registry("disturbanceTypes"), ...)
}

test_that("out: new mine and road become features with sector, class, row ids", {
  lay <- gnOutList()
  d <- gnOut(lay)
  expect_s3_class(d, "disturbanceFeatures")
  a <- d$attr
  expect_identical(a$featureID, c("anthroDisturbance_Generator:2029:1", "anthroDisturbance_Generator:2029:2"))
  expect_identical(a$type, c("mineActive", "winterRoad"))
  expect_true(all(a$status == "active"))
  expect_true(all(a$yearOn == 2029L))
  expect_true(all(a$origin == "simulated"))
  expect_true(all(a$originModule == "anthroDisturbance_Generator"))
  expect_identical(a$widthM, c(NA, registry("disturbanceTypes")[type == "winterRoad"]$defaultWidthM))
  expect_equal(nrow(d$polygons), 1L)
  expect_equal(nrow(d$lines), 1L)
  expect_identical(d$lines$featureID, "anthroDisturbance_Generator:2029:2")
  expect_identical(names(d$lines), "featureID")
  expect_true(terra::same.crs(d$lines, gnCrs))
  # the retained line with our featureID is not in the delta
  expect_false("old1" %in% a$featureID)
  # a repeat call on the same input gives identical ids; the module name is the id prefix
  expect_identical(gnOut(lay)$attr$featureID, a$featureID)
  expect_identical(gnOut(lay, module = "otherModule")$attr$featureID, c("otherModule:2029:1", "otherModule:2029:2"))
  expect_identical(gnOut(lay, module = "otherModule")$attr$originModule[1], "otherModule")
})

test_that("out: the delta merges with existing features", {
  lay <- gnOutList()
  d <- gnOut(lay)
  x <- gnFeats(data.frame(id = "m1", type = "mineActive"))
  m <- mergeFeatures(x, d, types = registry("disturbanceTypes"))
  expect_equal(nrow(m$attr), 3L)
  expect_identical(statusAt(m, 2030L)$status, rep("active", 3L))
  expect_identical(gnIn(m, 2030L)$mining$mining$createdInSimulationTime, c(2010L, 2029L))
  # merge and resend with an inventory selection: the earlier simulated mine and road come back
  x2 <- gnFeats(data.frame(id = "ilcRoad", type = "allSeasonRoad", kind = "line", source = "ilcLines"))
  m2 <- mergeFeatures(x2, d, types = registry("disturbanceTypes"))
  back <- gnIn(m2, 2030L, inventories = "ilc")
  expect_setequal(back$roads$roads$featureID, c("ilcRoad", "anthroDisturbance_Generator:2029:2"))
  expect_identical(back$mining$mining$featureID, "anthroDisturbance_Generator:2029:1")
  # the numbering follows the layers' order: roads before mining gives roads :1
  d2 <- gnOut(lay[c("roads", "mining")])
  expect_identical(d2$attr$type, c("winterRoad", "mineActive"))
})

test_that("out: rows retained or unchanged contribute nothing; zero new rows is a valid delta", {
  lay <- gnOutList()
  lay$mining$mining$generatedThisStep <- FALSE
  lay$roads$roads$generatedThisStep <- FALSE
  d <- gnOut(lay)
  expect_equal(nrow(d$attr), 0L)
  expect_s3_class(d, "disturbanceFeatures")
  expect_s3_class(mergeFeatures(gnFeats(data.frame(id = "m1", type = "mineActive")), d), "disturbanceFeatures")
})

test_that("out: an empty list, a NULL layer, and an initially empty mining$mining give zero rows", {
  expect_equal(nrow(gnOut(list())$attr), 0L)
  expect_equal(nrow(gnOut(list(mining = list(), roads = NULL))$attr), 0L)
  expect_equal(nrow(gnOut(list(mining = list(mining = NULL)))$attr), 0L)
  e <- gnLayer("poly", flag = TRUE, class = "mining")[0, ]
  expect_equal(nrow(e), 0L)
  expect_true("generatedThisStep" %in% names(e))
  d <- gnOut(list(mining = list(mining = e), roads = list(roads = gnLayer("line", flag = TRUE))))
  expect_identical(d$attr$type, "winterRoad")
  expect_identical(d$attr$featureID, "anthroDisturbance_Generator:2029:1")
  expect_equal(nrow(gnOut(list(mining = list(mining = e)))$attr), 0L)
})

test_that("out: ids number consecutively over rows of a layer, and a repeat is identical", {
  lay <- list(mining = list(mining = gnLayer("poly", flag = c(TRUE, FALSE, TRUE, TRUE), class = "mining")),
              roads = list(roads = gnLayer("line", flag = c(TRUE, TRUE))))
  d <- gnOut(lay)
  expect_identical(d$attr$featureID, paste0("anthroDisturbance_Generator:2029:", 1:5))
  expect_identical(d$attr$type, c(rep("mineActive", 3), rep("winterRoad", 2)))
  expect_identical(gnOut(lay)$attr, d$attr)
  expect_equal(terra::geom(gnOut(lay)$polygons), terra::geom(d$polygons))
})

test_that("out: a layer in another CRS is projected to the feature CRS", {
  v <- terra::project(gnLayer("line", flag = TRUE), "EPSG:3005")
  d <- gnOut(list(roads = list(roads = v)))
  expect_true(terra::same.crs(d$lines, gnCrs))
  expect_equal(as.numeric(terra::perim(d$lines)), 500, tolerance = 1)
})

test_that("out: raster-mode and unflagged layers stop with a clear message; nothing is coerced", {
  r <- terra::rast(nrows = 4, ncols = 4, vals = 1, crs = gnCrs)
  expect_error(gnOut(list(mining = list(mining = r))), "raster-mode generator layers are not supported; use vector generation")
  expect_error(gnOut(list(mining = list(mining = gnLayer("poly", flag = NULL, class = "mining")))),
               "raster-mode generator layers are not supported; use vector generation")
  # also for a class that is not simulated, and for an empty layer without the column
  expect_error(gnOut(list(oilGas = list(seismicLines = gnLayer("line", flag = NULL)))),
               "use vector generation")
  e <- gnLayer("poly", flag = TRUE)[0, ]
  e$generatedThisStep <- NULL
  expect_error(gnOut(list(mining = list(mining = e))), "use vector generation")
  expect_error(gnOut(list(mining = list(mining = "x"))), "use vector generation")
  na <- gnLayer("poly", flag = NA, class = "mining")
  expect_error(gnOut(list(mining = list(mining = na))), "NA")
})

test_that("out: simTypes is required and limited to simulatable classes and types", {
  lay <- gnOutList()
  expect_error(disturbanceListToFeatures(lay, 2029L, maps = gnMaps(), types = registry("disturbanceTypes")), "simTypes")
  expect_error(gnOut(lay, simTypes = c("oilGas/seismicLines" = "seismic")), "oilGas/seismicLines")
  expect_error(gnOut(lay, simTypes = c(gnSim, "oilGas/seismicLines" = "seismic")), "oilGas/seismicLines")
  expect_error(gnOut(lay, simTypes = unname(gnSim)), "named")
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "highway", "roads/roads" = "winterRoad")), "highway")
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "winterRoad", "roads/roads" = "winterRoad")), "winterRoad")
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "mineClosed", "roads/roads" = "winterRoad")), "mineClosed")
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "nonsense", "roads/roads" = "winterRoad")), "nonsense")
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "mineActive", "mining/mining" = "mineActive")), "duplicate")
  # a class that generated rows but is not in simTypes
  expect_error(gnOut(lay, simTypes = c("mining/mining" = "mineActive")), "roads/roads")
  # another simulatable type for the class is accepted
  d <- gnOut(lay, simTypes = c("mining/mining" = "mineActive", "roads/roads" = "allSeasonRoad"))
  expect_identical(d$attr$type, c("mineActive", "allSeasonRoad"))
  expect_identical(d$attr$widthM[2], 10)
})

test_that("out: enlarged features and a geometry the class does not accept stop", {
  lay <- gnOutList()
  lay$roads$roads$featureID[1] <- "r-old"      # a TRUE row on one of our features: it grew
  expect_error(gnOut(lay), "Enlarging")
  lay2 <- list(roads = list(roads = gnLayer("poly", flag = TRUE)))
  expect_error(gnOut(lay2), "geometry")
})

test_that("in: a feature that crosses two parts of the study area stays one feature", {
  area <- terra::vect(c("POLYGON ((0 0, 3000 0, 3000 10000, 0 10000, 0 0))",
                        "POLYGON ((4000 0, 10000 0, 10000 10000, 4000 10000, 4000 0))"), crs = gnCrs)
  x <- gnFeats(data.frame(id = "long", type = "winterRoad", kind = "line", x0 = 2000))
  x$lines <- terra::vect("LINESTRING (2000 1000, 5000 1000)", crs = gnCrs)
  x$lines$featureID <- "long"
  dl <- gnIn(x, area = area)
  expect_identical(dl$roads$roads$featureID, "long")
  expect_equal(nrow(dl$roads$roads), 1L)
  expect_equal(as.numeric(terra::perim(dl$roads$roads)), 1000 + 1000, tolerance = 1e-6)
})

test_that("maps may be a data.table or a plain data.frame", {
  x <- gnFeats(data.frame(id = c("r", "m"), type = c("allSeasonRoad", "mineActive"), kind = c("line", "poly")))
  types <- registry("disturbanceTypes")
  for (mp in list(gnMaps(), as.data.frame(gnMaps()))) {
    dl <- featuresToDisturbanceList(x, 2019L, gnArea(), mp, types)
    expect_identical(dl$roads$roads$featureID, "r")
    expect_identical(dl$mining$mining$featureID, "m")
    lay <- list(roads = list(roads = gnLayer("line", flag = TRUE)))
    expect_identical(disturbanceListToFeatures(lay, 2029L, c("roads/roads" = "winterRoad"), mp, types)$attr$type,
                     "winterRoad")
  }
})

test_that("only the contract-year class and geometry pairs may be simulated, whatever the registry says", {
  extra <- data.table::data.table(type = "seismic", geometry = "lines", dataName = "oilGas",
                                  dataClass = "seismicLines", simulatable = TRUE, source = NA_character_,
                                  evidence = "Assumption: test override")
  m <- rbind(gnMaps(), extra)
  lay <- gnOutList()
  expect_error(disturbanceListToFeatures(lay, 2029L, gnSim, m, registry("disturbanceTypes")), "oilGas/seismicLines")
  expect_error(disturbanceListToFeatures(lay, 2029L, c(gnSim, "oilGas/seismicLines" = "seismic"), m,
                                         registry("disturbanceTypes")), "oilGas/seismicLines")
  # the right class with another geometry is no better
  m2 <- data.table::copy(gnMaps()); m2[type %in% c("mineActive", "mineClosed", "mineralExploration", "quarry"), geometry := "lines"]
  lineMine <- list(mining = list(mining = gnLayer("line", flag = TRUE, class = "mining")))   # matches the invalid map
  expect_error(disturbanceListToFeatures(lineMine, 2029L, gnSim, m2, registry("disturbanceTypes")),
               "outside this contract year")
  expect_error(disturbanceListToFeatures(lay, 2029L, gnSim, m2, registry("disturbanceTypes")),
               "outside this contract year")
  # and the reverse: roads mapped to polygons
  m4 <- data.table::copy(gnMaps()); m4[dataClass == "roads", geometry := "polygons"]
  expect_error(disturbanceListToFeatures(list(roads = list(roads = gnLayer("poly", flag = TRUE))), 2029L, gnSim, m4,
                                         registry("disturbanceTypes")), "outside this contract year")
  # an extra simulatable type on an allowed pair is still fine
  m3 <- data.table::copy(gnMaps()); m3[type == "highway", simulatable := TRUE]
  expect_s3_class(disturbanceListToFeatures(lay, 2029L, c("mining/mining" = "mineActive", "roads/roads" = "highway"), m3,
                                            registry("disturbanceTypes")), "disturbanceFeatures")
})

test_that("winterRoadTC is not mapped: not sent, counted", {
  expect_false("winterRoadTC" %in% gnMaps()$type)
  x <- gnFeats(data.frame(id = c("tc", "w"), type = c("winterRoadTC", "winterRoad"), kind = "line"))
  msgs <- testthat::capture_messages(dl <- gnInV(x))
  expect_identical(dl$roads$roads$featureID, "w")
  expect_match(paste(msgs, collapse = ""), "winterRoadTC: 1")
})

test_that("out: a repeated sector or class key in the payload stops", {
  l1 <- gnLayer("line", flag = TRUE, x0 = 2000)
  l2 <- gnLayer("line", flag = TRUE, x0 = 6000)
  expect_error(gnOut(list(roads = list(roads = l1), roads = list(roads = l2))), "repeated|duplicate")
  expect_error(gnOut(list(roads = list(roads = l1, roads = l2))), "repeated|duplicate")
})
