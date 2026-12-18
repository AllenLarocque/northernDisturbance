# Helpers: one line and one polygon in ESRI:102002, with matching attributes.
lineGeom <- function(id = "src:1") {
  v <- terra::vect("LINESTRING (0 0, 1000 1000)", crs = "ESRI:102002")
  v$featureID <- id
  v
}
polyGeom <- function(id = "src:2") {
  v <- terra::vect("POLYGON ((0 0, 100 0, 100 100, 0 100, 0 0))", crs = "ESRI:102002")
  v$featureID <- id
  v
}
featAttr <- function(id, type = "road", status = "active", yearOn = 2000L,
                     yearOff = NA_integer_) {
  data.table::data.table(
    featureID = id, type = type, sourceType = "Road", status = status,
    yearOn = yearOn, yearOff = yearOff, season = "allYear",
    widthM = 10, areaHa = NA_real_,
    origin = "observed", originModule = NA_character_, source = "src",
    sourceID = sub("^src:", "", id), sourceDate = "2019-01-01",
    jurisdiction = "NT"
  )
}
# A disturbanceTypes registry with the fixture types road and mine.
ftTypes <- function() {
  registry("disturbanceTypes", data.frame(
    type = c("road", "mine"), class = "other", metricGroup = "human",
    defaultWidthM = NA_real_, recoveryRule = NA_character_, inUse = TRUE,
    operatingLife = NA_character_, vegSeverity = NA_real_,
    vegSeverityBasis = NA_character_, vegPrescription = NA_character_,
    source = NA_character_, evidence = "test fixture"))
}
twoFeatures <- function() {
  x <- addFeatures(newFeatures(), featAttr("src:1"), lineGeom("src:1"))
  addFeatures(x, featAttr("src:2", type = "mine"), polyGeom("src:2"))
}

test_that("schema helpers return the agreed vocabularies", {
  cols <- featureColumns()
  expect_identical(names(cols), c(
    "featureID", "type", "sourceType", "status", "yearOn", "yearOff",
    "season", "widthM", "areaHa", "origin", "originModule",
    "source", "sourceID", "sourceDate", "yearBasis", "jurisdiction", "corrected"
  ))
  expect_identical(unname(cols[c("featureID", "yearOn", "yearOff", "widthM",
                                 "areaHa")]),
                   c("character", "integer", "integer", "numeric", "numeric"))
  expect_identical(transitionColumns(),
                   c(featureID = "character", year = "integer", status = "character",
                     type = "character", source = "character"))
  expect_identical(statusLevels(), c("proposed", "authorized", "active",
                                     "inactive", "recovered", "removed"))
  expect_identical(seasonLevels(), c("allYear", "winter"))
})

test_that("newFeatures() is empty, typed, and in ESRI:102002", {
  x <- newFeatures()
  expect_s3_class(x, "disturbanceFeatures")
  expect_identical(nrow(x$attr), 0L)
  expect_identical(names(x$attr), names(featureColumns()))
  expect_identical(vapply(x$attr, function(col) class(col)[1], ""),
                   featureColumns())
  for (set in c("lines", "polygons", "points")) {
    g <- x[[set]]
    expect_s4_class(g, "SpatVector")
    expect_equal(nrow(g), 0)
    expect_identical(names(g), "featureID")
    expect_true(terra::same.crs(g, "ESRI:102002"))
  }
  expect_identical(x$transitions, emptyTransitions())
  expect_invisible(validateFeatures(x))
})

test_that("addFeatures routes a line and a polygon to the right sets", {
  x <- twoFeatures()
  expect_identical(nrow(x$attr), 2L)
  expect_identical(x$lines$featureID, "src:1")
  expect_identical(x$polygons$featureID, "src:2")
  expect_equal(nrow(x$points), 0)
  expect_identical(names(x$lines), "featureID")
  expect_true(terra::same.crs(x$polygons, "ESRI:102002"))
})

test_that("addFeatures routes a point to the points set", {
  g <- terra::vect("POINT (10 10)", crs = "ESRI:102002")
  g$featureID <- "src:3"
  x <- addFeatures(newFeatures(), featAttr("src:3"), g)
  expect_identical(x$points$featureID, "src:3")
  expect_equal(nrow(x$lines), 0)
  expect_equal(nrow(x$polygons), 0)
})

test_that("addFeatures does not modify its input", {
  x <- addFeatures(newFeatures(), featAttr("src:1"), lineGeom("src:1"))
  y <- addFeatures(x, featAttr("src:2"), polyGeom("src:2"))
  expect_identical(nrow(x$attr), 1L)
  expect_equal(nrow(x$polygons), 0)
  expect_identical(nrow(y$attr), 2L)
})

test_that("addFeatures fills omitted schema columns with typed NA", {
  a <- featAttr("src:1")[, c("featureID", "type", "status")]
  x <- addFeatures(newFeatures(), a, lineGeom("src:1"))
  expect_identical(x$attr$yearOn, NA_integer_)
  expect_identical(x$attr$widthM, NA_real_)
})

test_that("addFeatures rejects a column of the wrong class or not in the schema", {
  a <- featAttr("src:1")
  a$yearOn <- 2000 # double, not integer
  expect_error(addFeatures(newFeatures(), a, lineGeom("src:1")), "column class")
  a <- featAttr("src:1")
  a$zoiM <- 500
  expect_error(addFeatures(newFeatures(), a, lineGeom("src:1")), "not in the schema")
})

test_that("addFeatures rejects geometry outside ESRI:102002", {
  g <- terra::vect("LINESTRING (-110 62, -111 63)", crs = "EPSG:4326")
  g$featureID <- "src:1"
  expect_error(addFeatures(newFeatures(), featAttr("src:1"), g), "crs")
})

test_that("validateFeatures rejects empty geometries, naming them", {
  g <- terra::vect(c("POLYGON EMPTY", "POLYGON ((0 0, 100 0, 100 100, 0 0))"),
                   crs = "ESRI:102002")
  g$featureID <- c("src:e", "src:ok")
  expect_error(addFeatures(newFeatures(), featAttr(c("src:e", "src:ok")), g),
               "empty geometry in polygons.*src:e")
  l <- terra::vect("LINESTRING EMPTY", crs = "ESRI:102002")
  l$featureID <- "src:l"
  expect_error(addFeatures(newFeatures(), featAttr("src:l"), l),
               "empty geometry in lines.*src:l")
})

test_that("validateFeatures rejects a duplicate featureID", {
  x <- addFeatures(newFeatures(), featAttr("src:1"), lineGeom("src:1"))
  expect_error(addFeatures(x, featAttr("src:1"), polyGeom("src:1")),
               "duplicate featureID")
})

test_that("validateFeatures rejects a status outside the vocabulary", {
  expect_error(addFeatures(newFeatures(), featAttr("src:1", status = "observed"),
                           lineGeom("src:1")),
               "status")
})

test_that("recovery is not a schema column (status is derived)", {
  a <- featAttr("src:1")
  a$recovery <- 0.5
  expect_error(addFeatures(newFeatures(), a, lineGeom("src:1")), "not in the schema")
})

test_that("validateFeatures rejects yearOff before yearOn", {
  expect_error(addFeatures(newFeatures(),
                           featAttr("src:1", yearOn = 2010L, yearOff = 2005L),
                           lineGeom("src:1")),
               "yearOff")
})

test_that("validateFeatures rejects geometry and attributes that do not match", {
  # geometry featureID missing from attr
  expect_error(addFeatures(newFeatures(), featAttr("src:1"), lineGeom("src:9")),
               "geometry")
  # attr featureID with no geometry
  x <- twoFeatures()
  x$polygons <- x$polygons[0, ]
  expect_error(validateFeatures(x), "geometry")
})

test_that("validateFeatures rejects a type not in the supplied types", {
  x <- twoFeatures()
  expect_invisible(validateFeatures(x, types = c("road", "mine")))
  expect_error(validateFeatures(x, types = "road"), "unknown type")
  expect_error(validateFeatures(x, types = "road"), "src:2")
  expect_invisible(validateFeatures(x, types = data.frame(type = c("road", "mine"))))
  expect_error(validateFeatures(x, types = data.frame(key = "road")),
               "types has no type column")
})

test_that("validateFeatures names at most 10 offending featureIDs", {
  ids <- sprintf("src:%02d", 1:12)
  g <- terra::vect(rep("POINT (0 0)", 12), crs = "ESRI:102002")
  g$featureID <- ids
  a <- data.table::rbindlist(lapply(ids, featAttr, status = "observed"))
  err <- tryCatch(addFeatures(newFeatures(), a, g), error = conditionMessage)
  expect_match(err, "status")
  expect_match(err, "src:10")
  expect_no_match(err, "src:11")
  expect_match(err, "2 more")
})

test_that("setStatus to removed records a transition and never sets yearOff", {
  x <- setStatus(twoFeatures(), "src:1", "removed", 2020L, source = "test", types = ftTypes())
  expect_identical(x$attr[featureID == "src:1", status], "active")
  expect_identical(x$attr[featureID == "src:1", yearOff], NA_integer_)
  expect_identical(x$transitions$featureID, "src:1")
  expect_identical(x$transitions$status, "removed")
  expect_identical(x$transitions$year, 2020L)
  expect_identical(x$transitions$source, "test")
  expect_true(is.na(x$transitions$type))
  expect_identical(featuresAtYear(x, 2020L)$attr$featureID, "src:2")
  expect_setequal(featuresAtYear(x, 2019L)$attr$featureID, c("src:1", "src:2"))
})

test_that("setStatus to recovered is refused: it is derived", {
  expect_error(setStatus(twoFeatures(), "src:2", "recovered", 2015L, source = "test"),
               "recovered")
})

test_that("setStatus rejects a non-numeric year with its own error", {
  expect_error(setStatus(twoFeatures(), "src:1", "removed", "2020", source = "test"),
               "setStatus: year must be a single whole year")
})

test_that("setStatus rejects unknown featureIDs and statuses", {
  x <- twoFeatures()
  expect_error(setStatus(x, "src:9", "removed", 2020L, source = "test"), "src:9")
  expect_error(setStatus(x, "src:1", "observed", 2020L, source = "test"), "status")
  expect_error(setStatus(x, "src:1", "removed", source = "test"), "year")
})

test_that("setStatus does not modify its input", {
  x <- twoFeatures()
  y <- setStatus(x, "src:1", "inactive", 2010L, source = "test", types = ftTypes())
  expect_identical(nrow(x$transitions), 0L)
  expect_identical(nrow(y$transitions), 1L)
  expect_identical(statusAt(y, 2010L, ftTypes())$status[y$attr$featureID == "src:1"],
                   "inactive")
})

test_that("queryFeatures filters attributes and geometry together", {
  x <- twoFeatures()
  q <- queryFeatures(x, type = "mine")
  expect_s3_class(q, "disturbanceFeatures")
  expect_identical(q$attr$featureID, "src:2")
  expect_equal(nrow(q$lines), 0)
  expect_identical(q$polygons$featureID, "src:2")
  expect_identical(nrow(queryFeatures(x, status = "removed", year = 2020L,
                                     types = ftTypes())$attr), 0L)
  expect_identical(queryFeatures(x, featureID = "src:1")$lines$featureID, "src:1")
  expect_identical(nrow(queryFeatures(x)$attr), 2L)
  expect_invisible(validateFeatures(queryFeatures(x, type = "none")))
})

test_that("featureGeoms joins attributes onto the geometry", {
  x <- twoFeatures()
  g <- featureGeoms(queryFeatures(x, type = "road"))
  expect_s4_class(g, "SpatVector")
  expect_identical(names(g), names(featureColumns()))
  expect_identical(g$type, "road")
  expect_identical(g$yearOff, NA_integer_)
  expect_true(terra::same.crs(g, "ESRI:102002"))
  # two features of one geometry type are combined
  y <- addFeatures(x, featAttr("src:3"), lineGeom("src:3"))
  expect_identical(sort(featureGeoms(queryFeatures(y, type = "road"))$featureID),
                   c("src:1", "src:3"))
})

test_that("featureGeoms handles an empty set", {
  g <- featureGeoms(newFeatures())
  expect_s4_class(g, "SpatVector")
  expect_equal(nrow(g), 0)
  expect_identical(names(g), names(featureColumns()))
  expect_true(terra::same.crs(g, "ESRI:102002"))
})

test_that("featureGeoms explains that terra cannot mix geometry types", {
  expect_error(featureGeoms(twoFeatures()), "geometry type")
})

test_that("validateOverrides rejects duplicate keys and unknown featureIDs", {
  x <- twoFeatures()
  ov <- data.table::data.table(
    featureID = c("src:1", "src:2"), framework = "bathurstCLDF",
    variant = "default", zoiM = c(5000, 1000), priority = c(13L, 10L),
    source = "ILC", evidence = "ILC ZOI field"
  )
  expect_invisible(validateOverrides(ov, x))
  expect_error(validateOverrides(rbind(ov, ov[1]), x), "duplicate key")
  ov2 <- data.table::copy(ov)
  ov2$featureID[2] <- "src:9"
  expect_error(validateOverrides(ov2, x), "unknown featureID")
  expect_error(validateOverrides(ov2, x), "src:9")
  expect_error(validateOverrides(ov[, -"evidence"], x), "evidence")
  ov3 <- data.table::copy(ov)
  ov3$zoiM <- as.character(ov3$zoiM)
  expect_error(validateOverrides(ov3, x), "zoiM must be numeric")
  ov3 <- data.table::copy(ov)
  ov3$zoiM[1] <- -1
  expect_error(validateOverrides(ov3, x), "zoiM must be >= 0")
  ov3$zoiM[1] <- NA_real_
  expect_invisible(validateOverrides(ov3, x))
  ov3 <- data.table::copy(ov)
  ov3$priority <- as.character(ov3$priority)
  expect_error(validateOverrides(ov3, x), "priority must be numeric")
})
