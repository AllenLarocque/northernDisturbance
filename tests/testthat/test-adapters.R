# Small in-memory fixtures in ESRI:102002; no network.
squares <- function(n, x0 = 0) {
  wkt <- vapply(seq_len(n), function(i) {
    x <- x0 + (i - 1) * 1000
    sprintf("POLYGON ((%d 0, %d 0, %d 500, %d 500, %d 0))", x, x + 500, x + 500, x, x)
  }, "")
  terra::vect(wkt, crs = "ESRI:102002")
}
segments <- function(n) {
  wkt <- vapply(seq_len(n), function(i) {
    sprintf("LINESTRING (%d 5000, %d 6000)", i * 1000, i * 1000 + 500)
  }, "")
  terra::vect(wkt, crs = "ESRI:102002")
}
cldfFixture <- function() {
  v <- squares(3)
  v$OBJECTID <- c(11L, 12L, 13L)
  v$T1_FCODE <- c("HW", "MINE_ACTIV", "WR")
  v$T1_SEASON <- c("A", "A", "W")
  v$T1_ZOI <- c(5000, 0, 1000)
  v$RAA <- "Area 2"
  v
}
ilcLinesFixture <- function() {
  v <- segments(2)
  v$UID <- c("L1", "L2")
  v$DisturbanceType <- c("Trail", "Highway Bridge")
  v$FCODE <- c(NA_character_, NA_character_)
  v$ZOI <- c(NA, 5000)
  v$Priority <- c(NA, 13)
  v$LinearWidth_m <- c(2, 60)
  v$YearOnLandscape <- c(2001L, 1990L)
  v$YearOffOrChanged <- c(NA, 2015L)
  v
}
ilcAreasFixture <- function() {
  v <- squares(2, x0 = 10000)
  v$UID <- c("A1", "A2")
  v$DisturbanceType <- c("Camp", "Runway")
  v$FootprintArea_Ha <- c(1.5, 3)
  v$YearOnLandscape <- c(2010L, NA)
  v$YearOffOrChanged <- c(NA_integer_, NA_integer_)
  v
}
# A small typeMaps table for ILC tests that need a label the shipped map lacks.
fixtureMaps <- function() {
  rbind(registry("typeMaps"), data.table::data.table(
    sourceFamily = "ilc", sourceType = c("Test Winter Road", "Test Highway"),
    type = c("winterRoad", "highway"), defersToCodeClass = NA_character_,
    source = NA_character_,
    evidence = "Assumption: test fixture"
  ))
}

test_that("mapSourceTypes maps labels and names every unmapped one", {
  expect_identical(mapSourceTypes(c("HW", "WR_TC", "HW"), "cldf"),
                   c("highway", "winterRoadTC", "highway"))
  err <- tryCatch(mapSourceTypes(c("HW", "XYZ", "ABC"), "cldf"),
                  error = conditionMessage)
  expect_match(err, "unmapped source labels")
  expect_match(err, "XYZ")
  expect_match(err, "ABC")
  # A label of another family does not count.
  expect_error(mapSourceTypes("Runway", "cldf"), "unmapped source labels: Runway")
  expect_error(mapSourceTypes(NA_character_, "cldf"), "unmapped source labels: NA")
  expect_identical(mapSourceTypes(character(0), "cldf"), character(0))
})

test_that("the shipped typeMaps point only at known disturbance types", {
  tm <- registry("typeMaps")
  expect_true(all(tm$type %in% registry("disturbanceTypes")$type))
  expect_setequal(tm[sourceFamily == "cldf"]$sourceType, c(
    "SETTLEMENT", "MINE_ACTIV", "MINE_PAST", "MIN_EXPL", "QUARRY", "CAMP",
    "GEN_IND", "POWR_GEN", "COMM", "MISC", "AIRSTRIP", "HW", "AR", "MAR", "WR",
    "WR_TC", "EC", "PORT", "SL"))
  cls <- unlist(strsplit(stats::na.omit(tm$defersToCodeClass), "|", fixed = TRUE))
  expect_true(all(cls %in% registry("disturbanceTypes")$class))
  zr <- registry("zoiRules")
  expect_true(all(zr$type %in% registry("disturbanceTypes")$type))
  expect_identical(zr[type == "settlement"]$zoiM, 15000)
})

test_that("adaptCLDFFootprint returns features, overrides and seasons", {
  out <- adaptCLDFFootprint(cldfFixture())
  f <- out$features
  ov <- out$overrides
  expect_s3_class(f, "disturbanceFeatures")
  expect_identical(nrow(f$attr), 3L)
  expect_identical(nrow(f$polygons), 3)
  expect_identical(f$attr$featureID,
                   c("cldfFootprint:11", "cldfFootprint:12", "cldfFootprint:13"))
  expect_identical(f$attr$season, c("allYear", "allYear", "winter"))
  expect_identical(f$attr$type, c("highway", "mineActive", "winterRoad"))
  expect_identical(f$attr$sourceType, c("HW", "MINE_ACTIV", "WR"))
  expect_true(all(f$attr$status == "active"))
  expect_true(all(is.na(f$attr$yearOn)))
  expect_true(all(f$attr$origin == "observed"))
  expect_true(all(f$attr$jurisdiction == "NT"))
  expect_true(all(f$attr$source == "cldfFootprint"))
  expect_identical(nrow(ov), 3L)
  expect_identical(ov$zoiM, c(5000, 0, 1000))
  rules <- resolveZoiRules("bathurstCLDF", "plan")
  expect_identical(ov$priority, rules$priority[match(f$attr$type, rules$type)])
  expect_true(all(ov$framework == "bathurstCLDF" & ov$variant == "plan"))
  expect_false(anyNA(ov$source))
  expect_false(anyNA(ov$evidence))
  expect_invisible(validateOverrides(ov, f))
  expect_invisible(validateFeatures(f, types = registry("disturbanceTypes")))
})

test_that("adaptCLDFFootprint stops on an unmapped code, a type with no rule and a bad season", {
  v <- cldfFixture()
  v$T1_FCODE[2] <- "XYZ"
  expect_error(adaptCLDFFootprint(v), "unmapped source labels: XYZ")
  rules <- resolveZoiRules("bathurstCLDF", "plan")
  expect_error(adaptCLDFFootprint(cldfFixture(), rules = rules[type != "winterRoad"]),
               "no zoiRules row.*winterRoad")
  v <- cldfFixture()
  v$T1_SEASON[3] <- "S"
  expect_error(adaptCLDFFootprint(v), "T1_SEASON.*S")
  v <- cldfFixture()
  v$T1_ZOI <- NULL
  expect_error(adaptCLDFFootprint(v), "missing fields: T1_ZOI")
})

test_that("adaptCLDFFootprint warns when a type's rule has no priority", {
  v <- cldfFixture()
  # SL is not ranked in App. B Table 3, so its rule has no priority.
  v$T1_FCODE[1] <- "SL"
  expect_warning(out <- adaptCLDFFootprint(v), "no priority.*ilcCodeSL")
  expect_true(is.na(out$overrides$priority[1]))
})

test_that("adaptILC adapts lines and areas", {
  out <- adaptILC(ilcLinesFixture(), ilcAreasFixture())
  f <- out$features
  expect_identical(f$attr$featureID, c("ilcLines:L1", "ilcLines:L2",
                                       "ilcAreas:A1", "ilcAreas:A2"))
  expect_identical(f$attr$type, c("trail", "bridge", "camp", "airstrip"))
  expect_identical(f$attr$yearOn, c(2001L, 1990L, 2010L, NA))
  expect_identical(f$attr$yearOff, c(NA, 2015L, NA, NA))
  expect_identical(f$attr$widthM, c(2, 60, NA, NA))
  expect_identical(f$attr$areaHa, c(NA, NA, 1.5, 3))
  expect_true(all(f$attr$status == "active"))
  expect_identical(f$attr$source, c("ilcLines", "ilcLines", "ilcAreas", "ilcAreas"))
  expect_identical(nrow(f$lines), 2)
  expect_identical(nrow(f$polygons), 2)
  # Overrides only where the line carries a ZOI.
  expect_identical(out$overrides$featureID, "ilcLines:L2")
  expect_identical(out$overrides$zoiM, 5000)
  # The ILC Priority (13) is GNWT's own scale: the override leaves it NA.
  expect_identical(out$overrides$priority, NA_real_)
  expect_match(out$overrides$evidence, "Priority.*own scale")
  expect_invisible(validateOverrides(out$overrides, f))
})

test_that("adaptILC takes either layer alone", {
  expect_identical(nrow(adaptILC(lines = ilcLinesFixture())$features$attr), 2L)
  expect_identical(nrow(adaptILC(areas = ilcAreasFixture())$features$attr), 2L)
  expect_identical(nrow(adaptILC(areas = ilcAreasFixture())$overrides), 0L)
  expect_error(adaptILC(), "at least one")
})

test_that("adaptILC errors when FCODE and DisturbanceType disagree, naming the UIDs", {
  v <- ilcLinesFixture()
  v$DisturbanceType[2] <- "Test Winter Road"
  v$FCODE[2] <- "HW"
  err <- tryCatch(adaptILC(v, maps = fixtureMaps()), error = conditionMessage)
  expect_match(err, "disagree")
  expect_match(err, "L2")
  expect_match(err, "HW")
})

test_that("adaptILC accepts a line whose FCODE agrees with its DisturbanceType", {
  v <- ilcLinesFixture()
  v$DisturbanceType[2] <- "Test Highway"
  v$FCODE[2] <- "HW"
  out <- adaptILC(v, maps = fixtureMaps())
  expect_identical(out$features$attr$type, c("trail", "highway"))
  expect_identical(out$features$attr$sourceType, c("Trail", "Test Highway"))
})

test_that("adaptILC stops on unmapped labels and unmapped codes", {
  v <- ilcLinesFixture()
  v$DisturbanceType <- c("Hovercraft Pad", "Mystery")
  err <- tryCatch(adaptILC(v), error = conditionMessage)
  expect_match(err, "unmapped source labels")
  expect_match(err, "Hovercraft Pad")
  expect_match(err, "Mystery")
  v <- ilcLinesFixture()
  v$FCODE[2] <- "ZZ"
  expect_error(adaptILC(v), "unmapped source labels: ZZ")
})

test_that("sourceAdapters parses the adapter column", {
  a <- sourceAdapters(c("cldfFootprint", "ilcLines", "ilcAreas"))
  expect_identical(a$sourceKey, c("cldfFootprint", "ilcLines", "ilcAreas"))
  expect_identical(a$fun, c("adaptCLDFFootprint", "adaptILC", "adaptILC"))
  expect_identical(a$arg, c("v", "lines", "areas"))
  expect_error(sourceAdapters("cldfRAA"), "no adapter.*cldfRAA")
  expect_error(sourceAdapters("nope"), "unknown source.*nope")
})

test_that("validateRegistry checks the adapter column format", {
  src <- registry("sources")
  bad <- data.table::copy(src)[sourceKey == "ilcLines", adapter := "adaptILC"]
  expect_error(validateRegistry("sources", bad), "adapter.*ilcLines")
  bad <- data.table::copy(src)[sourceKey == "ilcLines", adapter := "system('x'):lines"]
  expect_error(validateRegistry("sources", bad), "adapter")
})

test_that("runAdapters groups the layers by adapter and combines the results", {
  layers <- list(cldfFootprint = cldfFixture(), ilcLines = ilcLinesFixture(),
                 ilcAreas = ilcAreasFixture())
  out <- runAdapters(layers)
  expect_identical(nrow(out$features$attr), 7L)
  expect_setequal(out$features$attr$featureID, c(
    paste0("cldfFootprint:", 11:13), "ilcLines:L1", "ilcLines:L2",
    "ilcAreas:A1", "ilcAreas:A2"))
  expect_identical(nrow(out$overrides), 4L)
  expect_invisible(validateOverrides(out$overrides, out$features))
  # One ILC layer alone is passed as its own argument.
  one <- runAdapters(list(ilcAreas = ilcAreasFixture()))
  expect_identical(one$features$attr$featureID, c("ilcAreas:A1", "ilcAreas:A2"))
  expect_error(runAdapters(list(ilcAreasFixture())), "named by sourceKey")
})

test_that("the sources registry names adapters that exist", {
  a <- sourceAdapters(c("cldfFootprint", "ilcLines", "ilcAreas"))
  for (fn in unique(a$fun)) {
    f <- getExportedValue("northernDisturbance", fn)
    expect_true(all(a$arg[a$fun == fn] %in% names(formals(f))), info = fn)
  }
})

test_that("an ILC line with only Priority gets no override", {
  v <- ilcLinesFixture()
  v$Priority[1] <- 5
  out <- adaptILC(v)
  expect_identical(out$overrides$featureID, "ilcLines:L2")
})

test_that("a bridge on a coded road line takes the road's type from its FCODE", {
  v <- ilcLinesFixture()
  v$FCODE[2] <- "HW"
  out <- adaptILC(v)
  expect_identical(out$features$attr$type, c("trail", "highway"))
  expect_identical(out$features$attr$sourceType, c("Trail", "Highway Bridge"))
  # Any road class counts, as declared in defersToCodeClass.
  v$FCODE[2] <- "WR"
  expect_identical(adaptILC(v)$features$attr$type[2], "winterRoad")
  # A code of another class still disagrees.
  v$FCODE[2] <- "COMM"
  err <- tryCatch(adaptILC(v), error = conditionMessage)
  expect_match(err, "disagree")
  expect_match(err, "L2")
  # The exception is data: without defersToCodeClass the bridge stops too.
  maps <- data.table::copy(registry("typeMaps"))[, defersToCodeClass := NA_character_]
  v$FCODE[2] <- "HW"
  expect_error(adaptILC(v, maps = maps), "disagree")
})

test_that("validateOverrides accepts an NA priority (the rule priority applies)", {
  out <- adaptILC(ilcLinesFixture())
  expect_true(is.na(out$overrides$priority))
  expect_invisible(validateOverrides(out$overrides, out$features))
})

test_that("zoiRules priorities follow CLDF App. B Table 3", {
  zr <- resolveZoiRules("bathurstCLDF", "plan")
  ranked <- c("settlement", "mineActive", "powerGeneration", "marinePort",
              "mineralExploration", "quarry", "camp", "airstrip", "mineClosed",
              "highway", "haulRoad", "allSeasonRoad", "powerline", "winterRoadTC",
              "communication", "industrial", "misc", "winterRoad")
  expect_identical(zr$priority[match(ranked, zr$type)], as.double(1:18))
  unranked <- c("culvert", "stagingArea", "fuelStorage", "ilcCodeSL")
  expect_true(all(is.na(zr$priority[match(unranked, zr$type)])))
  expect_true(all(grepl("TODO", zr$evidence[match(unranked, zr$type)])))
  expect_identical(zr$zoiM[match(c("culvert", "stagingArea", "fuelStorage"), zr$type)],
                   c(1000, 1000, 1000))
  expect_true(all(grepl("analogy", zr$evidence[match(c("culvert", "stagingArea",
                                                       "fuelStorage"), zr$type)])))
  expect_identical(zr[type == "ilcCodeSL"]$zoiM, 500)
  expect_identical(zr[type == "marinePort"]$zoiM, 5000)
  expect_false("oilGas" %in% zr$type)
  expect_identical(mapSourceTypes(c("PORT", "SL"), "cldf"), c("marinePort", "ilcCodeSL"))
})

test_that("oilGas features stop where a rule is required", {
  v <- cldfFixture()
  maps <- rbind(registry("typeMaps"), data.table::data.table(
    sourceFamily = "cldf", sourceType = "OG", type = "oilGas",
    defersToCodeClass = NA_character_, source = NA_character_,
    evidence = "Assumption: test fixture"
  ))
  v$T1_FCODE[1] <- "OG"
  expect_error(adaptCLDFFootprint(v, maps = maps), "no zoiRules row.*oilGas")
})
