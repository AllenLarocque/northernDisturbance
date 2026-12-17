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
  v$DisturbanceType <- c("Trail", "Communications")
  v$FCODE <- c(NA_character_, NA_character_)
  v$ZOI <- c(NA, 1000)
  v$Priority <- c(NA, 10)
  v$LinearWidth_m <- c(2, 60)
  v$YearOnLandscape <- c(2001L, 1990L)
  # The end year of a Current record is the year of the inventory, not an end.
  v$YearOffOrChanged <- c(2025L, 2015L)
  v$Version <- c("Current", "Historic")
  v$HistoricReason <- c(NA, "Suspected Revegetation")
  v
}
ilcAreasFixture <- function() {
  v <- squares(2, x0 = 10000)
  v$UID <- c("A1", "A2")
  v$DisturbanceType <- c("Camp", "Runway")
  v$FootprintArea_Ha <- c(1.5, 3)
  v$YearOnLandscape <- c(2010L, NA)
  v$YearOffOrChanged <- c(2025L, NA)
  v$Version <- "Current"
  v$HistoricReason <- NA_character_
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
  expect_match(err, '"XYZ", "ABC"', fixed = TRUE)
  err <- tryCatch(mapSourceTypes(c("", "XYZ"), "cldf"), error = conditionMessage)
  expect_match(err, 'labels: "", "XYZ"', fixed = TRUE)
  # A label of another family does not count.
  expect_error(mapSourceTypes("Runway", "cldf"), "unmapped source labels: \"Runway\"")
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
  expect_identical(zr[type == "settlement" & framework == "bathurstCLDF"]$zoiM, 15000)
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
  expect_error(adaptCLDFFootprint(v), "unmapped source labels: \"XYZ\"")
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

test_that("adaptCLDFFootprint stops when a feature has a zone of influence but no priority", {
  v <- cldfFixture()
  rules <- data.table::copy(resolveZoiRules("bathurstCLDF", "plan"))
  rules[type == "highway", priority := NA_real_]
  err <- tryCatch(adaptCLDFFootprint(v, rules = rules), error = conditionMessage)
  expect_match(err, "zone of influence but no priority")
  expect_match(err, "highway")
  expect_match(err, "cldfFootprint:11")
  # A zero zone of influence needs no priority.
  v$T1_ZOI[1] <- 0
  expect_true(is.na(adaptCLDFFootprint(v, rules = rules)$overrides$priority[1]))
  # Nor does a type that never counts (countsStatus none).
  v$T1_ZOI[1] <- 5000
  rules[type == "highway", countsStatus := "none"]
  expect_true(is.na(adaptCLDFFootprint(v, rules = rules)$overrides$priority[1]))
})

test_that("adaptILC adapts lines and areas", {
  out <- adaptILC(ilcLinesFixture(), ilcAreasFixture())
  f <- out$features
  expect_identical(f$attr$featureID, c("ilcLines:L1", "ilcLines:L2",
                                       "ilcAreas:A1", "ilcAreas:A2"))
  expect_identical(f$attr$type, c("trail", "communication", "camp", "airstrip"))
  expect_identical(f$attr$yearOn, c(2001L, 1990L, 2010L, NA))
  # 2015 is the last year of the retired line; yearOff is the first year absent.
  expect_identical(f$attr$yearOff, c(NA, 2016L, NA, NA))
  expect_identical(f$attr$widthM, c(2, 60, NA, NA))
  expect_identical(f$attr$areaHa, c(NA, NA, 1.5, 3))
  expect_true(all(f$attr$status == "active"))
  expect_identical(f$attr$source, c("ilcLines", "ilcLines", "ilcAreas", "ilcAreas"))
  expect_identical(nrow(f$lines), 2)
  expect_identical(nrow(f$polygons), 2)
  # Overrides only where the line carries a ZOI.
  expect_identical(out$overrides$featureID, "ilcLines:L2")
  expect_identical(out$overrides$zoiM, 1000)
  # The ILC Priority (10) is GNWT's own scale: the override leaves it NA.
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
  expect_error(adaptILC(v), "unmapped source labels: \"ZZ\"")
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
  v$DisturbanceType[2] <- "Highway Bridge"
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
  expect_true(is.na(zr[type == "ilcCodeSL"]$priority))
  expect_identical(zr[type == "ilcCodeSL"]$countsStatus, "none")
  expect_match(zr[type == "ilcCodeSL"]$evidence, "[Cc]utline")
  expect_identical(zr$priority[match(c("culvert", "stagingArea", "fuelStorage"), zr$type)],
                   c(16, 16, 16))
  expect_identical(zr$zoiM[match(c("culvert", "stagingArea", "fuelStorage"), zr$type)],
                   c(1000, 1000, 1000))
  expect_true(all(grepl("analogy", zr$evidence[match(c("culvert", "stagingArea",
                                                       "fuelStorage"), zr$type)])))
  expect_identical(zr[type == "ilcCodeSL"]$zoiM, 500)
  expect_identical(zr[type == "marinePort"]$zoiM, 5000)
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
  rules <- resolveZoiRules("bathurstCLDF", "plan")
  expect_error(adaptCLDFFootprint(v, maps = maps, rules = rules[type != "oilGas"]),
               "no zoiRules row.*oilGas")
})

test_that("an uncoded bridge with a zone of influence stops for lack of a priority", {
  v <- ilcLinesFixture()
  v$DisturbanceType[2] <- "Highway Bridge"
  rules <- data.table::copy(resolveZoiRules("bathurstCLDF", "plan"))
  rules[type == "bridge", countsStatus := "active"]
  err <- tryCatch(adaptILC(v, rules = rules), error = conditionMessage)
  expect_match(err, "zone of influence but no priority")
  expect_match(err, "bridge")
  expect_match(err, "ilcLines:L2")
  v$ZOI[2] <- NA
  expect_identical(adaptILC(v, rules = rules)$features$attr$type[2], "bridge")
})

test_that("an ILC override's NA priority falls back to the type rule", {
  rules <- data.table::copy(resolveZoiRules("bathurstCLDF", "plan"))
  rules[type == "communication", priority := NA_real_]
  expect_error(adaptILC(ilcLinesFixture(), rules = rules), "communication")
})

test_that("a coded ILC line with an unknown label stops as unmapped (shipped maps)", {
  v <- ilcLinesFixture()
  v$DisturbanceType[2] <- "Main Highway"
  v$FCODE[2] <- "HW"
  expect_error(adaptILC(v), 'unmapped source labels: "Main Highway"')
})

test_that("adapters stop on missing IDs and warn on a missing season", {
  v <- cldfFixture()
  v$OBJECTID[2] <- NA
  expect_error(adaptCLDFFootprint(v), "OBJECTID is missing or empty in rows: 2")
  v <- ilcLinesFixture()
  v$UID[1] <- ""
  expect_error(adaptILC(v), "UID is missing or empty in rows: 1")
  a <- ilcAreasFixture()
  a$UID[2] <- NA
  expect_error(adaptILC(areas = a), "UID is missing or empty")
  v <- cldfFixture()
  v$T1_SEASON[2] <- NA
  expect_warning(out <- adaptCLDFFootprint(v), "T1_SEASON is missing.*12")
  expect_true(is.na(out$features$attr$season[2]))
})

test_that("runAdapters passes named ... arguments to the adapters that take them", {
  layers <- list(cldfFootprint = cldfFixture(), ilcLines = ilcLinesFixture())
  rules <- data.table::copy(resolveZoiRules("bathurstCLDF", "plan"))
  rules[type == "communication", priority := NA_real_]
  # rules reaches adaptILC (and adaptCLDFFootprint), so the check fires.
  expect_error(runAdapters(layers, rules = rules), "communication")
  maps <- rbind(registry("typeMaps"), data.table::data.table(
    sourceFamily = "ilc", sourceType = "Test Highway", type = "highway",
    defersToCodeClass = NA_character_, source = NA_character_,
    evidence = "Assumption: test fixture"
  ))
  l2 <- ilcLinesFixture()
  l2$DisturbanceType[2] <- "Test Highway"
  out <- runAdapters(list(ilcLines = l2), maps = maps)
  expect_identical(out$features$attr$type, c("trail", "highway"))
  expect_error(runAdapters(layers, nope = 1), "no adapter takes.*nope")
  expect_error(runAdapters(layers, registry("sources"), 1), "must be named")
})

test_that("validateRegistry rejects duplicate adapters and unknown defersToCodeClass", {
  src <- data.table::copy(registry("sources"))[sourceKey == "ilcAreas", adapter := "adaptILC:lines"]
  expect_error(validateRegistry("sources", src), "duplicate adapter.*ilcAreas")
  tm <- data.table::copy(registry("typeMaps"))
  tm[sourceType == "Highway Bridge", defersToCodeClass := "road|boat"]
  expect_error(validateRegistry("typeMaps", tm), "defersToCodeClass.*Highway Bridge")
  tm[sourceType == "Highway Bridge", defersToCodeClass := "road|linear"]
  expect_invisible(validateRegistry("typeMaps", tm))
})

test_that("adaptILC reads a cutline (FCODE SL): typed, kept, and not stopped for a priority", {
  v <- ilcLinesFixture()
  v$DisturbanceType[2] <- "Cutline"
  v$FCODE[2] <- "SL"
  v$ZOI[2] <- 500
  out <- adaptILC(v)
  expect_identical(out$features$attr$type[2], "ilcCodeSL")
  expect_identical(out$features$attr$sourceType[2], "Cutline")
  expect_identical(out$overrides$zoiM, 500)
  # SL has no rank in App. B Table 3: the override must not claim one.
  expect_no_match(out$overrides$evidence, "Table 3")
  expect_match(out$overrides$evidence, "type's zoiRules row, if it has one")
})

# Every DisturbanceType / FCODE pair of ILC layer 213 and every label of layer
# 214, read live 2026-12-16.
ilcLineLabels <- c(
  "All-Season Road" = "AR", "Fibre Optic Lines" = "COMM", "Powerline" = "EC",
  "Highway" = "HW", "Mainline All-Season Haul Road" = "MAR", "Winter Road" = "WR",
  "Winter Road T-C" = "WR_TC", "Cutline" = "SL", "Mineral Exploration" = "MIN_EXPL",
  "Mining-Active" = "MINE_ACTIV", "Mining-Closed" = "MINE_PAST",
  "Highway Bridge" = NA, "Oil and Gas" = NA, "Other" = NA, "Trail" = NA, "Unknown" = NA)
ilcLineZoi <- c(5000, 1000, 4000, 5000, 5000, 1000, 4000, 500, 5000, 14000, 5000, rep(NA, 5))
ilcAreaLabels <- c(
  "Camp", "Communications", "Community", "Culvert", "Forestry Operations", "Fuel Storage",
  "Geotechnical", "Industrial", "Mineral Exploration", "Mining", "Mining-Active",
  "Mining-Closed", "Miscellaneous", "Oil and Gas", "Other", "Power Generation", "Quarrying",
  "Recreation", "Remediation", "Research Projects", "Runway", "Seismic", "Staging Area",
  "Unknown")

test_that("every live ILC line label maps to the type of its code", {
  coded <- ilcLineLabels[!is.na(ilcLineLabels)]
  expect_identical(mapSourceTypes(names(coded), "ilc"), mapSourceTypes(unname(coded), "cldf"))
  expect_no_error(mapSourceTypes(c(names(ilcLineLabels), ilcAreaLabels), "ilc"))
})

test_that("a Bathurst plan build runs on every live ILC label; only App. B types count", {
  n <- length(ilcLineLabels)
  # 100 km apart: no zone hides in another.
  l <- terra::vect(sprintf("LINESTRING (%.0f 0, %.0f 5000)", 1e5 * seq_len(n), 1e5 * seq_len(n)),
                   crs = "ESRI:102002")
  terra::values(l) <- data.frame(
    UID = paste0("L", seq_len(n)), DisturbanceType = names(ilcLineLabels),
    FCODE = unname(ilcLineLabels), ZOI = ilcLineZoi, Priority = NA_real_,
    LinearWidth_m = NA_real_, YearOnLandscape = NA_integer_, YearOffOrChanged = 2025L,
    Version = "Current", HistoricReason = NA_character_)
  # Every width empty, as on some live lines; half_width never is.
  l$half_width <- 10
  m <- length(ilcAreaLabels)
  x0 <- 1e5 * seq_len(m)
  p <- terra::vect(sprintf("POLYGON ((%.0f 1e6, %.0f 1e6, %.0f 1000500, %.0f 1000500, %.0f 1e6))",
                           x0, x0 + 500, x0 + 500, x0, x0), crs = "ESRI:102002")
  terra::values(p) <- data.frame(UID = paste0("A", seq_len(m)), DisturbanceType = ilcAreaLabels,
                                 FootprintArea_Ha = 25, YearOnLandscape = NA_integer_,
                                 YearOffOrChanged = 2025L, Version = "Current",
                                 HistoricReason = NA_character_)
  a <- adaptILC(l, p)
  expect_message(
    z <- buildInfluence(a$features, overrides = a$overrides, framework = "bathurstCLDF",
                        variant = "plan", year = 2019L, sources = registry("sources")),
    paste("bridge (1), forestry (1), geotechnical (1), ilcCodeSL (1), oilGas (2), other (2),",
          "recreation (1), remediation (1), research (1), seismic (1), trail (1)"),
    fixed = TRUE)
  expect_setequal(z$type, c(
    "settlement", "mineActive", "powerGeneration", "mineralExploration", "quarry", "camp",
    "airstrip", "mineClosed", "highway", "haulRoad", "allSeasonRoad", "powerline",
    "winterRoadTC", "communication", "industrial", "culvert", "stagingArea", "fuelStorage",
    "misc", "unknown", "winterRoad"))
  # The width reaches the zone: a 20 m wide, 5 km long line plus 1 km.
  fibre <- buildInfluence(queryFeatures(a$features, featureID = "ilcLines:L2"),
                          overrides = a$overrides, framework = "bathurstCLDF",
                          variant = "plan", year = 2019L, sources = registry("sources"))
  b <- terra::buffer(l[2], 1010, quadsegs = 30L)
  expect_equal(fibre$area_m2, terra::expanse(b, unit = "m", transform = FALSE),
               tolerance = 1e-6)
})

test_that("an ILC line with no LinearWidth_m takes twice its own half_width", {
  v <- segments(5)
  terra::values(v) <- data.frame(
    UID = paste0("L", 1:5),
    DisturbanceType = c("Fibre Optic Lines", "Mining-Active", "Mining-Closed",
                        "Unknown", "Fibre Optic Lines"),
    FCODE = c("COMM", "MINE_ACTIV", "MINE_PAST", NA, "COMM"), ZOI = NA_real_,
    Priority = NA_real_, LinearWidth_m = c(NA, NaN, 0, NA, 18), half_width = c(10, 10, 6, 10, 99),
    YearOnLandscape = NA_integer_, YearOffOrChanged = NA_integer_,
    Version = "Current", HistoricReason = NA_character_)
  # 0 is no width either; a recorded width wins over half_width.
  expect_identical(adaptILC(v)$features$attr$widthM, c(20, 20, 12, 20, 18))
  # Neither: a type with a default keeps NA (the default applies later) ...
  road <- v[1]
  road$DisturbanceType <- "Highway"
  road$FCODE <- "HW"
  road$half_width <- NA_real_
  expect_identical(adaptILC(road)$features$attr$widthM, NA_real_)
  # ... and a type without one stops, naming the line; so does a layer with
  # no half_width field.
  v$half_width[2] <- NA
  expect_error(adaptILC(v), "no width.*L2")
  v$half_width <- NULL
  expect_error(adaptILC(v[1]), "no width.*L1")
})

test_that("the ILC widths are no type defaults: other sources and points still need a width", {
  ty <- c("communication", "mineActive", "mineClosed")
  dt <- registry("disturbanceTypes")
  expect_true(all(is.na(dt$defaultWidthM[match(ty, dt$type)])))
  for (one in ty) for (wkt in c("POINT (0 0)", "LINESTRING (0 0, 1000 0)")) {
    g <- terra::vect(wkt, crs = "ESRI:102002")
    g$featureID <- "x"
    x <- addFeatures(newFeatures(), data.frame(featureID = "x", type = one, status = "active"), g)
    expect_error(buildInfluence(x, framework = "bathurstCLDF", variant = "plan", year = 2019L),
                 paste0("no width.*", one))
  }
})

test_that("every human type has a Bathurst plan rule; types App. B does not name get none", {
  dt <- registry("disturbanceTypes")
  zr <- resolveZoiRules("bathurstCLDF", "plan")
  expect_setequal(zr$type, dt$type[dt$metricGroup == "human"])
  none <- zr[countsStatus == "none"]
  expect_setequal(none$type, c(
    "bridge", "cutline", "forestry", "geotechnical", "ilcCodeSL", "oilGas", "other",
    "recreation", "remediation", "research", "seismic", "trail"))
  expect_true(all(grepl("App. B", none$evidence)))
  # A rule that counts has a zone and a rank.
  counted <- zr[countsStatus != "none"]
  expect_false(anyNA(counted$zoiM))
  expect_false(anyNA(counted$priority))
  # Unknown counts as App. B's Miscellaneous/uncertain class.
  cols <- c("zoiM", "zoiMaxM", "priority", "countsStatus")
  expect_identical(as.list(zr[type == "unknown", cols, with = FALSE]),
                   as.list(zr[type == "misc", cols, with = FALSE]))
  # What App. B does say of the excluded types is in the evidence.
  expect_match(zr[type == "trail"]$evidence, "B1")
  expect_match(zr[type == "remediation"]$evidence, "MINE_PAST.*1002082")
})
