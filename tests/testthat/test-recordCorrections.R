# Corrections of single source records (registry recordCorrections), applied by
# runAdapters(). Small in-memory fixtures in ESRI:102002; no network.

# A 1 km square at x0 (m).
rcSq <- function(x0 = 0) {
  sprintf("POLYGON ((%f 0, %f 0, %f 1000, %f 1000, %f 0))", x0, x0 + 1000, x0 + 1000, x0, x0)
}
rcAreas <- function(UID, type = "Remediation", on = 2001L, off = 2025L, version = "Current",
                    x0 = 0) {
  v <- terra::vect(rcSq(rep_len(x0, length(UID)) + 5000 * (seq_along(UID) - 1)),
                   crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FootprintArea_Ha = 100,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = NA_character_)
  v
}
rcLines <- function(UID, type = "Winter Road", zoi = 1000) {
  v <- terra::vect(rep("LINESTRING (50000 0, 60000 0)", length(UID)), crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FCODE = NA_character_,
                                 ZOI = zoi, Priority = NA_real_, LinearWidth_m = 10,
                                 YearOnLandscape = 2001L, YearOffOrChanged = 2025L,
                                 Version = "Current", HistoricReason = NA_character_)
  v
}
# A corrections table of the registry's columns.
rcTable <- function(sourceKey = "ilcAreas", sourceID = "A1", field = "type",
                    value = "mineClosed") {
  data.table::data.table(sourceKey = sourceKey, sourceID = sourceID, field = field,
                         value = value, source = NA_character_, evidence = "test fixture")
}
noCorrections <- function() rcTable()[0]
rcRun <- function(layers, corrections = noCorrections(), ...) {
  suppressMessages(runAdapters(layers, corrections = corrections, ...))
}
rcZones <- function(out, year = 2020L) {
  suppressMessages(buildInfluence(out$features, overrides = out$overrides,
                                  framework = "bathurstCLDF", variant = "plan", year = year,
                                  sources = registry("sources")))
}

test_that("the shipped registry holds the Tundra row, typed and sourced", {
  rc <- registry("recordCorrections")
  expect_identical(registryKeys()$recordCorrections, c("sourceKey", "sourceID", "field"))
  row <- rc[sourceKey == "ilcAreas" & sourceID == "1002082"]
  expect_identical(nrow(row), 1L)
  expect_identical(row$field, "type")
  expect_identical(row$value, "mineClosed")
  expect_true(row$sourceKey %in% registry("sources")$sourceKey)
  expect_true(row$value %in% registry("disturbanceTypes")$type)
  expect_false(is.na(row$source))
  expect_match(row$evidence, "MINE_PAST")
  # No row for any other record yet.
  expect_identical(nrow(rc), 1L)
})

test_that("a type correction changes the type and the zone used", {
  layers <- list(ilcAreas = rcAreas(c("A1", "A2")))
  before <- rcRun(layers)
  expect_identical(before$features$attr$type, c("remediation", "remediation"))
  # Remediation never counts in the Bathurst plan; a past mine counts with 5 km.
  expect_equal(nrow(rcZones(before)), 0)

  after <- rcRun(layers, rcTable())
  a <- after$features$attr
  expect_identical(a$type, c("mineClosed", "remediation"))
  expect_identical(a$sourceType, c("Remediation", "Remediation"))
  expect_identical(a$corrected, c("type", NA))
  z <- rcZones(after)
  expect_identical(unique(z$type), "mineClosed")
  # A 1 km square with a 5 km zone: (1 + 2 * 5)^2 km2 less the rounded corners.
  full <- 11000^2
  corners <- 4 * 5000^2 - pi * 5000^2
  expect_equal(sum(z$area_m2), full - corners, tolerance = 0.01)
})

test_that("the shipped Tundra row corrects ILC area 1002082 by default", {
  out <- suppressMessages(runAdapters(list(ilcAreas = rcAreas(c("1002082", "1002173")))))
  a <- out$features$attr
  expect_identical(a$type, c("mineClosed", "remediation"))
  expect_identical(a$corrected, c("type", NA))
})

test_that("a correction applies to every version of the record", {
  # The record's retired (Historic) version in the whole ILC, and its Current
  # version in the ILC supplement to ECCC: the same layer under another source key.
  whole <- rcAreas(c("A1", "B1"), on = c(2001L, 2001L), off = c(2023L, 2025L),
                   version = c("Historic", "Current"))
  newer <- rcAreas(c("A1", "B1"), on = 2024L)
  out <- rcRun(list(ilcAreas = whole, ilcAreasAfterECCC = newer), rcTable())
  a <- out$features$attr
  expect_identical(a$featureID, c("ilcAreas:A1", "ilcAreas:B1", "ilcAreasAfterECCC:A1",
                                  "ilcAreasAfterECCC:B1"))
  expect_identical(a$type, c("mineClosed", "remediation", "mineClosed", "remediation"))
  expect_identical(a$corrected, c("type", NA, "type", NA))
  expect_identical(out$corrections$nFeatures, 2L)
  # The baseline type holds in every year of each version.
  for (y in c(2001L, 2023L)) {
    st <- statusAt(out$features, y)
    expect_identical(st$type[st$featureID == "ilcAreas:A1"], "mineClosed", info = y)
  }
  # A row keyed to the other source key of the layer corrects the same features.
  other <- rcRun(list(ilcAreas = whole, ilcAreasAfterECCC = newer),
                 rcTable("ilcAreasAfterECCC"))
  expect_identical(other$features$attr$type, a$type)
  # Two rows for one feature and field stop.
  expect_error(rcRun(list(ilcAreas = whole), rbind(rcTable(), rcTable("ilcAreasAfterECCC"))),
               "corrected twice.*ilcAreas:A1")
})

test_that("a type correction drops the record's own zone override", {
  out <- rcRun(list(ilcLines = rcLines(c("L1", "L2"))),
               rcTable("ilcLines", "L1", value = "highway"))
  expect_identical(out$features$attr$type, c("highway", "winterRoad"))
  expect_identical(out$overrides$featureID, "ilcLines:L2")
})

test_that("an unknown sourceKey stops, naming the row", {
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")), rcTable("ilcAreaz")),
               "unknown sourceKey.*ilcAreaz / A1 / type")
})

test_that("an unknown target type stops, naming the row", {
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")), rcTable(value = "goldMine")),
               "not a disturbanceTypes type.*ilcAreas / A1 / type = goldMine")
  # Checked against the effective types: a type added by the project is known.
  types <- registry("disturbanceTypes", overrides = data.frame(
    type = "goldMine", class = "mining", metricGroup = "human", defaultWidthM = NA_real_,
    recoveryRule = NA_character_, inUse = FALSE, operatingLife = NA_character_,
    vegSeverity = NA_real_, vegSeverityBasis = NA_character_, vegPrescription = NA_character_,
    source = NA_character_, evidence = "test fixture"))
  out <- rcRun(list(ilcAreas = rcAreas("A1")), rcTable(value = "goldMine"), types = types)
  expect_identical(out$features$attr$type, "goldMine")
})

test_that("a correction may not move a record between human and fire", {
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")), rcTable(value = "fire")),
               "metricGroup.*ilcAreas / A1 / type = fire")
})

test_that("a duplicate correction stops, naming the row", {
  dup <- rbind(rcTable(), rcTable(value = "mineActive"))
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")), dup),
               "duplicate key.*ilcAreas / A1 / type")
  expect_error(validateRegistry("recordCorrections", dup), "ilcAreas / A1 / type")
})

test_that("an unknown field or a missing value stops, naming the row", {
  expect_error(validateRegistry("recordCorrections", rcTable(field = "colour")),
               "field must be one of type.*ilcAreas / A1 / colour")
  expect_error(validateRegistry("recordCorrections", rcTable(value = NA_character_)),
               "value is missing.*ilcAreas / A1 / type")
})

test_that("a correction whose record is not in the build is a message and reported unused", {
  rc <- rbind(rcTable(), rcTable(sourceID = "Z9"), rcTable("cldfFootprint", "7"))
  expect_message(out <- runAdapters(list(ilcAreas = rcAreas(c("A1", "A2"))), corrections = rc),
                 "2 corrections whose record is not in the features.*ilcAreas / Z9 / type.*cldfFootprint / 7 / type")
  expect_identical(out$corrections$nFeatures, c(1L, 0L, 0L))
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  # All used: no such message.
  expect_no_message(runAdapters(list(ilcAreas = rcAreas(c("A1"), version = "Current")),
                                corrections = rcTable()),
                    message = "not in the features")
})

test_that("a build without corrections is unchanged", {
  layers <- list(ilcAreas = rcAreas(c("A1", "A2")), ilcLines = rcLines("L1"))
  plain <- rcRun(layers)
  direct <- suppressMessages(adaptILC(lines = layers$ilcLines, areas = layers$ilcAreas))
  expect_identical(plain$features$attr, direct$features$attr)
  expect_identical(plain$overrides, direct$overrides)
  expect_true(all(is.na(plain$features$attr$corrected)))
  expect_identical(nrow(plain$corrections), 0L)
  # A correction table with no row for these records changes nothing either.
  other <- rcRun(layers, rcTable(sourceID = "Z9"))
  expect_identical(other$features$attr, direct$features$attr)
  expect_identical(other$overrides, direct$overrides)
})

test_that("corrected is part of the schema; an older object upgrades with NA", {
  expect_identical(tail(names(featureColumns()), 1L), "corrected")
  x <- suppressMessages(adaptILC(areas = rcAreas("A1")))$features
  legacy <- x
  legacy$attr <- data.table::copy(x$attr)[, corrected := NULL]
  expect_error(validateFeatures(legacy), "upgrade")
  up <- validateFeatures(legacy, upgrade = TRUE)
  expect_identical(up$attr, x$attr)
  expect_identical(queryFeatures(legacy)$attr, x$attr)
})
