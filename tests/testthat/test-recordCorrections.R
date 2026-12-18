# Corrections of single source records (registry recordCorrections), applied by
# each adapter. Small in-memory fixtures in ESRI:102002; no network.

# A 1 km square at x0 (m).
rcSq <- function(x0 = 0) {
  sprintf("POLYGON ((%f 0, %f 0, %f 1000, %f 1000, %f 0))", x0, x0 + 1000, x0 + 1000, x0, x0)
}
# ILC areas, 5 km apart.
rcAreas <- function(UID, type = "Remediation", on = 2001L, off = 2025L, version = "Current") {
  v <- terra::vect(rcSq(20000 * (seq_along(UID) - 1)), crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FootprintArea_Ha = 100,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = NA_character_)
  v
}
# ILC lines, 10 km long, 20 km apart.
rcLines <- function(UID, type = "Winter Road", zoi = 1000, fcode = NA_character_,
                    width = 10) {
  y <- 20000 * (seq_along(UID) - 1)
  v <- terra::vect(sprintf("LINESTRING (50000 %f, 60000 %f)", y, y), crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FCODE = fcode,
                                 ZOI = zoi, Priority = NA_real_, LinearWidth_m = width,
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
# Area of a 1 km square with a zone of z m: (1000 + 2z)^2 less the rounded corners.
squareZone <- function(z) (1000 + 2 * z)^2 - (4 - pi) * z^2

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
  expect_match(row$evidence, "overlap check of the live layers recorded 2026-12-16")
  # No row for any other record yet.
  expect_identical(nrow(rc), 1L)
})

test_that("one place defines the correction fields and their handlers", {
  expect_identical(correctionFields(), names(northernDisturbance:::correctionHandlers))
  for (f in correctionFields()) {
    expect_true(all(c("check", "apply") %in% names(northernDisturbance:::correctionHandlers[[f]])))
  }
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
  expect_equal(sum(z$area_m2), squareZone(5000), tolerance = 0.01)
})

test_that("the shipped Tundra row corrects ILC area 1002082, also from adaptILC() directly", {
  # As the live records: both Historic (2001-2023, a duplicate removed), 1002173
  # Miscellaneous on the same ground, and a Current record elsewhere.
  v <- rcAreas(c("1002082", "1002173", "C1"), type = c("Remediation", "Miscellaneous", "Camp"),
               on = 2001L, off = c(2023L, 2023L, 2025L),
               version = c("Historic", "Historic", "Current"))
  atts <- terra::values(v)
  v <- terra::vect(c(rcSq(0), rcSq(0), rcSq(40000)), crs = "ESRI:102002")
  terra::values(v) <- atts
  for (out in list(suppressMessages(runAdapters(list(ilcAreas = v))),
                   suppressMessages(adaptILC(areas = v)))) {
    a <- out$features$attr
    expect_identical(a$type, c("mineClosed", "misc", "camp"))
    expect_identical(a$corrected, c("type", NA, NA))
    z <- rcZones(out, 2020L)
    # The 5 km zone of the shipped row, with 1002173's 1 km zone inside it.
    expect_equal(sum(z$area_m2[z$type %in% c("mineClosed", "misc")]), squareZone(5000),
                 tolerance = 0.01)
    expect_true("mineClosed" %in% z$type)
  }
  expect_message(adaptILC(areas = v), "1 records corrected.*ilcAreas:1002082")
})

test_that("a correction resolves a label and code conflict of an ILC line", {
  l <- rcLines(c("L1", "L2"), fcode = c("MINE_PAST", NA))
  expect_error(suppressMessages(adaptILC(l, corrections = noCorrections())),
               "FCODE and DisturbanceType disagree.*L1")
  out <- suppressMessages(adaptILC(l, corrections = rcTable("ilcLines", "L1")))
  expect_identical(out$features$attr$type, c("mineClosed", "winterRoad"))
  expect_identical(out$features$attr$corrected, c("type", NA))
})

test_that("a correction resolves a type-dependent check: priority and width", {
  rules <- data.table::copy(resolveZoiRules("bathurstCLDF", "plan"))
  rules[type == "winterRoad", priority := NA_real_]
  l <- rcLines(c("L1"))
  expect_error(suppressMessages(adaptILC(l, rules = rules, corrections = noCorrections())),
               "no priority")
  out <- suppressMessages(adaptILC(l, rules = rules, corrections = rcTable("ilcLines", "L1",
                                                                          value = "highway")))
  expect_identical(out$features$attr$type, "highway")
  # The width check reads the corrected type: a camp line with no width stops, a
  # winter road takes the type's default.
  l <- rcLines("L1", type = "Camp", width = NA_real_)
  expect_error(suppressMessages(adaptILC(l, corrections = noCorrections())), "width")
  out <- suppressMessages(adaptILC(l, corrections = rcTable("ilcLines", "L1",
                                                            value = "winterRoad")))
  expect_identical(out$features$attr$type, "winterRoad")
})

test_that("the CLDF footprint adapter looks up the corrected type's rule", {
  v <- terra::vect(c(rcSq(0), rcSq(40000)), crs = "ESRI:102002")
  terra::values(v) <- data.frame(OBJECTID = c(1L, 2L), T1_FCODE = c("MINE_ACTIV", "MINE_ACTIV"),
                                 T1_SEASON = "A", T1_ZOI = 14000)
  out <- suppressMessages(adaptCLDFFootprint(v, corrections = rcTable("cldfFootprint", "1")))
  expect_identical(out$features$attr$type, c("mineClosed", "mineActive"))
  # The record's own zone was for the old type: the new type's rule applies.
  expect_identical(out$overrides$featureID, "cldfFootprint:2")
})

test_that("the ECCC adapters apply corrections", {
  v <- terra::vect("LINESTRING (0 0, 1000 0)", crs = "ESRI:102002")
  terra::values(v) <- data.frame(OBJECTID = 7L, Class = "Road", HDYR = "2020", Year_added = 2015L)
  out <- suppressMessages(adaptECCC(lines = v, corrections = rcTable("ecccHumanLines", "7",
                                                                     value = "highway")))
  expect_identical(out$features$attr$type, "highway")
  expect_identical(out$features$attr$corrected, "type")
})

test_that("a correction applies to every version of the record", {
  # The record's retired (Historic) version in the whole ILC, and its Current
  # version in the ILC supplement to ECCC: the same records, one record namespace.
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
  # A row keyed to the other source key of the namespace corrects the same features.
  other <- rcRun(list(ilcAreas = whole, ilcAreasAfterECCC = newer),
                 rcTable("ilcAreasAfterECCC"))
  expect_identical(other$features$attr$type, a$type)
})

test_that("several features of one source record are all corrected", {
  # Already-adapted features that share source key and sourceID (versions with
  # distinct feature IDs).
  attr <- data.table::data.table(featureID = c("x:1", "x:2", "x:3"),
                                 type = c("remediation", "remediation", "camp"),
                                 source = "ilcAreas", sourceID = c("A1", "A1", "B1"))
  src <- registry("sources")
  types <- registry("disturbanceTypes")
  rc <- northernDisturbance:::resolveCorrections(rcTable(), src, types, "test")
  out <- suppressMessages(northernDisturbance:::correctRecords(attr, rc, src, types, "test"))
  expect_identical(out$attr$type, c("mineClosed", "mineClosed", "camp"))
  expect_identical(out$attr$corrected, c("type", "type", NA))
  expect_identical(out$changed$type, c(TRUE, TRUE, FALSE))
})

test_that("record namespaces, not urls, decide which features a row corrects", {
  whole <- rcAreas(c("A1", "B1"), on = c(2001L, 2001L), off = c(2023L, 2025L),
                   version = c("Historic", "Current"))
  newer <- rcAreas(c("A1", "B1"), on = 2024L)
  layers <- list(ilcAreas = whole, ilcAreasAfterECCC = newer)
  src <- registry("sources")
  expect_identical(src[sourceKey == "ilcAreasAfterECCC"]$recordNamespace, "ilcAreas")
  expect_identical(src[sourceKey == "ilcLinesAfterECCC"]$recordNamespace, "ilcLines")
  # A changed url (a trailing slash) does not change the matching.
  slash <- data.table::copy(src)[sourceKey == "ilcAreasAfterECCC", url := paste0(url, "/")]
  out <- rcRun(layers, rcTable(), sources = slash)
  expect_identical(out$features$attr$type, c("mineClosed", "remediation", "mineClosed",
                                             "remediation"))
  # The same url in another namespace does not share the correction.
  own <- data.table::copy(src)[sourceKey == "ilcAreasAfterECCC", recordNamespace := NA_character_]
  out <- rcRun(layers, rcTable(), sources = own)
  expect_identical(out$features$attr$type, c("mineClosed", "remediation", "remediation",
                                             "remediation"))
  # Two rows for one record and field in one namespace stop, even when the
  # record is absent.
  expect_error(rcRun(layers, rbind(rcTable(sourceID = "Z9"),
                                   rcTable("ilcAreasAfterECCC", sourceID = "Z9"))),
               "one record and field.*ilcAreas / Z9 / type.*ilcAreasAfterECCC / Z9 / type")
  # A namespace is a name: no source of that key is needed.
  named <- data.table::copy(src)[sourceKey == "ilcAreasAfterECCC", recordNamespace := "ilcArea"]
  expect_invisible(validateRegistry("sources", named))
})

test_that("a supplement-only catalog validates and builds; the shipped row applies by namespace", {
  src <- registry("sources")
  cat3 <- src[sourceKey %in% c("ecccHumanLines", "ecccHumanPolys", "ilcAreasAfterECCC")]
  expect_invisible(validateRegistry("sources", cat3))
  newer <- rcAreas(c("1002082", "B1"), on = 2024L)
  out <- suppressMessages(runAdapters(list(ilcAreasAfterECCC = newer), sources = cat3))
  expect_identical(out$features$attr$featureID, c("ilcAreasAfterECCC:1002082", "ilcAreasAfterECCC:B1"))
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  expect_identical(out$corrections$usage, "applied")
  # Corrections off: the same build as before them.
  off <- rcRun(list(ilcAreasAfterECCC = newer), sources = cat3)
  expect_identical(off$features$attr$type, c("remediation", "remediation"))
})

test_that("a same-type correction keeps the record's own zone", {
  # A winter road with its own 300 m zone; the row confirms its type.
  l <- rcLines(c("L1"), zoi = 300)
  out <- rcRun(list(ilcLines = l), rcTable("ilcLines", "L1", value = "winterRoad"))
  expect_identical(out$features$attr$type, "winterRoad")
  expect_identical(out$features$attr$corrected, "type")
  expect_identical(out$overrides$featureID, "ilcLines:L1")
  expect_identical(out$corrections$nFeatures, 1L)
  plain <- rcRun(list(ilcLines = l))
  expect_equal(sum(rcZones(out)$area_m2), sum(rcZones(plain)$area_m2))
  # A type change drops it.
  out <- rcRun(list(ilcLines = rcLines(c("L1", "L2"))), rcTable("ilcLines", "L1", value = "highway"))
  expect_identical(out$features$attr$type, c("highway", "winterRoad"))
  expect_identical(out$overrides$featureID, "ilcLines:L2")
})

test_that("an unknown sourceKey in a given table stops, naming the row", {
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")), rcTable("ilcAreaz")),
               "unknown sourceKey.*ilcAreaz / A1 / type")
  expect_error(suppressMessages(adaptILC(areas = rcAreas("A1"), corrections = rcTable("ilcAreaz"))),
               "unknown sourceKey.*ilcAreaz / A1 / type")
})

test_that("shipped rows of a source not in the build's catalog are unused, not errors", {
  one <- registry("sources")[sourceKey == "ilcLines"]
  expect_message(out <- runAdapters(list(ilcLines = rcLines("L1")), sources = one),
                 "not in this build.*ilcAreas / 1002082 / type")
  expect_identical(out$corrections$nFeatures, 0L)
  expect_identical(out$features$attr$type, "winterRoad")
  # A given table is checked against the given sources.
  expect_error(rcRun(list(ilcLines = rcLines("L1")), rcTable(), sources = one),
               "unknown sourceKey.*ilcAreas / A1 / type")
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

test_that("unused corrections: one message telling absent records from absent sources", {
  rc <- rbind(rcTable(), rcTable(sourceID = "Z9"), rcTable("cldfFootprint", "7"))
  msgs <- testthat::capture_messages(
    out <- runAdapters(list(ilcAreas = rcAreas(c("A1", "A2"))), corrections = rc))
  unused <- grep("not used", msgs, value = TRUE)
  expect_length(unused, 1L)
  expect_match(unused, "no matching feature retained from the layers searched: ilcAreas / Z9 / type")
  expect_match(unused, "source not in this build: cldfFootprint / 7 / type")
  expect_identical(out$corrections$nFeatures, c(1L, 0L, 0L))
  expect_identical(out$corrections$usage, c("applied", "noFeatureRetained", "sourceNotInBuild"))
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  # All used: no such message.
  expect_no_message(runAdapters(list(ilcAreas = rcAreas("A1")), corrections = rcTable()),
                    message = "not used")
})

test_that("a build without corrections is unchanged", {
  layers <- list(ilcAreas = rcAreas(c("A1", "A2")), ilcLines = rcLines("L1"))
  plain <- rcRun(layers)
  direct <- suppressMessages(adaptILC(lines = layers$ilcLines, areas = layers$ilcAreas,
                                      corrections = noCorrections()))
  expect_identical(plain$features$attr, direct$features$attr)
  expect_identical(plain$overrides, direct$overrides)
  expect_true(all(is.na(plain$features$attr$corrected)))
  expect_identical(nrow(plain$corrections), 0L)
  # A table with no row for these records changes nothing either.
  other <- rcRun(layers, rcTable(sourceID = "Z9"))
  expect_identical(other$features$attr, direct$features$attr)
  expect_identical(other$overrides, direct$overrides)
})

test_that("corrected is part of the schema; an older object upgrades with NA", {
  expect_identical(tail(names(featureColumns()), 1L), "corrected")
  x <- suppressMessages(adaptILC(areas = rcAreas("A1"), corrections = noCorrections()))$features
  legacy <- x
  legacy$attr <- data.table::copy(x$attr)[, corrected := NULL]
  expect_error(validateFeatures(legacy), "upgrade")
  up <- validateFeatures(legacy, upgrade = TRUE)
  expect_identical(up$attr, x$attr)
  expect_identical(queryFeatures(legacy)$attr, x$attr)
})

test_that("an object of the transitions schema without corrected upgrades without the old checks", {
  # A feature loaded recovered with an observed end is valid in the current
  # schema; only the old ageing could not be told from it.
  attr <- data.table::data.table(featureID = "r:1", type = "camp", status = "recovered",
                                 yearOn = 2000L, yearOff = 2010L, origin = "observed",
                                 source = "test", sourceID = "1")
  x <- addFeatures(newFeatures(), attr, {
    g <- terra::vect(rcSq(0), crs = "ESRI:102002"); g$featureID <- "r:1"; g })
  expect_silent(validateFeatures(x))
  legacy <- x
  legacy$attr <- data.table::copy(x$attr)[, corrected := NULL]
  expect_identical(queryFeatures(legacy)$attr, x$attr)
  expect_identical(validateFeatures(legacy, upgrade = TRUE)$attr, x$attr)
})

test_that("a record the adapter read but did not keep counts as no feature retained", {
  # The Historic version is left out of the supplement.
  v <- rcAreas(c("A1", "B1"), on = c(2001L, 2024L), off = c(2023L, 2025L),
               version = c("Historic", "Current"))
  out <- rcRun(list(ilcAreasAfterECCC = v), rcTable())
  expect_identical(out$corrections$nFeatures, 0L)
  expect_identical(out$corrections$usage, "noFeatureRetained")
})

test_that("shipped rows outside the build's catalog are unused before their values are checked", {
  # A type catalog without mineClosed and an ECCC-only source catalog.
  types <- registry("disturbanceTypes")[type != "mineClosed"]
  one <- registry("sources")[sourceKey == "ecccHumanLines"]
  v <- terra::vect("LINESTRING (0 0, 1000 0)", crs = "ESRI:102002")
  terra::values(v) <- data.frame(OBJECTID = 7L, Class = "Road", HDYR = "2020", Year_added = 2015L)
  expect_message(out <- runAdapters(list(ecccHumanLines = v), sources = one, types = types),
                 "source not in this build: ilcAreas / 1002082 / type")
  expect_identical(out$corrections$usage, "sourceNotInBuild")
  expect_identical(out$features$attr$type, "allSeasonRoad")
})

test_that("the corrections are checked in every build, also of empty layers and with types = NULL", {
  goldRow <- rcTable(value = "goldMine")
  # A zero-row ILC area layer: nothing to correct, the table is still checked.
  expect_error(rcRun(list(ilcAreas = rcAreas("A1")[0]), goldRow),
               "not a disturbanceTypes type.*ilcAreas / A1 / type = goldMine")
  expect_error(suppressMessages(adaptILC(areas = rcAreas("A1")[0], corrections = goldRow)),
               "not a disturbanceTypes type")
  # An explicit types = NULL checks against the shipped types.
  v <- terra::vect("LINESTRING (0 0, 1000 0)", crs = "ESRI:102002")
  terra::values(v) <- data.frame(OBJECTID = 7L, Class = "Road", HDYR = "2020", Year_added = 2015L)
  ecccGold <- rcTable("ecccHumanLines", "7", value = "goldMine")
  expect_error(suppressMessages(adaptECCC(lines = v, types = NULL, corrections = ecccGold)),
               "not a disturbanceTypes type.*ecccHumanLines / 7 / type = goldMine")
  expect_error(rcRun(list(ecccHumanLines = v), ecccGold, types = NULL),
               "not a disturbanceTypes type.*ecccHumanLines / 7 / type = goldMine")
})

test_that("the returned corrections table round-trips and carries no internal marker", {
  v <- rcAreas(c("1002082", "B1"))
  out <- suppressMessages(runAdapters(list(ilcAreas = v)))
  expect_null(attr(out$corrections, "resolvedCorrections"))
  back <- out$corrections[, names(registryColumns("recordCorrections")), with = FALSE]
  expect_null(attr(back, "resolvedCorrections"))
  direct <- suppressMessages(adaptILC(areas = v, corrections = back))
  expect_identical(direct$features$attr$type, c("mineClosed", "remediation"))
  again <- suppressMessages(runAdapters(list(ilcAreas = v), corrections = back))
  expect_identical(again$features$attr$type, c("mineClosed", "remediation"))
  expect_identical(again$corrections$usage, "applied")
  # A table made by hand is checked at both entry points, whatever it carries.
  bad <- data.table::copy(back)[, sourceKey := "nowhere"]
  data.table::setattr(bad, "resolvedCorrections", TRUE)
  expect_error(suppressMessages(adaptILC(areas = v, corrections = bad)),
               "unknown sourceKey.*nowhere / 1002082 / type")
  expect_error(suppressMessages(runAdapters(list(ilcAreas = v), corrections = bad)),
               "unknown sourceKey.*nowhere / 1002082 / type")
})

test_that("an empty or blank recordNamespace is the source's own key", {
  v <- rcAreas(c("1002082", "B1"))
  # Blank in the Unicode sense: also vertical tab, form feed, no-break space.
  for (blank in c("", "  ", " \t\r\n", "\v", "\f", "\u00a0", "\u2003 \v")) {
    src <- data.table::copy(registry("sources"))[sourceKey == "ilcAreas", recordNamespace := blank]
    expect_invisible(validateRegistry("sources", src))
    out <- suppressMessages(runAdapters(list(ilcAreas = v), sources = src))
    expect_identical(out$features$attr$type, c("mineClosed", "remediation"), info = blank)
    expect_identical(out$corrections$usage, "applied", info = blank)
  }
})

test_that("namespace and record ID are matched as separate values", {
  # Pasted together, "A" + "B\rC" and "A\rB" + "C" would be one key.
  src <- data.table::copy(registry("sources"))
  src[sourceKey == "ilcAreas", recordNamespace := "A"]
  src[sourceKey == "ilcAreasAfterECCC", recordNamespace := "A\rB"]
  newer <- rcAreas(c("C", "D"), on = 2024L)
  rc <- rcTable("ilcAreas", "B\rC")
  out <- rcRun(list(ilcAreasAfterECCC = newer), rc, sources = src)
  expect_identical(out$features$attr$type, c("remediation", "remediation"))
  expect_identical(out$corrections$nFeatures, 0L)
  # Nor are two such rows duplicates of each other.
  two <- rbind(rcTable("ilcAreas", "B\rC"), rcTable("ilcAreasAfterECCC", "C"))
  out <- rcRun(list(ilcAreasAfterECCC = newer), two, sources = src)
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  expect_identical(out$corrections$nFeatures, c(0L, 1L))
})

test_that("characters inside a recordNamespace are kept as they are", {
  src <- data.table::copy(registry("sources"))[sourceKey == "ilcAreas", recordNamespace := "A\vB"]
  ns <- northernDisturbance:::recordNamespaces(c("ilcAreas", "ilcLines"), src)
  expect_identical(ns, c("A\vB", "ilcLines"))
})

test_that("a public adapter call during a build checks and uses its own corrections", {
  v <- rcAreas(c("1002082", "B1"))
  seen <- list()
  out <- withCallingHandlers(
    runAdapters(list(ilcAreas = v)),
    message = function(m) {
      if (!length(seen) && grepl("records corrected", conditionMessage(m))) {
        seen$zero <<- suppressMessages(adaptILC(areas = v, corrections = noCorrections()))
        seen$unknown <<- tryCatch(
          suppressMessages(adaptILC(areas = v, corrections = rcTable("nowhere", "1002082"))),
          error = conditionMessage)
      }
      invokeRestart("muffleMessage")
    })
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  # A table with no rows corrects nothing, whatever the build around it applies.
  expect_identical(seen$zero$features$attr$type, c("remediation", "remediation"))
  expect_true(all(is.na(seen$zero$features$attr$corrected)))
  expect_match(seen$unknown, "unknown sourceKey.*nowhere / 1002082 / type")
})

test_that("a build inside a build does not disturb the outer one", {
  areas <- rcAreas(c("A1", "B1"))
  road <- terra::vect("LINESTRING (0 0, 1000 0)", crs = "ESRI:102002")
  terra::values(road) <- data.frame(OBJECTID = 7L, Class = "Road", HDYR = "2020", Year_added = 2015L)
  layers <- list(ilcAreas = areas, ecccHumanLines = road)
  tab <- rbind(rcTable("ilcAreas", "A1"), rcTable("ecccHumanLines", "7", value = "winterRoad"))
  seen <- list()
  out <- withCallingHandlers(
    runAdapters(layers, corrections = tab),
    message = function(m) {
      # After the first adapter (ILC) and before the second (ECCC).
      if (!length(seen) && grepl("adaptILC: .*records corrected", conditionMessage(m))) {
        seen$ok <<- rcRun(list(ilcAreas = areas))
        seen$failed <<- tryCatch(rcRun(list(ilcAreas = areas), rcTable(value = "goldMine")),
                                 error = conditionMessage)
        # The outer build checked its own copy: a later change of the caller's
        # table, by reference, does not reach it.
        data.table::set(tab, j = "sourceKey", value = "nowhere")
      }
      invokeRestart("muffleMessage")
    })
  expect_identical(seen$ok$features$attr$type, c("remediation", "remediation"))
  expect_match(seen$failed, "not a disturbanceTypes type")
  expect_identical(tab$sourceKey, c("nowhere", "nowhere"))
  a <- out$features$attr
  expect_identical(a$type[match(c("A1", "7"), a$sourceID)], c("mineClosed", "winterRoad"))
  expect_identical(out$corrections$sourceKey, c("ilcAreas", "ecccHumanLines"))
  expect_identical(out$corrections$usage, c("applied", "applied"))
})

test_that("the returned corrections table carries none of the input's attributes", {
  v <- rcAreas(c("A1", "B1"))
  tab <- rcTable()
  data.table::setattr(tab, "resolvedCorrections", TRUE)
  data.table::setattr(tab, "note", "mine")
  data.table::setattr(tab$sourceID, "note", "mine")
  out <- suppressMessages(runAdapters(list(ilcAreas = v), corrections = tab))
  expect_identical(out$corrections$usage, "applied")
  expect_setequal(names(attributes(out$corrections)),
                  c("names", "row.names", "class", ".internal.selfref"))
  expect_true(all(vapply(out$corrections, function(x) is.null(attributes(x)), logical(1))))
  # The caller's table is left as it was.
  expect_identical(attr(tab, "note"), "mine")
})

test_that("every adapter of the sources registry has an implementation that takes its arguments", {
  impl <- northernDisturbance:::adapterImplementations()
  used <- unique(sourceAdapters(registry("sources")[!is.na(adapter)]$sourceKey)$fun)
  expect_setequal(names(impl), used)
  for (fn in used) {
    pub <- names(formals(getExportedValue("northernDisturbance", fn)))
    expect_true(all(sub("^corrections$", "rc", pub) %in% names(formals(impl[[fn]]))), info = fn)
  }
})

test_that("runAdapters() matches a catalog's argument names as the exported adapter does", {
  v <- rcAreas(c("1002082", "B1"))
  # An abbreviation of `areas`, as a call of adaptILC() takes it.
  src <- data.table::copy(registry("sources"))[sourceKey == "ilcAreas", adapter := "adaptILC:area"]
  expect_invisible(validateRegistry("sources", src))
  out <- suppressMessages(runAdapters(list(ilcAreas = v), sources = src))
  expect_identical(out$features$attr$type, c("mineClosed", "remediation"))
  expect_identical(out$corrections$usage, "applied")
  # An argument of the implementation only is not one of the adapter.
  src <- data.table::copy(registry("sources"))[sourceKey == "ilcAreas", adapter := "adaptILC:keys"]
  expect_error(suppressMessages(runAdapters(list(ilcAreas = v), sources = src)),
               "^runAdapters: adaptILC: unused argument \\(keys = ilcAreas\\)$")
})
