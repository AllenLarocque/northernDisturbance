# Versioned ILC records: Current, and Historic (retired). Small in-memory
# fixtures in ESRI:102002; no network.

# A 1 km square at x0 (m).
ilcSq <- function(x0 = 0) {
  sprintf("POLYGON ((%f 0, %f 0, %f 1000, %f 1000, %f 0))", x0, x0 + 1000, x0 + 1000, x0, x0)
}
ilcA <- function(UID, on, off = 2025L, version = "Current", reason = NA_character_,
                 type = "Camp", wkt = rep(ilcSq(), length(UID))) {
  v <- terra::vect(wkt, crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FootprintArea_Ha = 100,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = reason)
  v
}
ilcL <- function(UID, on, off = 2025L, version = "Current", type = "Winter Road") {
  v <- terra::vect(rep("LINESTRING (50000 0, 60000 0)", length(UID)), crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FCODE = NA_character_,
                                 ZOI = 1000, Priority = NA_real_, LinearWidth_m = 10,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = NA_character_)
  v
}
dup <- "Removing Duplicate Feature"
quiet <- function(...) suppressMessages(adaptILC(...))
# The UIDs on the landscape in a year.
here <- function(out, year) {
  st <- statusAt(out$features, year)
  sub("^[^:]*:", "", st$featureID[st$present])
}
ilcZones <- function(out, year) {
  suppressMessages(buildInfluence(out$features, overrides = out$overrides,
                                  framework = "bathurstCLDF", variant = "plan",
                                  year = year, sources = registry("sources")))
}
ilcTotal <- function(out, year) sum(ilcZones(out, year)$area_m2)

test_that("a Current record stays: a run for 2025 or later keeps it", {
  out <- adaptILC(ilcL("L1", 2010L), ilcA("A1", 2010L))
  expect_identical(out$features$attr$yearOff, c(NA_integer_, NA_integer_))
  expect_identical(here(out, 2009L), character(0))
  for (y in c(2010L, 2024L, 2025L, 2030L)) expect_identical(here(out, y), c("L1", "A1"))
  now <- ilcTotal(out, 2024L)
  expect_gt(now, 0)
  expect_identical(ilcTotal(out, 2025L), now)
  expect_identical(ilcTotal(out, 2030L), now)
})

test_that("a retired record is present from its first to its last year, both included", {
  # As Diavik: 2001 to 2008, then the next record from 2009.
  # The new one lies elsewhere: the years come from the dates, not the site.
  out <- quiet(areas = ilcA(c("old", "new"), c(2001L, 2009L), c(2008L, 2025L),
                            c("Historic", "Current"), wkt = ilcSq(c(0, 5000))))
  expect_identical(out$features$attr$yearOff, c(2009L, NA))
  expect_identical(here(out, 2000L), character(0))
  expect_identical(here(out, 2001L), "old")
  expect_identical(here(out, 2008L), "old")
  expect_identical(here(out, 2009L), "new")
  expect_identical(here(out, 2030L), "new")
  # Lines alike.
  out <- quiet(ilcL(c("old", "new"), c(2001L, 2009L), c(2008L, 2025L),
                    c("Historic", "Current")))
  expect_identical(here(out, 2008L), "old")
  expect_identical(here(out, 2009L), "new")
})

test_that("a retired record with equal start and end years is present that one year", {
  out <- quiet(areas = ilcA(c("one", "now"), c(2023L, 2024L), c(2023L, 2025L),
                            c("Historic", "Current"), wkt = ilcSq(c(0, 5000))))
  expect_identical(here(out, 2022L), character(0))
  expect_identical(here(out, 2023L), "one")
  expect_identical(here(out, 2024L), "now")
})

test_that("no retired record is dropped, whatever its reason and whatever lies on its site", {
  # As ILC areas 1002082 and 1002173 (Tundra Gold Mine).
  v <- ilcA(c("1002082", "1002173", "c2020", "c2024"), c(2001L, 2001L, 2020L, 2024L),
            c(2023L, 2023L, 2025L, 2025L), c("Historic", "Historic", "Current", "Current"),
            c(dup, dup, NA, NA), c("Remediation", "Miscellaneous", "Camp", "Camp"))
  out <- quiet(areas = v)
  expect_identical(here(out, 2000L), character(0))
  expect_identical(here(out, 2001L), c("1002082", "1002173"))
  expect_identical(here(out, 2019L), c("1002082", "1002173"))
  # The versions overlap from 2020; the plan total is a union, so nothing adds twice.
  expect_identical(here(out, 2023L), c("1002082", "1002173", "c2020"))
  expect_identical(here(out, 2024L), c("c2020", "c2024"))
  expect_equal(ilcTotal(out, 2023L), ilcTotal(out, 2024L), tolerance = 1e-6)
  # The reason changes nothing: not known, empty or no field at all.
  for (r in c("Suspected Revegetation", "Never seen before", "", NA)) {
    v$HistoricReason[1:2] <- r
    expect_identical(quiet(areas = v)$features$attr$yearOff, c(2024L, 2024L, NA, NA))
  }
  v$HistoricReason <- NULL
  expect_identical(quiet(areas = v)$features$attr$yearOff, c(2024L, 2024L, NA, NA))
})

test_that("a message counts the retired records per reason", {
  v <- ilcA(paste0("A", 1:4), 2001L, c(2010L, 2011L, 2012L, 2025L),
            c(rep("Historic", 3), "Current"), c(dup, dup, NA, NA))
  expect_message(adaptILC(areas = v),
                 "ilcAreas: 3 retired.*Removing Duplicate Feature \\(2\\), no reason given \\(1\\)")
  expect_no_message(adaptILC(areas = v[4]))
})

test_that("Version is required and must be known", {
  a <- ilcA(c("A1", "A2"), 2001L)
  l <- ilcL(c("L1", "L2"), 2001L)
  a$Version[2] <- "Retired"
  expect_error(adaptILC(areas = a), "Version.*A2 = Retired")
  l$Version[2] <- NA_character_
  expect_error(adaptILC(l), "Version.*L2")
  a$Version <- NULL
  expect_error(adaptILC(areas = a), "missing fields: Version")
})

test_that("a retired record needs a last year, not before its first", {
  for (bad in c(NA, -999L, 1999L)) {
    v <- ilcA(c("A1", "A2"), 2001L, c(bad, 2025L), c("Historic", "Current"), dup)
    expect_error(adaptILC(areas = v), "YearOffOrChanged.*A1")
  }
})

test_that("a layer with records but no Current one stops; an empty layer does not", {
  gone <- ilcA(c("A1", "A2"), 2001L, 2023L, "Historic", dup)
  expect_error(adaptILC(areas = gone), "ilcAreas.*no Current record")
  # The other layer does not hide it.
  expect_error(adaptILC(ilcL("L1", 2001L), gone), "ilcAreas.*no Current record")
  out <- quiet(ilcL("L1", 2001L), gone[0])
  expect_identical(out$features$attr$featureID, "ilcLines:L1")
})

test_that("undated records are always present, counted per type; -999 is undated", {
  l <- ilcL(c("L1", "L2", "L3"), c(NA, NA, 2010L), type = c("Winter Road", "Trail", "Trail"))
  expect_message(out <- adaptILC(l), "2 records with no YearOnLandscape.*Trail \\(1\\), Winter Road \\(1\\)")
  expect_identical(here(out, 1900L), c("L1", "L2"))
  a <- ilcA(c("A1", "A2", "A3"), c(-999L, 2010L, NA))
  msg <- paste(capture_messages(out <- adaptILC(areas = a)), collapse = "")
  expect_match(msg, "Camp (2)", fixed = TRUE)
  expect_match(msg, "-999.*A1")
  expect_no_match(msg, "A3")
  expect_identical(out$features$attr$yearOn, c(NA, 2010L, NA))
  expect_identical(here(out, 1900L), c("A1", "A3"))
})

test_that("a start year outside 1900 to the inventory year stops, naming the records", {
  for (bad in list(0, 1899, 2026, 9999, 2001.5, Inf, "unknown")) {
    v <- ilcA(c("A1", "A2"), c(2001, 2002))
    v$YearOnLandscape <- if (is.character(bad)) c(bad, "2002") else c(bad, 2002)
    expect_error(adaptILC(areas = v), "YearOnLandscape.*1900 to 2025.*A1")
  }
  expect_identical(quiet(areas = ilcA(c("A1", "A2"), c(1900L, 2025L)))$features$attr$yearOn,
                   c(1900L, 2025L))
})

test_that("an inventory whose counted features are all gone still builds", {
  # A retired camp, and a Current trail that the plan does not count.
  out <- quiet(ilcL("L1", 2001L, type = "Trail"),
               ilcA(c("A1", "A2"), c(2001L, 2024L), c(2010L, 2025L),
                    c("Historic", "Current"), type = c("Camp", "Remediation")))
  expect_gt(ilcTotal(out, 2010L), 0)
  for (y in c(2011L, 2024L, 2030L)) expect_identical(nrow(ilcZones(out, y)), 0)
  # Every observed feature ended, with nothing else in the run.
  only <- queryFeatures(out$features, featureID = "ilcAreas:A1")
  z <- buildInfluence(only, framework = "bathurstCLDF", variant = "plan", year = 2024L,
                      sources = registry("sources"))
  expect_identical(nrow(z), 0)
})

test_that("observedRates() refuses retired ILC records", {
  v <- ilcA(c("A1", "A2"), c(2001L, 2011L), c(2010L, 2025L), c("Historic", "Current"),
            type = "Mining-Active")
  sa <- terra::vect("POLYGON ((-1e5 -1e5, 1e5 -1e5, 1e5 1e5, -1e5 1e5, -1e5 -1e5))",
                    crs = "ESRI:102002")
  rates <- function(x) observedRates(x, sa, c(2005, 2020), maps = registry("generatorMaps"),
                                     types = registry("disturbanceTypes"), maxMissingShare = 1)
  x <- quiet(areas = v)$features
  expect_error(rates(x), "observedRates: 1 retired ILC records.*ilcAreas:A1")
  expect_s3_class(rates(queryFeatures(x, featureID = "ilcAreas:A2")), "data.table")
})
