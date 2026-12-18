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
# The UIDs counted in a year.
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
  expect_message(out <- adaptILC(l),
                 "2 records with no YearOnLandscape.*Trail \\(1\\), Winter Road \\(1\\)")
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

test_that("the Current records of both layers state one inventory year", {
  # One layer: two years, with the number of records of each.
  a <- ilcA(c("A1", "A2", "A3"), c(2025L, 2025L, 2001L), c(2024L, 2025L, 2025L))
  expect_error(adaptILC(areas = a), "more than one.*2024 \\(1 record\\), 2025 \\(2 records\\)")
  # Two layers, each with its own year.
  expect_error(adaptILC(ilcL("L1", 2001L, 2024L), ilcA("A1", 2001L)),
               "more than one.*2024 \\(1 record\\), 2025 \\(1 record\\)")
  # None, in one layer or in both: no maximum and no clock to fall back on.
  for (blank in c(NA, -999L)) {
    expect_error(adaptILC(areas = ilcA(c("A1", "A2"), 2001L, blank)), "none of the 2 Current")
    expect_error(adaptILC(ilcL("L1", 2001L, blank), ilcA("A1", 2001L, blank)),
                 "none of the 2 Current")
  }
  # The end of a retired record states nothing about the inventory.
  expect_error(adaptILC(areas = ilcA(c("A1", "A2"), 2001L, c(2023L, NA),
                                     c("Historic", "Current"))), "none of the 1 Current")
  expect_identical(quiet(areas = ilcA(c("A1", "A2"), 2001L, c(2023L, 2025L),
                                      c("Historic", "Current")))$features$attr$yearOff,
                   c(2024L, NA))
})

test_that("the year of one layer holds for a blank one beside it", {
  blank <- function(on) ilcA("A1", on, NA_integer_)
  out <- adaptILC(ilcL("L1", 2001L), blank(2025L))
  expect_identical(out$features$attr$yearOn, c(2001L, 2025L))
  expect_error(adaptILC(ilcL("L1", 2001L), blank(2026L)),
               "ilcAreas: YearOnLandscape.*1900 to 2025.*A1 = 2026")
  # A blank record beside a dated one in the same layer is ignored too.
  out <- adaptILC(areas = ilcA(c("A1", "A2"), 2001L, c(NA, 2025L)))
  expect_identical(out$features$attr$yearOff, c(NA_integer_, NA_integer_))
  # No record is retired after the inventory.
  expect_error(adaptILC(areas = ilcA(c("A1", "A2"), 2001L, c(2026L, 2025L),
                                     c("Historic", "Current"))), "YearOffOrChanged.*A1 = 2026")
})

# ILC areas, with mines of another inventory (onset 2015) unless `mine` is FALSE.
rateFeats <- function(areas, mine = TRUE) {
  x <- quiet(areas = areas)$features
  if (!mine) return(x)
  g <- terra::vect(ilcSq(20000), crs = "ESRI:102002")
  g$featureID <- "ecccHumanPolys:1"
  addFeatures(x, data.frame(featureID = "ecccHumanPolys:1", type = "mineActive",
                            status = "active", yearOn = 2015L, yearBasis = "onset",
                            origin = "observed", source = "ecccHumanPolys"), g)
}
ilcRates <- function(x, years = c(2009, 2019)) {
  sa <- terra::vect("POLYGON ((-1e5 -1e5, 1e5 -1e5, 1e5 1e5, -1e5 1e5, -1e5 -1e5))",
                    crs = "ESRI:102002")
  observedRates(x, sa, years, maps = registry("generatorMaps"),
                types = registry("disturbanceTypes"), maxMissingShare = 1)
}

test_that("retired ILC records that cannot change a rate do not block another inventory", {
  retired <- function(type, on, off) {
    ilcA(c("A1", "A2"), c(on, 2001L), c(off, 2025L), c("Historic", "Current"), type = type)
  }
  mine <- function(x) x[x$nNewSites > 0]
  # A camp (no generator class), retired before or in the period.
  for (off in c(1999L, 2015L)) {
    r <- mine(ilcRates(rateFeats(retired("Camp", 1990L, off))))
    expect_identical(r$nNewSites, 1L)
    expect_equal(r$addedKm2PerYear, 0.1, tolerance = 1e-9)
  }
  # A mine of the same class, wholly before the period. Its first year absent
  # (2009) is the last year before it.
  for (off in c(1999L, 2008L)) {
    r <- mine(ilcRates(rateFeats(retired("Mining-Active", 1990L, off))))
    expect_equal(r$addedKm2PerYear, 0.1, tolerance = 1e-9)
    expect_equal(r$departedKm2, 0)
  }
})

test_that("observedRates() refuses retired ILC records that start or end in the period", {
  v <- function(on, off) ilcA(c("A1", "A2"), c(on, 2001L), c(off, 2025L),
                              c("Historic", "Current"), type = "Mining-Active")
  # It ends in the period, starts in it, or both; alone or beside another inventory.
  for (y in list(c(1990L, 2009L), c(1990L, 2018L), c(2010L, 2023L), c(2012L, 2015L))) {
    err <- tryCatch(ilcRates(rateFeats(v(y[1], y[2]))), error = conditionMessage)
    expect_match(err, "class .*1 ILC record.*ilcAreas:A1")
    expect_no_match(err, "ilcAreas:A2")
    # It claims nothing about the land, and says what to do with old output.
    expect_match(err, "not known to be a change on the land")
    expect_match(err, "cannot tell Current from Historic.*run adaptILC\\(\\) again")
    expect_no_match(err, "replaced|corrected")
  }
  expect_error(ilcRates(rateFeats(v(2012L, 2015L), mine = FALSE)), "ILC record")
})
