# Versioned ILC records: Current, and Historic (retired) with a reason. Small
# in-memory fixtures in ESRI:102002; no network.

# A 1 km square at x0 (m), or the part of it from `from` to `to` (0 to 1).
ilcSq <- function(x0 = 0, from = 0, to = 1) {
  a <- x0 + 1000 * from
  b <- x0 + 1000 * to
  sprintf("POLYGON ((%f 0, %f 0, %f 1000, %f 1000, %f 0))", a, b, b, a, a)
}
ilcA <- function(wkt, UID, on, off = 2025L, version = "Current", reason = NA_character_,
                 type = "Camp") {
  v <- terra::vect(wkt, crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FootprintArea_Ha = 100,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = reason)
  v
}
ilcL <- function(wkt, UID, on, off = 2025L, version = "Current", reason = NA_character_,
                 type = "Winter Road") {
  v <- terra::vect(wkt, crs = "ESRI:102002")
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FCODE = NA_character_,
                                 ZOI = 1000, Priority = NA_real_, LinearWidth_m = 10,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version, HistoricReason = reason)
  v
}
dup <- "Removing Duplicate Feature"
quiet <- function(...) suppressMessages(adaptILC(...))$features$attr
endOf <- function(a, id) a$yearOff[a$featureID == id]
ilcTotal <- function(out, year) {
  z <- suppressMessages(buildInfluence(out$features, overrides = out$overrides,
                                       framework = "bathurstCLDF", variant = "plan",
                                       year = year, sources = registry("sources")))
  sum(z$area_m2)
}

test_that("a Current record has no end year: a run for 2025 or later keeps it", {
  out <- adaptILC(ilcL("LINESTRING (50000 0, 60000 0)", "L1", NA),
                  ilcA(ilcSq(), "A1", 2010L))
  expect_identical(out$features$attr$yearOff, c(NA_integer_, NA_integer_))
  now <- ilcTotal(out, 2024L)
  expect_gt(now, 0)
  expect_identical(ilcTotal(out, 2025L), now)
  expect_identical(ilcTotal(out, 2030L), now)
})

test_that("a revegetated record ends in YearOffOrChanged, whatever lies on its site", {
  v <- ilcA(c(ilcSq(), ilcSq()), c("A1", "A2"), c(2001L, 2001L), c(2023L, 2025L),
            c("Historic", "Current"), c("Suspected Revegetation", NA))
  expect_message(out <- adaptILC(areas = v), "Suspected Revegetation (1)", fixed = TRUE)
  expect_identical(out$features$attr$yearOff, c(2023L, NA))
})

test_that("a database edit is dropped when Current records cover its site from its start", {
  reasons <- c(dup, "Feature Geometry Updated", "Feature Attributes Updated",
               "Updating Feature Attributes")
  x <- 5000 * (0:3)
  v <- ilcA(c(ilcSq(x[1]), ilcSq(x[2]), ilcSq(x[3]), ilcSq(x[4]),
              ilcSq(x[1]), ilcSq(x[2]), ilcSq(x[3]), ilcSq(x[4])),
            paste0("A", 1:8), rep(c(2008L, 2008L, 2008L, 2008L), 2),
            rep(c(2023L, 2025L), each = 4), rep(c("Historic", "Current"), each = 4),
            c(reasons, rep(NA, 4)))
  msg <- capture_messages(out <- adaptILC(areas = v))
  expect_identical(out$features$attr$featureID, paste0("ilcAreas:A", 5:8))
  expect_identical(out$features$polygons$featureID, paste0("ilcAreas:A", 5:8))
  for (r in reasons) expect_match(paste(msg, collapse = ""), paste0(r, " (1)"), fixed = TRUE)
  expect_match(paste(msg, collapse = ""), "dropped 4")
})

test_that("a database edit is kept until Current records cover its site (Tundra Gold Mine)", {
  # As ILC areas 1002082 and 1002173: retired in 2023, present since 2001; the
  # Current records on the site start in 2020 (a small part) and 2024.
  v <- ilcA(c(ilcSq(), ilcSq(), ilcSq(to = 0.3), ilcSq(from = 0.3)),
            c("A1", "A2", "A3", "A4"), c(2001L, 2001L, 2020L, 2024L),
            c(2023L, 2023L, 2025L, 2025L), c("Historic", "Historic", "Current", "Current"),
            c(dup, dup, NA, NA), c("Remediation", "Miscellaneous", "Camp", "Camp"))
  expect_message(out <- adaptILC(areas = v), "kept 2.*Removing Duplicate Feature \\(2\\)")
  a <- out$features$attr
  # 2024, not the edit year: the site never drops out in between.
  expect_identical(endOf(a, "ilcAreas:A1"), 2024L)
  expect_identical(endOf(a, "ilcAreas:A2"), 2024L)
  expect_identical(a$yearOn, c(2001L, 2001L, 2020L, 2024L))
  for (y in c(2019L, 2023L, 2024L, 2030L)) expect_gt(ilcTotal(out, y), 0)
})

test_that("records that together cover nearly all of the site replace it; less does not", {
  retired <- function(...) ilcA(c(ilcSq(), ...), paste0("A", 1:3), c(2001L, 2010L, 2015L),
                                c(2020L, 2025L, 2025L), c("Historic", "Current", "Current"),
                                c(dup, NA, NA))
  # 30 % from 2010 and all of it from 2015.
  expect_identical(endOf(quiet(areas = retired(ilcSq(to = 0.3), ilcSq(from = 0.3))),
                         "ilcAreas:A1"), 2015L)
  # 20 % and 80 % with the rest bare: no replacement, so YearOffOrChanged.
  v <- retired(ilcSq(to = 0.2), ilcSq(to = 0.8))
  expect_message(adaptILC(areas = v), "never cover their site: Removing Duplicate Feature \\(1\\)")
  expect_identical(endOf(quiet(areas = v), "ilcAreas:A1"), 2020L)
  # Both numbers are arguments.
  expect_identical(endOf(quiet(areas = v, coverShare = 0.7), "ilcAreas:A1"), 2015L)
  whole <- retired(ilcSq(to = 0.5), ilcSq(from = 0.5))
  expect_identical(endOf(quiet(areas = whole, coverShare = 1), "ilcAreas:A1"), 2015L)
  expect_error(adaptILC(areas = v, coverShare = 0), "coverShare")
  expect_error(adaptILC(areas = v, coverDistM = 0), "coverDistM")
})

test_that("a replacement may be in the other layer, of another type, or undated", {
  # A retired line inside a Current area.
  l <- ilcL("LINESTRING (100 500, 900 500)", "L1", 2005L, 2023L, "Historic", dup)
  a <- quiet(l, ilcA(ilcSq(), "A1", 2012L, type = "Mining-Active"))
  expect_identical(endOf(a, "ilcLines:L1"), 2012L)
  # An undated Current record is present in every year, so it covers from the start.
  a <- quiet(l, ilcA(ilcSq(), "A1", NA_integer_))
  expect_identical(a$featureID, "ilcAreas:A1")
  # A layer given alone is matched against itself only.
  expect_identical(endOf(quiet(l), "ilcLines:L1"), 2023L)
})

test_that("a redrawn line counts as the same site within coverDistM", {
  redrawn <- function(dy) ilcL(c("LINESTRING (0 0, 10000 0)",
                                 sprintf("LINESTRING (0 %d, 10000 %d)", dy, dy)),
                               c("L1", "L2"), c(2008L, 2008L), c(2023L, 2025L),
                               c("Historic", "Current"), c("Feature Geometry Updated", NA))
  out <- suppressMessages(adaptILC(redrawn(20L)))
  expect_identical(out$features$attr$featureID, "ilcLines:L2")
  # The override of the dropped line goes with it.
  expect_identical(out$overrides$featureID, "ilcLines:L2")
  expect_identical(endOf(quiet(redrawn(200L)), "ilcLines:L1"), 2023L)
  expect_identical(quiet(redrawn(200L), coverDistM = 250)$featureID, "ilcLines:L2")
})

test_that("a layer whose records are all dropped gives no features, and the other is kept", {
  l <- ilcL("LINESTRING (100 500, 900 500)", "L1", 2012L, 2023L, "Historic", dup)
  out <- suppressMessages(adaptILC(l, ilcA(ilcSq(), "A1", 2010L)))
  expect_identical(out$features$attr$featureID, "ilcAreas:A1")
  expect_identical(nrow(out$features$lines), 0)
  expect_identical(nrow(out$overrides), 0L)
  expect_invisible(validateFeatures(out$features))
})

test_that("a missing reason follows its registry row, and is named in the message", {
  v <- ilcA(c(ilcSq(), ilcSq()), c("A1", "A2"), c(2001L, 2018L), c(2015L, 2025L),
            c("Historic", "Current"))
  expect_message(out <- adaptILC(areas = v), "(none) (1)", fixed = TRUE)
  expect_identical(endOf(out$features$attr, "ilcAreas:A1"), 2018L)
  v$HistoricReason[1] <- ""
  expect_identical(endOf(quiet(areas = v), "ilcAreas:A1"), 2018L)
})

test_that("an unknown reason stops; a registry row settles it without a code change", {
  v <- ilcA(c(ilcSq(), ilcSq()), c("A1", "A2"), c(2001L, 2001L), c(2015L, 2025L),
            c("Historic", "Current"), c("Flooded", NA))
  err <- tryCatch(adaptILC(areas = v), error = conditionMessage)
  expect_match(err, "Flooded")
  expect_match(err, "A1")
  expect_match(err, "retiredReasons")
  rr <- registry("retiredReasons", overrides = data.frame(
    sourceFamily = "ilc", reason = "Flooded", effect = "removal", source = NA_character_,
    evidence = "Assumption: test"))
  expect_identical(endOf(quiet(areas = v, reasons = rr), "ilcAreas:A1"), 2015L)
  rr$effect[rr$reason == "Flooded"] <- "edit"
  expect_identical(quiet(areas = v, reasons = rr)$featureID, "ilcAreas:A2")
})

test_that("Version and HistoricReason are required, and Version must be known", {
  a <- ilcA(ilcSq(), "A1", 2001L)
  l <- ilcL("LINESTRING (0 0, 1000 0)", "L1", 2001L)
  for (f in c("Version", "HistoricReason")) {
    b <- a
    b[[f]] <- NULL
    expect_error(adaptILC(areas = b), paste("missing fields:", f))
    b <- l
    b[[f]] <- NULL
    expect_error(adaptILC(b), paste("missing fields:", f))
  }
  a$Version <- "Retired"
  expect_error(adaptILC(areas = a), "Version.*A1 = Retired")
  a$Version <- NA_character_
  expect_error(adaptILC(areas = a), "Version.*A1")
})

test_that("a retired record that ends in YearOffOrChanged needs one", {
  v <- ilcA(ilcSq(), "A1", 2001L, NA_integer_, "Historic", "Suspected Revegetation")
  expect_error(adaptILC(areas = v), "YearOffOrChanged.*A1")
  v$HistoricReason <- dup
  expect_error(adaptILC(areas = v), "YearOffOrChanged.*A1")
})

test_that("the retiredReasons registry holds every live ILC reason", {
  rr <- registry("retiredReasons")
  ilc <- rr[sourceFamily == "ilc"]
  expect_setequal(ilc$reason, c(
    dup, "Feature Geometry Updated", "Feature Attributes Updated",
    "Updating Feature Attributes", "Suspected Revegetation", "Seismic", "(none)"))
  expect_identical(ilc[effect == "removal"]$reason, "Suspected Revegetation")
  bad <- data.table::copy(rr)[reason == "Seismic", effect := "gone"]
  expect_error(validateRegistry("retiredReasons", bad), "effect.*Seismic")
  bad[reason == "Seismic", effect := NA_character_]
  expect_error(validateRegistry("retiredReasons", bad), "effect.*Seismic")
})

# Observed squares 50 km apart.
endFeats <- function(yearOff, source, origin = "observed") {
  n <- length(yearOff)
  id <- paste0("f", seq_len(n))
  g <- terra::vect(vapply(seq_len(n), function(i) ilcSq(50000 * i), ""), crs = "ESRI:102002")
  g$featureID <- id
  addFeatures(newFeatures(), data.frame(featureID = id, type = "camp", status = "active",
                                        yearOn = 2000L, yearOff = yearOff, origin = origin,
                                        source = source), g)
}
endBuild <- function(x, year, sources = registry("sources")) {
  buildInfluence(x, framework = "bathurstCLDF", variant = "plan", year = year, sources = sources)
}

test_that("a build stops when every observed feature ends by the report year", {
  x <- endFeats(c(2025L, 2025L), c("ilcLines", "ilcAreas"))
  expect_equal(nrow(endBuild(x, 2024L)), 1)
  err <- tryCatch(endBuild(x, 2025L), error = conditionMessage)
  expect_match(err, "every observed feature.*ilc.*2025")
  expect_error(endBuild(x, 2030L), "every observed feature")
  # One that stays is enough: the two layers are one inventory.
  expect_equal(nrow(endBuild(endFeats(c(2025L, NA), c("ilcLines", "ilcAreas")), 2030L)), 1)
  # Features with no source need no registry.
  expect_error(endBuild(endFeats(2010L, NA_character_), 2020L, sources = NULL),
               "every observed feature")
})

test_that("another inventory or a simulated feature does not hide it", {
  src <- rbind(registry("sources"), data.table::copy(registry("sources"))[
    sourceKey == "ilcAreas", `:=`(sourceKey = "other", adapter = NA_character_,
                                  inventory = "other", coverageGroup = "other")][
    sourceKey == "other"])
  fw <- data.table::copy(registry("frameworks"))[framework == "bathurstCLDF",
                                                 countsInventories := "ilc|other"]
  x <- endFeats(c(2025L, NA), c("ilcAreas", "other"))
  expect_error(buildInfluence(x, framework = "bathurstCLDF", variant = "plan", year = 2025L,
                              sources = src, frameworks = fw), "every observed feature.*ilc")
  x <- endFeats(c(2025L, NA), c("ilcAreas", NA), c("observed", "simulated"))
  expect_error(endBuild(x, 2025L), "every observed feature.*ilc")
  # Simulated features may all end.
  expect_equal(nrow(endBuild(endFeats(2010L, NA_character_, "simulated"), 2020L)), 0)
})
