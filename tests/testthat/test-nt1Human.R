# NT1 human disturbance: ECCC 2020 plus the ILC records that start after it.
# In-memory fixtures in ESRI:102002; no network.
nt1Crs <- "ESRI:102002"
# 1 km lines running east from x0 (m) at height y.
nt1Wkt <- function(x0, y = 0) sprintf("LINESTRING (%f %f, %f %f)", x0, y, x0 + 1000, y)
nt1Eccc <- function(x0 = 0, class = "Road", added = 2015L) {
  v <- terra::vect(nt1Wkt(x0), crs = nt1Crs)
  terra::values(v) <- data.frame(OBJECTID = seq_along(x0), Class = class, HDYR = "2020",
                                 Year_added = added)
  v
}
# A 1 m square on the line of nt1Eccc(): it adds no visible area.
nt1EcccArea <- function() {
  v <- terra::vect("POLYGON ((500 0, 501 0, 501 1, 500 1, 500 0))", crs = nt1Crs)
  terra::values(v) <- data.frame(OBJECTID = 1L, Class = "Mine", HDYR = "2020", Year_added = 2015L)
  v
}
nt1Base <- function() list(ecccHumanLines = nt1Eccc(), ecccHumanPolys = nt1EcccArea())
nt1Ilc <- function(UID, x0, on, type = "All-Season Road", version = "Current", off = 2025L) {
  v <- terra::vect(nt1Wkt(x0), crs = nt1Crs)
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FCODE = NA_character_,
                                 ZOI = NA_real_, Priority = NA_real_, LinearWidth_m = 10,
                                 YearOnLandscape = on, YearOffOrChanged = off,
                                 Version = version)
  v
}
nt1IlcArea <- function(UID, x0, on, type = "Unknown") {
  v <- terra::vect(sprintf("POLYGON ((%1$f 0, %2$f 0, %2$f 100, %1$f 100, %1$f 0))", x0, x0 + 100),
                   crs = nt1Crs)
  terra::values(v) <- data.frame(UID = UID, DisturbanceType = type, FootprintArea_Ha = 1,
                                 YearOnLandscape = on, YearOffOrChanged = 2025L,
                                 Version = "Current")
  v
}
nt1Run <- function(layers, framework = "ecccBoreal", year = 2024L, sources = registry("sources"),
                   ...) {
  x <- suppressMessages(runAdapters(layers, sources = sources))$features
  suppressMessages(buildInfluence(x, framework = framework, variant = "plan", year = year,
                                  sources = sources, ...))
}
nt1Km2 <- function(z) sum(z$area_m2) / 1e6
# Zone of a line of length L (km) under the uniform 500 m buffer.
nt1Line <- function(L) L + pi / 4
boreal <- c("ecccBoreal", "gnwtBoreal2019")

test_that("registries: ECCC vintage, the ILC supplement, and what both frameworks count", {
  s <- registry("sources")
  expect_identical(s[sourceKey %in% c("ecccHumanLines", "ecccHumanPolys")]$coverageEnd,
                   c(2020, 2020))
  si <- northernDisturbance:::sourceInventories(s)
  pick <- function(k) unlist(si[si$sourceKey == k, c("inventory", "coverageGroup")], use.names = FALSE)
  for (k in c("ilcLinesAfterECCC", "ilcAreasAfterECCC")) expect_identical(pick(k)[1], "ilcAfterECCC")
  # ECCC and the whole ILC are alternatives; ECCC and the supplement are not.
  expect_identical(pick("ecccHumanLines")[2], pick("ilcLines")[2])
  expect_false(pick("ecccHumanLines")[2] == pick("ilcLinesAfterECCC")[2])
  for (layer in c("Lines", "Areas")) {
    expect_identical(s[sourceKey == paste0("ilc", layer, "AfterECCC")]$url,
                     s[sourceKey == paste0("ilc", layer)]$url)
  }
  counts <- function(f) strsplit(frameworkMethod(f, "plan")$countsInventories, "|", fixed = TRUE)[[1]]
  for (f in boreal) {
    expect_true(all(c("ecccHuman2020", "ilcAfterECCC", "ilc", "ecccFireAnnual") %in% counts(f)),
                info = f)
  }
  # The owner has not said the method is verified.
  expect_false(frameworkMethod("gnwtBoreal2019", "plan")$methodVerified)
})

test_that("every live ECCC class has a type", {
  labels <- c("Airstrip", "Pipeline", "Powerline", "Railway", "Road", "Seismic", "Unknown",
              "Agriculture", "Cutblock", "Harvest", "Mine", "Oil/Gas", "Settlement", "Well site")
  type <- mapSourceTypes(labels, "eccc")
  expect_identical(type[match(c("Road", "Seismic", "Cutblock", "Well site", "Unknown"), labels)],
                   c("allSeasonRoad", "seismic", "forestry", "oilGas", "unknown"))
  expect_error(mapSourceTypes("Reservoir", "eccc"), "unmapped")
})

test_that("the supplement keeps Current records that start after ECCC's vintage, under its own source", {
  l <- nt1Ilc(c("a", "b", "c", "d", "e", "f", "g"), (0:6) * 1e4,
              c(2019L, 2020L, 2021L, 2024L, NA, -999L, 2021L),
              version = c(rep("Current", 6), "Historic"), off = c(rep(2025L, 6), 2023L))
  expect_message(out <- adaptILCAfterECCC(lines = l, areas = nt1IlcArea(c("x", "y"), c(0, 1e4), c(2005L, 2022L))),
                 "after 2020: 3 .*left out: 3 that start in 2020 or earlier, 2 with no start year, 1 retired")
  a <- out$features$attr
  expect_setequal(a$featureID, c("ilcLinesAfterECCC:c", "ilcLinesAfterECCC:d", "ilcAreasAfterECCC:y"))
  expect_identical(a$source, sub(":.*", "", a$featureID))
  expect_setequal(out$features$lines$featureID, a$featureID[a$source == "ilcLinesAfterECCC"])
  expect_identical(a$yearOn[a$sourceID == "c"], 2021L)
  expect_silent(validateFeatures(out$features))
  expect_identical(nrow(out$overrides), 0L)
  # None left is an empty result, not an error.
  none <- suppressMessages(adaptILCAfterECCC(lines = l[1:2]))
  expect_identical(nrow(none$features$attr), 0L)
})

test_that("the cut-off year is ECCC's coverageEnd in the sources registry", {
  l <- nt1Ilc(c("c", "d"), c(0, 1e4), c(2021L, 2024L))
  ids <- function(s) suppressMessages(adaptILCAfterECCC(lines = l, sources = s))$features$attr$sourceID
  end <- function(v) registry("sources", overrides = data.frame(
    sourceKey = c("ecccHumanLines", "ecccHumanPolys"), coverageEnd = v))
  expect_identical(ids(end(c(2020, 2020))), c("c", "d"))
  expect_identical(ids(end(c(2022, 2022))), "d")
  expect_error(ids(end(c(NA_real_, NA_real_))), "ecccHuman2020.*coverageEnd")
  expect_error(ids(end(c(2020, 2021))), "ecccHuman2020.*coverageEnd")
})

test_that("ECCC plus the supplement is the union, in both frameworks", {
  # The new road (500 to 1500 m) overlaps the ECCC road (0 to 1000 m); b is older.
  ly <- c(nt1Base(), ilcLinesAfterECCC = nt1Ilc(c("a", "b"), c(500, 9e4), c(2022L, 2018L)))
  for (f in boreal) {
    expect_equal(nt1Km2(nt1Run(ly, f)), nt1Line(1.5), tolerance = 1e-3, info = f)
    expect_equal(nt1Km2(nt1Run(ly, f, year = 2021L)), nt1Line(1), tolerance = 1e-3, info = f)
    # The two comparison cases.
    expect_equal(nt1Km2(nt1Run(ly[1:2], f)), nt1Line(1), tolerance = 1e-3, info = f)
    expect_equal(nt1Km2(nt1Run(list(ilcLines = ly[[3]]), f)), 2 * nt1Line(1), tolerance = 1e-3, info = f)
  }
  x <- suppressMessages(runAdapters(ly))$features
  expect_identical(table(x$attr$source)[["ilcLinesAfterECCC"]], 1L)
})

test_that("ECCC with the whole ILC stops, and so does the supplement without ECCC", {
  l <- nt1Ilc("a", 5e4, 2022L)
  for (f in boreal) {
    expect_error(nt1Run(list(ecccHumanLines = nt1Eccc(), ilcLines = l), f),
                 "holds inventories ecccHuman2020 and ilc", info = f)
    expect_error(nt1Run(list(ecccHumanLines = nt1Eccc(), ilcLines = l, ilcLinesAfterECCC = l), f),
                 "holds inventories ecccHuman2020 and ilc", info = f)
    expect_error(nt1Run(list(ilcLinesAfterECCC = l), f), "ilcAfterECCC.*ecccHuman2020", info = f)
    expect_error(nt1Run(list(ilcLines = l, ilcLinesAfterECCC = l), f),
                 "ilcAfterECCC.*ecccHuman2020", info = f)
  }
  # A selected key is no evidence that the layer was loaded.
  expect_error(nt1Run(list(ilcLinesAfterECCC = l), "ecccBoreal",
                      selectedSources = c("ecccHumanLines", "ecccHumanPolys", "ilcLinesAfterECCC")),
               "no counted feature of ecccHumanLines, ecccHumanPolys.*not loaded")
  expect_false("selectedSources" %in% names(formals(checkInventories)))
  # Bathurst does not count the supplement, so it needs no ECCC there.
  expect_equal(nrow(nt1Run(list(ilcLinesAfterECCC = l), "bathurstCLDF")), 0)
})

test_that("ILC trails and cutlines do not count in the boreal frameworks; unknown does", {
  cut <- nt1Ilc(c("a", "b", "c"), (0:2) * 1e4, NA, c("Cutline", "Trail", "Unknown"))
  for (f in boreal) {
    z <- nt1Run(list(ilcLines = cut), f)
    expect_identical(z$type, "unknown", info = f)
    r <- resolveZoiRules(f, "plan")
    expect_identical(r[type %in% c("ilcCodeSL", "trail")]$countsStatus, c("none", "none"), info = f)
    expect_identical(sum(r$countsStatus == "none"), 2L, info = f)
  }
})

test_that("the supplement needs counted features from each source of its base", {
  l <- nt1Ilc("a", 5e4, 2022L)
  all <- c(nt1Base(), ilcLinesAfterECCC = l)
  for (f in boreal) {
    expect_no_error(nt1Run(all, f))
    expect_error(nt1Run(all[-1], f), "no counted feature of ecccHumanLines\\. .*not loaded", info = f)
    expect_error(nt1Run(all[-2], f), "no counted feature of ecccHumanPolys\\. .*not loaded", info = f)
    # Loaded, but the framework does not count it.
    fw <- registry("frameworks", overrides = data.frame(
      framework = f, variant = "plan", countsInventories = "ilcAfterECCC|ecccFireAnnual"))
    expect_error(nt1Run(all, f, frameworks = fw), "no counted feature of ecccHumanLines, ecccHumanPolys",
                 info = f)
  }
  # ECCC alone has no such need.
  expect_no_error(nt1Run(all[1]))
})

test_that("a registry override cannot pull the shipped human inventories apart", {
  ov <- function(...) registry("sources", overrides = data.frame(...))
  # Back to the old group names, for each inventory in turn and for the pair of one.
  expect_error(ov(sourceKey = "cldfFootprint", coverageGroup = "bathurstNT"), "cldfFootprint = cldf2019 / bathurstNT")
  expect_error(ov(sourceKey = c("ilcLines", "ilcAreas"), coverageGroup = "bathurstNT"), "ilcLines = ilc / bathurstNT")
  expect_error(ov(sourceKey = c("ecccHumanLines", "ecccHumanPolys"), coverageGroup = "ecccHuman"),
               "ecccHumanLines = ecccHuman2020 / ecccHuman")
  # One new name for all of them separates nothing.
  human <- c("cldfFootprint", "ilcLines", "ilcAreas", "ecccHumanLines", "ecccHumanPolys")
  expect_no_error(ov(sourceKey = human, coverageGroup = "mine"))
  # The supplement cannot pass for the whole ILC, nor any source for another inventory.
  expect_error(ov(sourceKey = c("ilcLinesAfterECCC", "ilcAreasAfterECCC"), inventory = "ilc",
                  coverageGroup = "humanNT"), "ilcLinesAfterECCC = ilc / humanNT")
  expect_error(ov(sourceKey = c("ecccHumanLines", "ecccHumanPolys"), inventory = "other"), "ecccHumanLines = other")
  # A hand-built registry is checked where it is used, too.
  s <- registry("sources")
  s[sourceKey %in% c("ilcLines", "ilcAreas"), coverageGroup := "bathurstNT"]
  x <- suppressMessages(runAdapters(nt1Base()))$features
  expect_error(checkInventories(x, "ecccBoreal", "plan", sources = s), "ilcLines = ilc / bathurstNT")
})

test_that("adaptECCC: the human layers must be of the registered year", {
  old <- nt1Eccc(c(0, 5000))
  old$HDYR <- c("2020", "2015")
  expect_error(adaptECCC(lines = old), "HDYR.*2020.*ecccHumanLines:2 = 2015")
  p <- nt1EcccArea()
  for (bad in c("2025", "", NA)) {
    p$HDYR <- bad
    expect_error(adaptECCC(polys = p), "HDYR.*ecccHumanPolys:1", info = bad)
  }
  p$HDYR <- NULL
  expect_error(adaptECCC(polys = p), "missing fields: HDYR")
  # The registry says which year: an override for a newer copy accepts it.
  p$HDYR <- "2025"
  s <- registry("sources", overrides = data.frame(
    sourceKey = c("ecccHumanLines", "ecccHumanPolys"), coverageEnd = 2025))
  expect_identical(adaptECCC(polys = p, sources = s)$features$attr$yearOn, 2015L)
  s[sourceKey == "ecccHumanPolys", coverageEnd := NA_real_]
  expect_error(adaptECCC(polys = p, sources = s), "ecccHumanPolys has no coverageEnd")
})

test_that("coverage years of any source must be plausible", {
  for (v in c(-1, 1850, 9999)) {
    expect_error(registry("sources", overrides = data.frame(
      sourceKey = c("ecccHumanLines", "ecccHumanPolys"), coverageEnd = v)), "coverageEnd.*ecccHumanLines")
    expect_error(registry("sources", overrides = data.frame(
      sourceKey = "ilcLines", coverageStart = v)), "coverageStart.*ilcLines")
  }
})

test_that("the supplement's adapter says once what it left out, and not that it counts", {
  l <- nt1Ilc(c("a", "b", "c"), (0:2) * 1e4, c(2022L, NA, 2021L),
              version = c("Current", "Current", "Historic"), off = c(2025L, 2025L, 2023L))
  said <- testthat::capture_messages(adaptILCAfterECCC(lines = l))
  expect_length(said, 1L)
  expect_match(said, "1 kept; left out: 0 .*1 with no start year, 1 retired")
  # The whole ILC still says how it counts them.
  expect_length(testthat::capture_messages(adaptILC(lines = l)), 2L)
})
