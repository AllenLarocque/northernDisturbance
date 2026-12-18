# accountedArea() and observedRates(): observed rates in the generator's units (Task 29).
# Hand-built fixtures in ESRI:102002; no network, no generator module.
orCrs <- "ESRI:102002"
# Study area: 100 km x 100 km, the square 0..1e5 m (10 000 km2).
orArea <- function() {
  terra::vect("POLYGON ((0 0, 100000 0, 100000 100000, 0 100000, 0 0))", crs = orCrs)
}
# A 1 km x 1 km square (1 km2) whose lower-left corner is (x0, y0).
orSq <- function(x0, y0 = 20000, s = 1000) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x0 + s, y0, x0 + s, y0 + s,
          x0, y0 + s, x0, y0)
}
orVec <- function(x0, y0 = rep(20000, length(x0)), id = paste0("m", seq_along(x0))) {
  v <- terra::vect(vapply(seq_along(x0), function(i) orSq(x0[i], y0[i]), ""), crs = orCrs)
  v$featureID <- id
  v
}
# Mines of one type in the polygon set, one per element of x0.
orMines <- function(x0, yearOn, basis = "onset", yearOff = NA_integer_, origin = "observed",
                    type = "mineActive", status = "active", y0 = 20000, x = newFeatures(),
                    id = paste0("m", seq_along(x0))) {
  n <- length(x0)
  attr <- data.frame(featureID = id, type = type, status = status,
                     yearOn = rep(as.integer(yearOn), length.out = n),
                     yearOff = rep(as.integer(yearOff), length.out = n),
                     origin = origin, source = NA_character_,
                     yearBasis = rep(as.character(basis), length.out = n),
                     stringsAsFactors = FALSE)
  addFeatures(x, attr, orVec(x0, rep(y0, length.out = n), id))
}
orRates <- function(x, ..., years = c(2009, 2019)) {
  observedRates(x, orArea(), years, maps = registry("generatorMaps"),
                types = registry("disturbanceTypes"), ...)
}

# Hand computation (r = 500 m, a 1000 m square). A buffered square has area
# s^2 + 4 s r + pi r^2 = 1e6 + 2e6 + 785 398 = 3 785 398 m2 (terra rounds each
# corner with 10 segments per quarter, so the polygon is 0.3 % smaller).
orBuf <- 1e6 + 4 * 1000 * 500 + pi * 500^2
# Two squares 1500 m apart (a 500 m gap) have buffers that overlap in the gap
# strip (500 x 1000 = 5e5 m2) plus two corner lenses of radius 500, centres 500
# apart: 2 r^2 acos(d / 2r) - (d / 2) sqrt(4 r^2 - d^2) = 307 092 m2.
orOverlap <- 5e5 + (2 * 500^2 * acos(0.5) - 250 * sqrt(4 * 500^2 - 500^2))

test_that("footprint accounting is the sum of raw areas, not clipped", {
  v <- orVec(c(20000, 40000))
  a <- accountedArea(v, orArea(), "footprint")
  expect_identical(names(a), c("accountedKm2", "unionKm2"))
  expect_equal(a$accountedKm2, 2)
  expect_equal(a$unionKm2, 2)
  # A mine centred on the boundary x = 0: its full 1 km2 counts, but the union
  # is clipped to the study area (half of it).
  e <- accountedArea(orVec(-500, 50000), orArea(), "footprint")
  expect_equal(e$accountedKm2, 1)
  expect_equal(e$unionKm2, 0.5)
  # Two overlapping footprints: summed twice, once in the union.
  o <- accountedArea(orVec(c(20000, 20500)), orArea(), "footprint")
  expect_equal(o$accountedKm2, 2)
  expect_equal(o$unionKm2, 1.5)
})

test_that("buffered accounting sums per-feature clipped buffers; overlaps count twice", {
  # B and C of the fixture; the older mine A (x0 = 20000, whose buffer overlaps
  # B's) is not passed and so is never subtracted.
  v <- orVec(c(21500, 23000), id = c("B", "C"))
  a <- accountedArea(v, orArea(), "buffered", 500)
  # accountedKm2: the two buffers, each counted whole (hand value 2 x 3.785398 km2).
  expect_equal(a$accountedKm2, 2 * orBuf / 1e6, tolerance = 0.01)
  expect_equal(a$unionKm2, (2 * orBuf - orOverlap) / 1e6, tolerance = 0.01)
  # The sum is the sum of the singles (nothing shared between features) and
  # exceeds the union by exactly the overlap.
  b <- accountedArea(v[1], orArea(), "buffered", 500)$accountedKm2
  cc <- accountedArea(v[2], orArea(), "buffered", 500)$accountedKm2
  expect_equal(a$accountedKm2, b + cc)
  expect_equal(a$accountedKm2 - a$unionKm2, orOverlap / 1e6, tolerance = 0.02)
  expect_gt(a$accountedKm2, a$unionKm2)
  # With the older mine passed too, the sum rises by its buffer: older features
  # are not subtracted, only counted if given.
  withA <- accountedArea(orVec(c(20000, 21500, 23000)), orArea(), "buffered", 500)
  expect_equal(withA$accountedKm2, a$accountedKm2 + orBuf / 1e6, tolerance = 0.01)
})

test_that("a buffered feature on the study-area boundary is clipped", {
  # Centred on x = 0: the buffer is symmetric about the boundary, so the clipped
  # area is exactly half of the same mine's buffer in the interior.
  inside <- accountedArea(orVec(40000), orArea(), "buffered", 500)$accountedKm2
  edge <- accountedArea(orVec(-500, 20000), orArea(), "buffered", 500)
  expect_equal(inside, orBuf / 1e6, tolerance = 0.01)
  expect_equal(edge$accountedKm2, inside / 2, tolerance = 1e-6)
  expect_equal(edge$unionKm2, inside / 2, tolerance = 1e-6)
  # A feature wholly outside adds nothing.
  expect_equal(accountedArea(orVec(-50000), orArea(), "buffered")$accountedKm2, 0)
})

test_that("by splits the result; seismic and bad arguments stop", {
  v <- orVec(c(21500, 23000, 60000), id = c("B", "C", "D"))
  v$dataName <- c("mining", "mining", "roads")
  a <- accountedArea(v, orArea(), "footprint", by = "dataName")
  expect_identical(names(a), c("dataName", "accountedKm2", "unionKm2"))
  expect_equal(a$accountedKm2[a$dataName == "mining"], 2)
  expect_equal(a$accountedKm2[a$dataName == "roads"], 1)
  v$dataName[3] <- "seismic"
  expect_error(accountedArea(v, orArea(), "footprint"), "seismic")
  expect_error(accountedArea(orVec(1000), orArea(), "buffered", by = "nope"), "by")
  expect_error(accountedArea(orVec(1000), orArea(), "buffered", bufferM = -1), "bufferM")
  expect_error(accountedArea(orVec(1000), orArea(), "other"), "accounting")
  lines <- terra::vect("LINESTRING (1000 1000, 2000 1000)", crs = orCrs)
  expect_error(accountedArea(lines, orArea(), "footprint"), "polygon")
  expect_gt(accountedArea(lines, orArea(), "buffered")$accountedKm2, 0)
})

test_that("footprint rate: two 1 km2 mines in (2009, 2019] give 0.002 % per year", {
  x <- orMines(c(20000, 40000), c(2010, 2015))
  r <- orRates(x)
  expect_identical(names(r), c("dataName", "dataClass", "accounting", "disturbanceRate",
                               "addedKm2PerYear", "nNewSites", "meanSiteKm2",
                               "missingYearShare", "departedKm2", "note"))
  m <- r[r$dataName == "mining" & r$dataClass == "mining", ]
  expect_equal(nrow(m), 1L)
  # 2 km2 / 10 000 km2 / 10 years * 100 = 0.002
  expect_equal(m$disturbanceRate, 0.002)
  expect_equal(m$addedKm2PerYear, 0.2)
  expect_identical(m$nNewSites, 2L)
  expect_equal(m$meanSiteKm2, 1)
  expect_equal(m$missingYearShare, 0)
  expect_equal(m$departedKm2, 0)
  expect_identical(m$accounting, "footprint")
  # A mine outside the period is not an onset (2005 before, 2025 after).
  y <- orMines(c(20000, 40000, 60000, 70000), c(2010, 2015, 2005, 2025))
  expect_equal(orRates(y)$disturbanceRate[1], 0.002)
  # (years[1], years[2]]: 2009 is out, 2019 is in.
  z <- orMines(c(20000, 40000), c(2009, 2019))
  expect_equal(orRates(z)$nNewSites[1], 1L)
})

test_that("buffered rate uses the clipped per-feature buffers, the boundary mine included", {
  x <- orMines(c(21500, 23000, -500), c(2010, 2015, 2012), y0 = c(20000, 20000, 50000))
  r <- orRates(x, accounting = "buffered", bufferM = 500)
  # Hand value: two whole buffers plus the half buffer of the boundary mine.
  km2 <- (2 * orBuf + orBuf / 2) / 1e6
  expect_equal(r$addedKm2PerYear[1] * 10, km2, tolerance = 0.01)
  expect_equal(r$disturbanceRate[1], km2 / 1e4 / 10 * 100, tolerance = 0.01)
  expect_match(r$note[1], "unionKm2=")
  # The footprint of the boundary mine is its full area (not clipped).
  f <- orRates(x)
  expect_equal(f$addedKm2PerYear[1] * 10, 3)
})

test_that("a removal in the period is reported as departed, and does not change the rate", {
  x <- orMines(c(20000, 40000), c(2010, 2015), yearOff = c(2012L, NA))
  r <- orRates(x)
  expect_equal(r$disturbanceRate[1], 0.002)
  expect_equal(r$departedKm2[1], 1)
  # A removed transition counts the same way.
  y <- setStatus(orMines(c(20000, 40000), c(2010, 2015)), "m1", "removed", 2012L, source = "test")
  expect_equal(orRates(y)$departedKm2[1], 1)
  expect_equal(orRates(y)$disturbanceRate[1], 0.002)
  # A removal outside the period is not departed in it.
  z <- orMines(c(20000, 40000), c(2010, 2015), yearOff = c(2025L, NA))
  expect_equal(orRates(z)$departedKm2[1], 0)
})

test_that("features without a usable entry year are excluded, counted and bounded", {
  x <- orMines(c(20000, 40000, 60000), c(2010, 2015, NA), basis = c("onset", "onset", NA))
  expect_error(orRates(x), "missing")
  expect_error(orRates(x), "1/3|0\\.333")
  r <- orRates(x, maxMissingShare = 0.5)
  expect_equal(r$missingYearShare[1], 1 / 3)
  expect_equal(r$nNewSites[1], 2L)
  expect_equal(r$disturbanceRate[1], 0.002)
  expect_match(r$note[1], "NA=1")
  # A detection fallback date is excluded and counted under detection.
  d <- orMines(c(20000, 40000, 60000), c(2010, 2015, 2012),
               basis = c("onset", "onset", "detection"))
  expect_error(orRates(d), "missing")
  rd <- orRates(d, maxMissingShare = 0.5)
  expect_equal(rd$nNewSites[1], 2L)
  expect_equal(rd$missingYearShare[1], 1 / 3)
  expect_match(rd$note[1], "detection=1")
  expect_equal(rd$disturbanceRate[1], 0.002)
  # Vintage likewise; a detection date outside the period is not in the share.
  v <- orMines(c(20000, 40000, 60000), c(2010, 2015, 1990),
               basis = c("onset", "onset", "detection"))
  expect_equal(orRates(v)$missingYearShare[1], 0)
  expect_equal(orRates(orMines(c(20000, 60000), c(2010, 2012), basis = c("onset", "vintage")),
                       maxMissingShare = 0.5)$note[1] |> grepl("vintage=1", x = _), TRUE)
})

test_that("simulated and scenario features count whatever their yearBasis", {
  x <- orMines(c(20000, 40000), c(2010, 2015), basis = NA, origin = c("simulated", "scenario"))
  r <- orRates(x)
  expect_equal(r$disturbanceRate[1], 0.002)
  expect_equal(r$missingYearShare[1], 0)
  # A proposed feature that never entered is neither an onset nor missing.
  p <- orMines(c(20000, 40000), c(2010, NA), status = c("active", "proposed"),
               basis = c("onset", NA))
  rp <- orRates(p)
  expect_equal(rp$nNewSites[1], 1L)
  expect_equal(rp$missingYearShare[1], 0)
})

test_that("connecting classes (roads) have no rate; counts are still reported", {
  x <- orMines(c(20000, 40000), c(2010, 2015))
  road <- data.frame(featureID = "r1", type = "allSeasonRoad", status = "active",
                     yearOn = 2012L, yearOff = NA_integer_, origin = "observed",
                     source = NA_character_, yearBasis = "onset", stringsAsFactors = FALSE)
  g <- terra::vect("LINESTRING (1000 1000, 5000 1000)", crs = orCrs)
  g$featureID <- "r1"
  x <- addFeatures(x, road, g)
  r <- orRates(x)
  rr <- r[r$dataName == "roads" & r$dataClass == "roads", ]
  expect_equal(nrow(rr), 1L)
  expect_true(is.na(rr$disturbanceRate))
  expect_true(is.na(rr$addedKm2PerYear))
  expect_identical(rr$nNewSites, 1L)
  expect_equal(r$disturbanceRate[r$dataName == "mining"], 0.002)
})

test_that("observedRates validates its arguments", {
  x <- orMines(20000, 2010)
  expect_error(orRates(x, years = c(2019, 2009)), "years")
  expect_error(orRates(x, years = 2019), "years")
  expect_error(orRates(x, maxMissingShare = 2), "maxMissingShare")
  expect_error(orRates(x, accounting = "net"), "accounting")
  expect_error(observedRates(x, orArea(), c(2009, 2019), types = registry("disturbanceTypes")),
               "maps")
  expect_error(observedRates(x, orArea(), c(2009, 2019), maps = registry("generatorMaps")),
               "types")
  seis <- data.table::rbindlist(list(registry("generatorMaps"),
    data.table::data.table(type = "seismicLine", geometry = "lines", dataName = "seismic",
                           dataClass = "seismic", simulatable = FALSE, source = NA_character_,
                           evidence = "test")), fill = TRUE)
  expect_error(observedRates(x, orArea(), c(2009, 2019), maps = seis,
                             types = registry("disturbanceTypes")), "seismic")
})

test_that("a repeated featureID: footprint sums raw rows, buffered dissolves within the feature", {
  # Two 1 km2 rows of one feature, offset 500 m, sharing 0.5 km2.
  v <- orVec(c(20000, 20500), id = c("F", "F"))
  f <- accountedArea(v, orArea(), "footprint")
  expect_equal(f$accountedKm2, 2)
  expect_equal(f$unionKm2, 1.5)
  # Buffered: the feature is dissolved, so one buffer of the 1500 x 1000 m
  # rectangle: 1.5e6 + 2 (1500 + 1000) 500 + pi 500^2 = 4 785 398 m2.
  b <- accountedArea(v, orArea(), "buffered", 500)
  expect_equal(b$accountedKm2, (1.5e6 + 2 * 2500 * 500 + pi * 500^2) / 1e6, tolerance = 0.01)
  expect_equal(b$unionKm2, b$accountedKm2)
})

test_that("a planned site cancelled before activation is not a candidate or a departure", {
  x <- orMines(20000, 2010)
  p <- data.frame(featureID = "p1", type = "mineActive", status = "authorized",
                  yearOn = NA_integer_, yearOff = NA_integer_, origin = "observed",
                  source = NA_character_, yearBasis = NA_character_, stringsAsFactors = FALSE)
  x <- addFeatures(x, p, orVec(60000, id = "p1"))
  x <- setStatus(x, "p1", "removed", 2012L, source = "test")
  r <- orRates(x)
  expect_equal(r$missingYearShare[1], 0)
  expect_equal(r$departedKm2[1], 0)
  expect_identical(r$nNewSites[1], 1L)
  # An observed, undated site with a real removal keeps its treatment: it is a
  # missing-year candidate and its footprint departed.
  y <- orMines(c(20000, 60000), c(2010, NA), basis = c("onset", NA), yearOff = c(NA, 2012L))
  expect_error(orRates(y), "missing")
  ry <- orRates(y, maxMissingShare = 0.5)
  expect_equal(ry$missingYearShare[1], 0.5)
  expect_equal(ry$departedKm2[1], 1)
})
