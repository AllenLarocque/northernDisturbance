# Fire held at one year, prepared once (prepareFire()) and used in every report
# year: same numbers as dissolving it each year, and a stop when the fire is not
# the one prepared. Small fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}

# Fires: two that overlap, a self-crossing one (invalid), one 130 km wide (over
# several tiles), one of 1984 (in the 41-year window of 2024, not the 40-year
# one) and one of 1970 (in none). Human: a road of 2000, a road of 2022 that
# crosses fire, and a mine.
heldFx <- function(fires = 1:6) {
  g <- terra::vect(c(
    rect(5000, 4000, 7000, 6000), rect(6000, 5000, 9000, 9000),
    "POLYGON ((20000 0, 24000 4000, 24000 0, 20000 4000, 20000 0))",
    rect(-60000, 30000, 70000, 33000), rect(0, 12000, 3000, 15000),
    rect(30000, 0, 40000, 10000)), crs = crs)
  g$featureID <- paste0("f", 1:6)
  a <- data.frame(featureID = g$featureID, type = "fire", status = "active",
                  yearOn = c(1990L, 2010L, 2015L, 2024L, 1984L, 1970L),
                  origin = "observed", source = "ecccFireHistory")
  x <- addFeatures(newFeatures(), a[fires, ], g[fires])
  h <- terra::vect(c("LINESTRING (4000 5000, 5000 5000)",
                     "LINESTRING (-50000 31000, 60000 31500, 22000 1000)"), crs = crs)
  h$featureID <- c("h1", "h2")
  x <- addFeatures(x, data.frame(featureID = h$featureID, type = "allSeasonRoad",
                                 status = "active", widthM = 0, yearOn = c(2000L, 2030L),
                                 origin = "observed", source = "ecccHumanLines"), h)
  m <- terra::vect(rect(8000, 8000, 10000, 10000), crs = crs)
  m$featureID <- "h3"
  addFeatures(x, data.frame(featureID = "h3", type = "mineActive", status = "active",
                            yearOn = 2001L, origin = "observed",
                            source = "ecccHumanPolys"), m)
}
heldUnits <- function() { # the second lies in the first, as regions do in NT1
  u <- terra::vect(c(rect(-70000, -10000, 80000, 40000), rect(5500, 0, 30000, 31200),
                     rect(1e6, 1e6, 1.1e6, 1.1e6)), crs = crs)
  u$unit <- c("all", "part", "empty")
  u
}
# The inventories gnwtBoreal2019 counts, set here so the test does not depend on
# the shipped row.
heldFrameworks <- function() {
  f <- data.table::copy(registry("frameworks"))
  f[framework == "gnwtBoreal2019", countsInventories := "ecccHuman2020|ecccFireAnnual"]
  f
}
zonesAt <- function(x, year, framework = "ecccBoreal", ...) {
  suppressMessages(buildInfluence(x, framework = framework, variant = "plan", year = year,
                                  fireYear = 2024L, sources = fireTestSources(),
                                  frameworks = heldFrameworks(), ...))
}
prepared <- function(x, framework = "ecccBoreal", ...) {
  suppressMessages(prepareFire(x, framework = framework, variant = "plan", year = 2024L,
                               fireYear = 2024L, sources = fireTestSources(),
                               frameworks = heldFrameworks(), ...))
}
metricsOf <- function(z, year, framework = "ecccBoreal", ...) {
  unitMetrics(z, heldUnits(), framework, "plan", year, "t", ...)
}

test_that("prepared fire gives the same zones and percentages in every year", {
  x <- heldFx()
  for (fw in c("ecccBoreal", "gnwtBoreal2019")) {
    f <- prepared(x, fw)
    before <- NULL
    for (yr in c(2024L, 2035L)) {
      z0 <- zonesAt(x, yr, fw)
      z1 <- zonesAt(x, yr, fw, fire = f)
      expect_equal(terra::values(z1), terra::values(z0), info = paste(fw, yr))
      expect_equal(terra::expanse(z1, transform = FALSE), terra::expanse(z0, transform = FALSE))
      m0 <- metricsOf(z0, yr, fw)
      m1 <- metricsOf(z1, yr, fw, fire = f)
      expect_identical(m1[, -"value"], m0[, -"value"])
      expect_lt(max(abs(m1$value - m0$value)), 1e-9)
      expect_gt(min(m0$value[m0$unit == "part"]), 0)
      # The human side does change from year to year.
      if (!is.null(before)) expect_gt(m0$value[1], before)
      before <- m0$value[1]
    }
  }
})

test_that("the fire is repaired when it is prepared, not again each year", {
  x <- heldFx()
  expect_message(f <- prepareFire(x, framework = "ecccBoreal", variant = "plan",
                                  year = 2024L, sources = fireTestSources()),
                 "repaired 1 invalid polygon.*f3")
  expect_no_message(buildInfluence(x, framework = "ecccBoreal", variant = "plan",
                                   year = 2035L, fireYear = 2024L,
                                   sources = fireTestSources(), fire = f))
})

test_that("a fire that is not the one prepared stops, naming the fires", {
  f <- prepared(heldFx())
  expect_error(zonesAt(heldFx(c(1, 3:6)), 2024L, fire = f), "not the fire.*prepared.*f2")
  expect_error(zonesAt(heldFx(), 2024L, fire = list()), "prepareFire")
})

# Two fires with the same ID, area, perimeter and centre: 40 x 20 m and
# 20 x 40 m. `unitEast` touches the first only, 10 x 20 m of it.
flat <- rect(0, 0, 40, 20)
tall <- rect(10, -10, 30, 30)
oneFire <- function(wkt, yearOn = 2000L) {
  g <- terra::vect(wkt, crs = crs)
  g$featureID <- "f1"
  addFeatures(newFeatures(), data.frame(featureID = "f1", type = "fire", status = "active",
                                        yearOn = yearOn, origin = "observed",
                                        source = "ecccFireHistory"), g)
}
unitEast <- function() {
  u <- terra::vect(rect(30, 0, 50, 20), crs = crs)
  u$unit <- "east"
  u
}

test_that("another shape with the same area, perimeter and centre is another fire", {
  f <- prepared(oneFire(flat))
  expect_error(zonesAt(oneFire(tall), 2024L, fire = f), "not the fire.*prepared.*f1")
  # A single vertex moved by a millimetre, too.
  expect_error(zonesAt(oneFire(rect(0, 0, 40, 20.001)), 2024L, fire = f), "f1")
})

test_that("unitMetrics compares the shape of the fire in the zones, not its area", {
  f <- prepared(oneFire(flat))
  pct <- function(z, ...) {
    m <- unitMetrics(z, unitEast(), "ecccBoreal", "plan", 2024L, "t", ...)
    m$value[m$metric == "fireDisturbedPct"]
  }
  expect_equal(pct(zonesAt(oneFire(flat), 2024L)), 50)
  expect_equal(pct(zonesAt(oneFire(flat), 2024L, fire = f), fire = f), 50)
  expect_equal(pct(zonesAt(oneFire(tall), 2024L)), 0)
  expect_error(pct(zonesAt(oneFire(tall), 2024L), fire = f), "fire of the zones")
  expect_error(pct(zonesAt(oneFire(tall), 2024L, fire = prepared(oneFire(tall))), fire = f),
               "fire of the zones")
})

test_that("a prepared fire is for its framework, variant, fire year and window", {
  # A fire of 2000 counts in all of these calls, with the same shape.
  x <- oneFire(flat)
  f <- prepared(x)
  expect_identical(f$context, list(framework = "ecccBoreal", variant = "plan",
                                   fireYear = 2024L, windowYears = 40L))
  expect_error(zonesAt(x, 2024L, "gnwtBoreal2019", fire = f),
               "prepared for framework ecccBoreal, not gnwtBoreal2019")
  expect_error(suppressMessages(buildInfluence(
    x, framework = "ecccBoreal", variant = "plan", year = 2023L,
    sources = fireTestSources(), fire = f)), "prepared for fireYear 2024, not 2023")
  fw <- heldFrameworks()
  fw[framework == "ecccBoreal", fireTreatment := "merged:30"]
  expect_error(suppressMessages(buildInfluence(
    x, framework = "ecccBoreal", variant = "plan", year = 2024L, fireYear = 2024L,
    sources = fireTestSources(), frameworks = fw, fire = f)),
    "prepared for windowYears 40, not 30")
  z <- zonesAt(x, 2024L, fire = f)
  expect_error(unitMetrics(z, unitEast(), "gnwtBoreal2019", "plan", 2024L, "t", fire = f),
               "prepared for framework ecccBoreal")
  # The report year is free.
  expect_equal(nrow(zonesAt(x, 2060L, fire = f)), 1L)
})

test_that("the object holds one copy of the fire: its tiles, with digests", {
  f <- prepared(heldFx())
  expect_identical(names(f), c("tiles", "fires", "zones", "context", "unitAreas"))
  expect_s4_class(f$tiles, "PackedSpatVector")
  expect_identical(names(f$fires), c("featureID", "type", "distM", "priority", "quadsegs",
                                     "shape"))
  expect_identical(names(f$zones), c("type", "shape"))
  expect_null(f$unitAreas)
})

test_that("the fire in each unit is measured once when units are given", {
  x <- heldFx()
  f <- prepared(x, units = heldUnits())
  z <- zonesAt(x, 2035L, fire = f)
  want <- metricsOf(zonesAt(x, 2035L), 2035L)$value
  expect_lt(max(abs(metricsOf(z, 2035L, fire = f)$value - want)), 1e-9)
  # It is read from the object: a changed value shows.
  g <- f
  g$unitAreas$m2 <- 0
  m <- metricsOf(z, 2035L, fire = g)
  expect_true(all(m$value[m$metric == "fireDisturbedPct"] == 0))
  # In another order it still fits; a unit of another shape is measured anew.
  u <- heldUnits()[3:1]
  swapped <- unitMetrics(z, u, "ecccBoreal", "plan", 2035L, "t", fire = f)
  expect_lt(max(abs(swapped$value[swapped$unit == "part"] - want[4:6])), 1e-9)
  u <- unitEast()
  expect_identical(unitMetrics(z, u, "ecccBoreal", "plan", 2035L, "t", fire = f)$value,
                   unitMetrics(z, u, "ecccBoreal", "plan", 2035L, "t", fire = prepared(x))$value)
  expect_error(prepared(x, units = "a"), "units")
})

test_that("zones or units that only touch the fire give no warning", {
  # The mine's 500 m zone ends at x 1500, where the fire begins.
  x <- oneFire(rect(1500, 0, 2500, 1000))
  m <- terra::vect(rect(0, 0, 1000, 1000), crs = crs)
  m$featureID <- "h1"
  x <- addFeatures(x, data.frame(featureID = "h1", type = "mineActive", status = "active",
                                 yearOn = 2001L, origin = "observed",
                                 source = "ecccHumanPolys"), m)
  f <- prepared(x)
  z <- zonesAt(x, 2024L, fire = f)
  u <- terra::vect(c(rect(0, 0, 2500, 1000), rect(2500, 0, 3500, 1000)), crs = crs)
  u$unit <- c("all", "beside")
  expect_no_warning(m <- unitMetrics(z, u, "ecccBoreal", "plan", 2024L, "t", fire = f))
  expect_equal(m$value, c(60, 40, 100, 0, 0, 0))
  expect_no_warning(m <- unitMetrics(zonesAt(x, 2024L), u[2], "ecccBoreal", "plan", 2024L, "t"))
  expect_equal(m$value, c(0, 0, 0))
})

test_that("prepared fire is for frameworks that unite fire with the rest", {
  expect_error(prepareFire(heldFx(), framework = "bathurstCLDF", variant = "plan",
                           year = 2024L, sources = fireTestSources()), "unionFire")
  f <- prepared(heldFx())
  expect_error(buildInfluence(newFeatures(), framework = "bathurstCLDF", variant = "plan",
                              year = 2024L, fire = f), "unionFire")
  expect_error(metricsOf(zonesAt(newFeatures(), 2024L), 2024L, "bathurstCLDF", fire = f),
               "percentDisturbed")
})

test_that("unitMetrics stops when the zones hold another fire than the prepared one", {
  f <- prepared(heldFx())
  expect_error(metricsOf(zonesAt(heldFx(c(1, 3)), 2024L), 2024L, fire = f),
               "fire of the zones")
  expect_error(metricsOf(zonesAt(heldFx(6), 2024L), 2024L, fire = f), "fire of the zones")
  expect_error(metricsOf(zonesAt(heldFx(), 2024L), 2024L, fire = "x"), "prepareFire")
})

test_that("prepared fire survives saving, so runs can share it", {
  x <- heldFx()
  f <- prepared(x)
  file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(f, file)
  g <- readRDS(file)
  expect_identical(metricsOf(zonesAt(x, 2035L, fire = g), 2035L, fire = g)$value,
                   metricsOf(zonesAt(x, 2035L, fire = f), 2035L, fire = f)$value)
})

test_that("the zones work without the prepared object too", {
  # The fire row is the tiles in one shape, whose parts touch.
  x <- heldFx()
  z <- zonesAt(x, 2035L, fire = prepared(x))
  expect_equal(metricsOf(z, 2035L)$value, metricsOf(zonesAt(x, 2035L), 2035L)$value)
})

test_that("no fire in the window, and fire alone", {
  x <- heldFx(6)
  f <- prepared(x)
  m <- metricsOf(zonesAt(x, 2024L, fire = f), 2024L, fire = f)
  expect_identical(m$value, metricsOf(zonesAt(x, 2024L), 2024L)$value)
  expect_true(all(m$value[m$metric == "fireDisturbedPct"] == 0))
  x <- queryFeatures(heldFx(), type = "fire")
  f <- prepared(x)
  m <- metricsOf(zonesAt(x, 2024L, fire = f), 2024L, fire = f)
  expect_equal(m$value, metricsOf(zonesAt(x, 2024L), 2024L)$value)
  expect_true(all(m$value[m$metric == "humanDisturbedPct"] == 0))
})

test_that("the tiles hold the whole fire, whatever their size", {
  f <- prepared(heldFx())
  expect_s3_class(f, "preparedFire")
  expect_gt(nrow(terra::unwrap(f$tiles)), 3L)
  z <- zonesAt(queryFeatures(heldFx(), type = "fire"), 2024L)
  for (km in c(7, 50, 1000)) {
    t <- cutIntoTiles(z, km * 1000)
    expect_equal(sum(terra::expanse(t, transform = FALSE)), z$area_m2, tolerance = 1e-12)
  }
})
