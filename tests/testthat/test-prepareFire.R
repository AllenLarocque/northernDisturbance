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
  # The 41-year window of the other framework holds one more fire.
  expect_error(zonesAt(heldFx(), 2024L, "gnwtBoreal2019", fire = f), "f5")
  # Same ID, other shape.
  x <- heldFx()
  p <- x$polygons
  i <- which(p$featureID == "f1")
  moved <- terra::shift(p[i], dx = 10)
  x$polygons <- rbind(p[-i], moved)
  expect_error(zonesAt(x, 2024L, fire = f), "f1")
  # Another fire year.
  expect_error(suppressMessages(buildInfluence(
    heldFx(), framework = "ecccBoreal", variant = "plan", year = 2023L,
    sources = fireTestSources(), fire = f)), "f4")
  expect_error(zonesAt(heldFx(), 2024L, fire = list()), "prepareFire")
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
  z <- terra::unwrap(f$zones)
  for (km in c(7, 50, 1000)) {
    t <- cutIntoTiles(z, km * 1000)
    expect_equal(sum(terra::expanse(t, transform = FALSE)), z$area_m2, tolerance = 1e-12)
  }
})
