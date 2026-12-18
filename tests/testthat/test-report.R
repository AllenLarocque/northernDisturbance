# Small in-memory fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
# Units: A is x 0..100 km, B is x 100..200 km (both 0..100 km in y).
mkUnits <- function(names = c("A", "B"), crs. = crs) {
  u <- terra::vect(c(rect(0, 0, 1e5, 1e5), rect(1e5, 0, 2e5, 1e5)), crs = crs.)
  u$unit <- names
  u
}
# Zones as buildInfluence() returns them: one row per type, disjoint.
mkZones <- function(wkt, type, priority = seq_along(type), crs. = crs) {
  z <- terra::vect(wkt, crs = crs.)
  terra::values(z) <- data.frame(type = type, priority = as.double(priority),
                                 zoiUsedM = 0, area_m2 = 0)
  z$area_m2 <- terra::expanse(z, unit = "m", transform = FALSE)
  z
}
um <- function(zones, units = mkUnits(), variant = "plan", ...) {
  unitMetrics(zones, units, framework = "bathurstCLDF", variant = variant,
              year = 2019L, run = "test", ...)
}
totals <- function(dt) dt[dt$metric == "totalDisturbanceKm2", ]
contribs <- function(dt) dt[dt$metric == "typeContributionKm2", ]
# One plan total row per value, for assignTier().
planRows <- function(value, unit = "Area 2", variant = "plan") {
  n <- length(value)
  data.table::data.table(
    run = "test", scenario = "test", replicate = 1L, year = 2019L,
    framework = "bathurstCLDF", variant = variant, herd = NA_character_,
    unit = rep(unit, length.out = n), type = NA_character_,
    metric = "totalDisturbanceKm2", value = value, units = "km2",
    tier = NA_character_, calibrated = NA)
}

verifiedFw <- function() {
  fw <- data.table::copy(registry("frameworks"))
  fw$methodVerified <- TRUE
  fw
}

test_that("unitMetrics: totals and per-type contributions per unit", {
  # Two types, both inside A: 10 x 10 km and 20 x 10 km.
  z <- mkZones(c(rect(1e4, 1e4, 2e4, 2e4), rect(3e4, 1e4, 5e4, 2e4)),
               type = c("settlement", "mineActive"))
  out <- um(z)
  expect_s3_class(out, "data.table")
  expect_identical(names(out), c("run", "scenario", "replicate", "year", "framework",
                                 "variant", "herd", "unit", "type", "metric", "value",
                                 "units", "tier", "calibrated"))
  tt <- totals(out)
  expect_identical(tt$unit, c("A", "B"))
  expect_true(all(is.na(tt$type)))
  expect_equal(tt$value, c(300, 0))
  cc <- contribs(out)
  expect_identical(cc$unit, c("A", "A"))
  expect_identical(cc$type, c("settlement", "mineActive"))
  expect_equal(cc$value, c(100, 200))
  expect_true(all(out$units == "km2"))
  expect_true(all(is.na(out$tier)))
  expect_true(all(is.na(out$calibrated)))
  expect_identical(out$scenario, rep("test", nrow(out)))
  expect_identical(out$replicate, rep(1L, nrow(out)))
  expect_identical(out$year, rep(2019L, nrow(out)))
  expect_true(all(is.na(out$herd)))
  # Contributions sum to the total in every unit.
  s <- tapply(cc$value, cc$unit, sum)
  expect_equal(unname(s[tt$unit[tt$unit %in% names(s)]]),
               tt$value[tt$unit %in% names(s)])
})

test_that("unitMetrics: a zone straddling two units is split between them", {
  # 40 x 10 km, x 80..120 km: 20 km in A and 20 km in B.
  z <- mkZones(c(rect(8e4, 1e4, 1.2e5, 2e4), rect(1.5e5, 5e4, 1.6e5, 6e4)),
               type = c("settlement", "mineActive"))
  out <- um(z)
  tt <- totals(out)
  expect_equal(tt$value, c(200, 300))
  cc <- contribs(out)
  expect_identical(paste(cc$unit, cc$type), c("A settlement", "B settlement",
                                              "B mineActive"))
  expect_equal(cc$value, c(200, 200, 100))
  for (u in tt$unit) {
    expect_equal(sum(cc$value[cc$unit == u]), tt$value[tt$unit == u])
  }
  # Area outside every unit is not counted.
  z2 <- mkZones(rect(1.9e5, 1e4, 2.1e5, 2e4), type = "settlement")
  expect_equal(totals(um(z2))$value, c(0, 100))
})

test_that("unitMetrics: an empty zones input gives a total of 0 per unit", {
  z <- mkZones(rect(0, 0, 1, 1), type = "settlement")[0]
  out <- um(z)
  expect_identical(out$metric, rep("totalDisturbanceKm2", 2))
  expect_equal(out$value, c(0, 0))
  expect_identical(out$unit, c("A", "B"))
})

test_that("unitMetrics: run, scenario, replicate and herd are carried", {
  z <- mkZones(rect(1e4, 1e4, 2e4, 2e4), type = "settlement")
  out <- unitMetrics(z, mkUnits(), framework = "bathurstCLDF", variant = "plan",
                     year = 2030, run = "r1", scenario = "s1", replicate = 3,
                     herd = "bathurst")
  expect_true(all(out$run == "r1" & out$scenario == "s1" & out$replicate == 3L &
                    out$herd == "bathurst" & out$year == 2030L))
  expect_identical(out$year, rep(2030L, nrow(out)))
})

test_that("unitMetrics: stops on wrong CRS, duplicate units, overlapping zones", {
  z <- mkZones(rect(1e4, 1e4, 2e4, 2e4), type = "settlement")
  expect_error(um(z, units = mkUnits(crs. = "EPSG:3005")), "units.*ESRI:102002")
  expect_error(um(mkZones(rect(1e4, 1e4, 2e4, 2e4), type = "settlement",
                          crs. = "EPSG:3005")), "zones.*ESRI:102002")
  expect_error(um(z, units = mkUnits(c("A", "A"))), "duplicate unit")
  expect_error(um(z, units = mkUnits(c("A", NA))), "missing unit")
  u <- mkUnits()
  names(u) <- "name"
  expect_error(um(z, units = u), "unit column")
  zo <- mkZones(c(rect(1e4, 1e4, 3e4, 2e4), rect(2e4, 1e4, 4e4, 2e4)),
                type = c("settlement", "mineActive"))
  expect_error(um(zo), "overlap")
  zd <- mkZones(c(rect(1e4, 1e4, 2e4, 2e4), rect(3e4, 1e4, 4e4, 2e4)),
                type = c("settlement", "settlement"))
  expect_error(um(zd), "duplicate type")
})

test_that("assignTier: Area 2 thresholds from the shipped registry", {
  # Plan Table 3: Desirable < 4,500; Cautionary 4,500 - 9,000; High Risk > 9,000.
  out <- assignTier(planRows(c(6606, 4499.9, 4500, 9000, 9000.1, 0)),
                    frameworks = verifiedFw(), role = "reference")
  expect_identical(out$tier, c("Cautionary", "Desirable", "Cautionary", "Cautionary",
                               "High Risk", "Desirable"))
  expect_identical(out$calibrated, rep(TRUE, 6))
  # A forecast (the default role) is never calibrated, verified method or not.
  expect_identical(assignTier(planRows(1))$calibrated, FALSE)
  expect_identical(assignTier(planRows(1), frameworks = verifiedFw())$calibrated, FALSE)
})

test_that("assignTier: upperInclusive in the data decides the boundary", {
  th <- registry("thresholds")
  th[th$unit == "Area 2" & th$tier == "Cautionary", "upperInclusive"] <- FALSE
  out <- assignTier(planRows(c(4500, 9000)), thresholds = th)
  expect_identical(out$tier, c("Cautionary", "High Risk"))
  th[th$unit == "Area 2" & th$tier == "Desirable", "upperInclusive"] <- TRUE
  out <- assignTier(planRows(c(4500, 4500.1)), thresholds = th)
  expect_identical(out$tier, c("Desirable", "Cautionary"))
  th$upperInclusive[1] <- NA
  expect_error(assignTier(planRows(1), thresholds = th), "upperInclusive")
})

test_that("assignTier: an empty unit gets value 0 and the lowest tier (Review Focus 5)", {
  z <- mkZones(rect(1e4, 1e4, 2e4, 2e4), type = "settlement")
  out <- assignTier(um(z, units = mkUnits(c("Area 1", "Area 2"))),
                    frameworks = verifiedFw(), role = "reference")
  tt <- totals(out)
  expect_identical(tt$unit, c("Area 1", "Area 2"))
  expect_equal(tt$value, c(100, 0))
  expect_identical(tt$tier, c("Desirable", "Desirable"))
  # Contribution rows never get a tier; calibrated is filled on every row.
  expect_true(all(is.na(contribs(out)$tier)))
  expect_identical(out$calibrated, rep(TRUE, nrow(out)))
})

test_that("assignTier: a non-plan variant keeps tier NA", {
  fw <- rbind(registry("frameworks"), data.table::data.table(
    framework = "bathurstCLDF", variant = "wider", parentVariant = "plan",
    metric = "areaUnionKm2",
    bufferRule = "byType", mergeRule = "unionPrecedence", fireTreatment = "separate",
    specialFun = NA_character_, methodVerified = NA, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  fw$methodVerified[fw$variant == "plan"] <- TRUE
  out <- assignTier(planRows(c(6606, 100), variant = c("wider", "plan")),
                    frameworks = fw, role = "reference")
  expect_identical(out$tier, c(NA, "Desirable"))
  # A child variant is never calibrated: only the plan variant is.
  expect_identical(out$calibrated, c(FALSE, TRUE))
  expect_error(assignTier(planRows(1, variant = "nope")), "framework/variant")
})

test_that("assignTier: stops on missing thresholds, bad ranges, unit mismatch", {
  expect_error(assignTier(planRows(10, unit = "Area 9")), "no thresholds.*Area 9")
  expect_error(assignTier(planRows(NA_real_)), "NA value")
  th <- registry("thresholds")
  gap <- data.table::copy(th)
  gap[gap$unit == "Area 2" & gap$tier == "Cautionary", "lower"] <- 4600
  expect_error(assignTier(planRows(10), thresholds = gap), "gap or overlap.*Area 2")
  ovl <- data.table::copy(th)
  ovl[ovl$unit == "Area 2" & ovl$tier == "Cautionary", "lower"] <- 4000
  expect_error(assignTier(planRows(10), thresholds = ovl), "gap or overlap.*Area 2")
  fin <- data.table::copy(th)
  fin[fin$unit == "Area 2" & fin$tier == "High Risk", "upper"] <- 20000
  expect_error(assignTier(planRows(10), thresholds = fin), "Inf")
  expect_error(assignTier(planRows(-1)), "below the lowest tier")
  ha <- data.table::copy(th)
  ha$units <- "ha"
  expect_error(assignTier(planRows(10), thresholds = ha), "units")
  # Other units' bad ranges do not matter when only Area 2 is reported.
  ok <- data.table::copy(th)
  ok[ok$unit == "Area 5" & ok$tier == "Cautionary", "lower"] <- 1
  expect_identical(assignTier(planRows(10), thresholds = ok)$tier, "Desirable")
})

test_that("the shipped thresholds cover the RAA labels of layer 114", {
  # cldfRAA (layer 114) labels its units "Area 1" ... "Area 5".
  th <- registry("thresholds")[framework == "bathurstCLDF"]
  expect_setequal(unique(th$unit),
                  paste("Area", 1:5))
  expect_identical(unique(th$units), "km2")
  # Both boundaries belong to Cautionary in every RAA (plan Tables 3 and 4).
  expect_identical(th$upperInclusive, th$tier == "Cautionary")
  up <- th$upper[th$tier == "Cautionary"]
  lo <- th$lower[th$tier == "Cautionary"]
  u <- th$unit[th$tier == "Cautionary"]
  expect_identical(assignTier(planRows(c(lo, up), unit = c(u, u)))$tier,
                   rep("Cautionary", 10))
  out <- assignTier(planRows(rep(0, 5), unit = paste("Area", 1:5)))
  expect_identical(out$tier, rep("Desirable", 5))
})

test_that("unitMetrics takes buildInfluence() output; units covering it keep all area", {
  # settlement (15 km zone) and mineActive (14 km zone) overlap; units span both.
  sqw <- function(x0) rect(x0, 5e4, x0 + 500, 5e4 + 500)
  g <- terra::vect(c(sqw(9e4), sqw(1.1e5)), crs = crs)
  g$featureID <- c("f1", "f2")
  x <- addFeatures(newFeatures(), data.frame(featureID = c("f1", "f2"),
                                             type = c("settlement", "mineActive"),
                                             status = "active"), g)
  z <- buildInfluence(x, framework = "bathurstCLDF", variant = "plan", year = 2020L)
  out <- um(z)
  tt <- totals(out)
  expect_equal(sum(tt$value), sum(z$area_m2) / 1e6, tolerance = 1e-9)
  cc <- contribs(out)
  for (ty in z$type) {
    expect_equal(sum(cc$value[cc$type == ty]), z$area_m2[z$type == ty] / 1e6,
                 tolerance = 1e-9)
  }
  expect_true(all(c("A", "B") %in% cc$unit))
})

test_that("assignTier stops on non-finite plan values", {
  expect_error(assignTier(planRows(Inf)), "non-finite")
  expect_error(assignTier(planRows(c(10, -Inf))), "non-finite")
  # A non-finite value on a non-tiered row is left alone.
  r <- planRows(Inf)
  r$metric <- "typeContributionKm2"
  r$type <- "settlement"
  expect_identical(assignTier(r)$tier, NA_character_)
})

test_that("unitMetrics: year and replicate stay within integer range", {
  z <- mkZones(rect(1e4, 1e4, 2e4, 2e4), type = "settlement")
  for (y in c(0, 10000, 1e10, Inf, -Inf, 2019.5)) {
    expect_error(expect_no_warning(unitMetrics(
      z, mkUnits(), framework = "bathurstCLDF", variant = "plan", year = y,
      run = "test")), "year must be a single whole number from 1 to 9999")
  }
  expect_identical(unique(um(z)$year), 2019L)
  expect_identical(unique(unitMetrics(z, mkUnits(), "bathurstCLDF", "plan",
                                      year = 9999, run = "t")$year), 9999L)
  for (r in c(0, 3e9, Inf)) {
    expect_error(um(z, replicate = r), "replicate must be")
  }
})

test_that("validateRegistry rejects a missing tierOrder in thresholds", {
  th <- registry("thresholds")
  th$tierOrder[2] <- NA
  expect_error(validateRegistry("thresholds", th), "tierOrder is missing.*Area 1 / totalDisturbanceKm2 / Cautionary")
  expect_error(assignTier(planRows(10), thresholds = th), "tierOrder is missing")
})
