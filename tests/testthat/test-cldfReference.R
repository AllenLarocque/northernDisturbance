# cldfReferenceMetrics(): in-memory fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
# RAAs: Area 1 is x 0..100 km, Area 2 x 100..200 km, Area 3 x 200..300 km.
mkRAA <- function(stat = c("Desirable", "Cautionary", "Desirable"),
                  names = paste("Area", seq_along(stat)), crs. = crs) {
  n <- length(stat)
  r <- terra::vect(vapply(seq_len(n), function(i) rect((i - 1) * 1e5, 0, i * 1e5, 1e5),
                          ""), crs = crs.)
  terra::values(r) <- data.frame(RAA = names, CEMF_STAT = stat, CDF_ZONE = "x")
  r
}
mk117 <- function(wkt, crs. = crs) {
  v <- terra::vect(wkt, crs = crs.)
  terra::values(v) <- data.frame(BUFF_DIST = rep(1000, nrow(v)), RAA = "Area 1")
  v
}

test_that("self-overlapping 117 polygons are counted once", {
  # Two 10 x 10 km squares overlapping by 5 x 10 km: union 150 km2.
  t117 <- mk117(c(rect(1e4, 1e4, 2e4, 2e4), rect(1.5e4, 1e4, 2.5e4, 2e4)))
  out <- cldfReferenceMetrics(t117, mkRAA())
  expect_s3_class(out, "data.table")
  expect_identical(names(out), c("unit", "referenceKm2", "referenceTier"))
  expect_equal(out$unit, paste("Area", 1:3))
  expect_equal(out$referenceKm2, c(150, 0, 0))
})

test_that("a 117 polygon straddling two RAAs is split between them", {
  # x 90..120 km, y 0..10 km: 100 km2 in Area 1, 200 km2 in Area 2.
  t117 <- mk117(rect(9e4, 0, 1.2e5, 1e4))
  out <- cldfReferenceMetrics(t117, mkRAA())
  expect_equal(out$referenceKm2, c(100, 200, 0))
})

test_that("an RAA with no 117 area gets 0, in RAA order", {
  t117 <- mk117(rect(2.1e5, 1e4, 2.2e5, 2e4))
  raa <- mkRAA()[c(3, 1, 2)]
  out <- cldfReferenceMetrics(t117, raa)
  expect_equal(out$unit, paste("Area", c(3, 1, 2)))
  expect_equal(out$referenceKm2, c(100, 0, 0))
  # An empty layer 117 gives 0 everywhere.
  out0 <- cldfReferenceMetrics(t117[0], mkRAA())
  expect_equal(out0$referenceKm2, c(0, 0, 0))
})

test_that("clipping matches unitMetrics on the same geometry", {
  t117 <- mk117(c(rect(5e3, 5e3, 1.37e5, 3.3e4), rect(1.2e5, 2e4, 2.71e5, 9.1e4),
                  "POLYGON ((150000 10000, 290000 50000, 160000 99000, 150000 10000))"))
  raa <- mkRAA()
  out <- cldfReferenceMetrics(t117, raa)
  z <- terra::aggregate(t117[, 0])
  terra::values(z) <- data.frame(type = "total117", priority = 1, zoiUsedM = 0,
                                 area_m2 = 0)
  u <- raa[, "RAA"]
  names(u) <- "unit"
  um <- unitMetrics(z, u, framework = "bathurstCLDF", variant = "plan",
                    year = 2019L, run = "test")
  tot <- um[um$metric == "totalDisturbanceKm2"]
  expect_equal(tot$unit, out$unit)
  expect_true(all(out$referenceKm2 > 0))
  expect_equal(out$referenceKm2, tot$value, tolerance = 1e-9)
})

test_that("an invalid 117 polygon is repaired, with a message", {
  bowtie <- "POLYGON ((0 0, 10000 10000, 10000 0, 0 10000, 0 0))"
  t117 <- mk117(c(bowtie, rect(5e4, 0, 6e4, 1e4)))
  expect_message(out <- cldfReferenceMetrics(t117, mkRAA()),
                 "cldfReferenceMetrics: repaired 1 invalid polygon")
  expect_equal(out$referenceKm2, c(50 + 100, 0, 0))
})

test_that("CEMF_STAT case and whitespace variants map onto the registry tiers", {
  raa <- mkRAA(c(" desirable", "CAUTIONARY ", "High  risk"))
  out <- cldfReferenceMetrics(mk117(rect(0, 0, 1e4, 1e4)), raa)
  expect_equal(out$referenceTier, c("Desirable", "Cautionary", "High Risk"))
  out2 <- cldfReferenceMetrics(mk117(rect(0, 0, 1e4, 1e4)),
                               mkRAA(c("HIGH RISK", "Desirable", "cautionary")))
  expect_equal(out2$referenceTier, c("High Risk", "Desirable", "Cautionary"))
})

test_that("an unknown or missing CEMF_STAT stops, naming it", {
  t117 <- mk117(rect(0, 0, 1e4, 1e4))
  expect_error(cldfReferenceMetrics(t117, mkRAA(c("Desirable", "Moderate", "Desirable"))),
               "CEMF_STAT.*\"Moderate\".*Area 2")
  expect_error(cldfReferenceMetrics(t117, mkRAA(c("Desirable", "High-Risk", "Desirable"))),
               "High-Risk")
  expect_error(cldfReferenceMetrics(t117, mkRAA(c("Desirable", NA, "Desirable"))),
               "missing CEMF_STAT.*Area 2")
})

test_that("wrong CRS, geometry, fields or unit names stop", {
  t117 <- mk117(rect(0, 0, 1e4, 1e4))
  expect_error(cldfReferenceMetrics(mk117(rect(0, 0, 1e4, 1e4), crs. = "EPSG:3005"), mkRAA()),
               "total117 are not in ESRI:102002")
  expect_error(cldfReferenceMetrics(t117, mkRAA(crs. = "EPSG:3005")),
               "raa114 are not in ESRI:102002")
  expect_error(cldfReferenceMetrics(terra::vect("POINT (1 1)", crs = crs), mkRAA()),
               "total117 must be polygons")
  expect_error(cldfReferenceMetrics(t117, mkRAA(names = c("Area 1", "Area 1", "Area 3"))),
               "duplicate unit names: Area 1")
  expect_error(cldfReferenceMetrics(t117, mkRAA(names = c("Area 1", NA, "Area 3"))),
               "missing unit names")
  expect_error(cldfReferenceMetrics(t117, mkRAA(), unitField = "NAME"),
               "raa114 needs a NAME column")
  expect_error(cldfReferenceMetrics(t117, mkRAA(), tierField = "TIER"),
               "raa114 needs a TIER column")
  expect_error(cldfReferenceMetrics(t117, mkRAA()[0]), "raa114 has no rows")
  expect_error(cldfReferenceMetrics(data.frame(), mkRAA()), "total117 must be a SpatVector")
})

test_that("a layer 117 of empty geometries only gives 0 for every RAA", {
  t117 <- mk117(c("POLYGON EMPTY", "POLYGON EMPTY"))
  out <- cldfReferenceMetrics(t117, mkRAA())
  expect_equal(out$unit, paste("Area", 1:3))
  expect_equal(out$referenceKm2, c(0, 0, 0))
})

test_that("non-breaking spaces in CEMF_STAT are normalised like spaces", {
  nb <- " "
  raa <- mkRAA(c(paste0("Desirable", nb), paste0(nb, "cautionary"),
                 paste0("High", nb, "Risk")))
  out <- cldfReferenceMetrics(mk117(rect(0, 0, 1e4, 1e4)), raa)
  expect_equal(out$referenceTier, c("Desirable", "Cautionary", "High Risk"))
})

test_that("tier labels defined only for another metric are not accepted", {
  th <- registry("thresholds", overrides = data.frame(
    framework = "bathurstCLDF", unit = "Area 1", metric = "humanDisturbedPct",
    tier = "Weird", tierOrder = 1, lower = 0, upper = Inf, upperInclusive = FALSE,
    units = "pct", source = NA_character_, evidence = "test fixture"))
  t117 <- mk117(rect(0, 0, 1e4, 1e4))
  expect_error(
    cldfReferenceMetrics(t117, mkRAA(c("Weird", "Cautionary", "Desirable")),
                         thresholds = th),
    "CEMF_STAT.*\"Weird\"")
})
