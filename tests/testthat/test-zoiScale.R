# Zone-of-influence sensitivity: the frameworks column zoiScale and the zoiHalf /
# zoiDouble variants. Synthetic in-memory fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
zsArea <- function(v) sum(terra::expanse(v, unit = "m", transform = FALSE))
q <- 30L # buildInfluence default quadsegs

# ---- registry ----

test_that("frameworks has zoiScale; the zoiHalf and zoiDouble variants are shipped", {
  cols <- registryColumns("frameworks")
  expect_identical(cols[["zoiScale"]], "numeric")
  fw <- registry("frameworks")
  for (f in c("bathurstCLDF", "ecccBoreal")) {
    expect_identical(fw$zoiScale[fw$framework == f & fw$variant == "plan"], 1)
    for (v in c("zoiHalf", "zoiDouble")) {
      row <- fw[fw$framework == f & fw$variant == v]
      expect_identical(nrow(row), 1L)
      expect_identical(row$parentVariant, "plan")
      expect_identical(row$methodVerified, FALSE)
      # A pure scaling variant: the method is the plan's, inherited.
      expect_true(is.na(row$bufferRule) && is.na(row$fireTreatment) &&
                    is.na(row$countsInventories))
      expect_identical(frameworkMethod(f, v)$zoiScale, if (v == "zoiHalf") 0.5 else 2)
      expect_identical(frameworkMethod(f, v)$methodVerified, FALSE)
      expect_identical(frameworkMethod(f, v)$bufferRule, frameworkMethod(f, "plan")$bufferRule)
    }
    # No zoiRules rows of their own: they scale the plan's.
    zr <- registry("zoiRules")
    expect_false(any(zr$framework == f & zr$variant %in% c("zoiHalf", "zoiDouble")))
  }
})

test_that("zoiScale is the variant's own (not inherited); NA is 1; it must be > 0", {
  fw <- registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = c("dd", "na"), parentVariant = c("zoiDouble", "plan"),
    metric = NA_character_, bufferRule = NA_character_, mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = FALSE,
    zoiScale = NA_real_, countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  expect_identical(frameworkMethod("bathurstCLDF", "dd", fw)$zoiScale, 1)
  expect_identical(frameworkMethod("bathurstCLDF", "na", fw)$zoiScale, 1)
  for (bad in c(0, -1, Inf)) {
    expect_error(registry("frameworks", overrides = data.frame(
      framework = "bathurstCLDF", variant = "zoiHalf", zoiScale = bad)),
      "zoiScale must be a finite number above 0")
  }
})

# ---- buildInfluence: Bathurst (byType) ----

road <- function() {
  g <- terra::vect("LINESTRING (0 0, 10000 0)", crs = crs)
  g$featureID <- "r1"
  addFeatures(newFeatures(), data.frame(featureID = "r1", type = "allSeasonRoad",
                                        status = "active", widthM = 20), g)
}
roadOv <- function(zoiM = 3000) {
  data.frame(featureID = "r1", framework = "bathurstCLDF", variant = "plan",
             zoiM = zoiM, priority = NA_real_, source = NA_character_, evidence = "test")
}
bath <- function(variant, ...) {
  buildInfluence(road(), framework = "bathurstCLDF", variant = variant, year = 2020L, ...)
}
lineBuffer <- function(d) {
  zsArea(terra::buffer(terra::vect("LINESTRING (0 0, 10000 0)", crs = crs), d, quadsegs = q))
}

test_that("zoiHalf scales the plan override: 3000 m gives 1500 m plus the half-width", {
  z <- bath("zoiHalf", overrides = roadOv())
  expect_equal(z$area_m2, lineBuffer(10 + 1500), tolerance = 1e-9)
  # The plan itself: 3000 m plus the half-width.
  expect_equal(bath("plan", overrides = roadOv())$area_m2, lineBuffer(10 + 3000),
               tolerance = 1e-9)
  # Without an override the rule's 5000 m is scaled; zoiUsedM reports the scaled width.
  z <- bath("zoiDouble")
  expect_equal(z$area_m2, lineBuffer(10 + 10000), tolerance = 1e-9)
  expect_identical(z$zoiUsedM, 10000)
  expect_identical(bath("zoiHalf")$zoiUsedM, 2500)
})

test_that("a variant with its own zoiRules row drops the inherited override for that type", {
  rules <- registry("zoiRules", overrides = data.frame(
    type = "allSeasonRoad", framework = "bathurstCLDF", variant = "zoiHalf", zoiM = 2000,
    zoiMaxM = NA_real_, priority = 12, countsStatus = "active|inactive|recovered",
    source = NA_character_, evidence = "test"))
  expect_message(z <- bath("zoiHalf", overrides = roadOv(), rules = rules),
                 "1 inherited feature override.*own zoiRules row.*allSeasonRoad \\(1\\)")
  # The child rule wins (2000 m), and is scaled too.
  expect_equal(z$area_m2, lineBuffer(10 + 1000), tolerance = 1e-9)
  # An override of the variant itself still applies (scaled).
  own <- roadOv(800)
  own$variant <- "zoiHalf"
  expect_no_message(z <- bath("zoiHalf", overrides = rbind(roadOv(), own), rules = rules))
  expect_equal(z$area_m2, lineBuffer(10 + 400), tolerance = 1e-9)
  # Pure scaling (no own row): the inherited override is kept, without a message.
  expect_no_message(bath("zoiHalf", overrides = roadOv()))
})

test_that("a ranged rule scales its range and its draw: s = 2 gives exactly twice", {
  rules <- registry("zoiRules", overrides = data.frame(
    type = "settlement", framework = "bathurstCLDF", variant = "plan", zoiM = 1000,
    zoiMaxM = 2000))
  plan <- variantZoiRules("bathurstCLDF", "plan", seed = 7L, rules = rules)
  dbl <- variantZoiRules("bathurstCLDF", "zoiDouble", seed = 7L, rules = rules)
  p <- plan[plan$type == "settlement"]
  d <- dbl[dbl$type == "settlement"]
  expect_identical(c(d$zoiM, d$zoiMaxM), c(2000, 4000))
  expect_identical(d$zoiUsedM, 2 * p$zoiUsedM)
  expect_true(p$zoiUsedM >= 1000 && p$zoiUsedM <= 2000)
  expect_identical(d$zoiScale, 2)
  expect_identical(p$zoiScale, 1)
  # The same draw on the same geometry and seed in buildInfluence().
  g <- terra::vect(rect(0, 0, 500, 500), crs = crs)
  g$featureID <- "s1"
  x <- addFeatures(newFeatures(), data.frame(featureID = "s1", type = "settlement",
                                             status = "active"), g)
  bz <- function(v) buildInfluence(x, rules = rules, framework = "bathurstCLDF",
                                   variant = v, seed = 7L, year = 2020L)
  zp <- bz("plan")
  zd <- bz("zoiDouble")
  expect_identical(zd$zoiUsedM, 2 * zp$zoiUsedM)
  expect_equal(zd$area_m2, zsArea(terra::buffer(g, 2 * p$zoiUsedM, quadsegs = q)),
               tolerance = 1e-9)
  # Another seed gives another draw (the seed is really used).
  expect_false(identical(variantZoiRules("bathurstCLDF", "plan", seed = 8L,
                                         rules = rules)[type == "settlement"]$zoiUsedM,
                         p$zoiUsedM))
})

# ---- buildInfluence and unitMetrics: ECCC (uniform) ----

# A 10 x 10 km unit; a 1 km line (4000..5000, y 5000, widthM 0) and a fire square
# 5000..7000 x 4000..6000 (4,000,000 m2) that covers the line's right half-disc.
ecccX <- function() {
  g <- terra::vect("LINESTRING (4000 5000, 5000 5000)", crs = crs)
  g$featureID <- "h1"
  x <- addFeatures(newFeatures(), data.frame(featureID = "h1", type = "allSeasonRoad",
                                             status = "active", widthM = 0, yearOn = 2000L,
                                             origin = "observed", source = "ecccHumanLines"), g)
  g <- terra::vect(rect(5000, 4000, 7000, 6000), crs = crs)
  g$featureID <- "f1"
  addFeatures(x, data.frame(featureID = "f1", type = "fire", status = "active",
                            yearOn = 2019L, origin = "observed", source = "ecccFireHistory"), g)
}
ecccZ <- function(variant, x = ecccX(), ...) {
  buildInfluence(x, framework = "ecccBoreal", variant = variant, year = 2019L,
                 sources = fireTestSources(), ...)
}
unit10 <- function() {
  u <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  u$unit <- "NT1"
  u
}

test_that("ECCC zoiDouble: a line of widthM 0 gets a 1000 m buffer; fire is unchanged", {
  z <- ecccZ("zoiDouble")
  expect_equal(z$area_m2[z$type == "fire"], 4e6, tolerance = 1e-9)
  human <- 1000 * 2 * 1000 + pi * 1000^2
  expect_equal(z$area_m2[z$type == "allSeasonRoad"], human, tolerance = 1e-3)
  expect_identical(z$zoiUsedM[z$type == "allSeasonRoad"], 1000)
  expect_identical(z$zoiUsedM[z$type == "fire"], 0)
  # Hand-computed: human 2,000,000 + pi 1e6; fire 4e6; the right half-disc
  # (pi 1e6 / 2) lies inside the fire.
  out <- unitMetrics(z, unit10(), "ecccBoreal", "zoiDouble", 2019L, "t")
  expect_identical(out$metric, c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct"))
  expect_equal(out$value, c(human, 4e6, human + 4e6 - pi * 1e6 / 2) / 1e8 * 100,
               tolerance = 1e-3)
  expect_equal(out$value[2], 4)
  # zoiHalf: 250 m.
  out <- unitMetrics(ecccZ("zoiHalf"), unit10(), "ecccBoreal", "zoiHalf", 2019L, "t")
  h2 <- 250 * 2 * 1000 + pi * 250^2
  expect_equal(out$value, c(h2, 4e6, h2 + 4e6 - pi * 250^2 / 2) / 1e8 * 100, tolerance = 1e-3)
})

test_that("ECCC uniform check: widths must equal M times zoiScale", {
  x <- ecccX()
  ok <- data.frame(featureID = "h1", framework = "ecccBoreal", variant = "plan", zoiM = 500,
                   priority = NA_real_, source = NA_character_, evidence = "test")
  expect_no_error(ecccZ("zoiDouble", x, overrides = ok))
  bad <- ok
  bad$zoiM <- 700
  expect_error(ecccZ("zoiDouble", x, overrides = bad), "must be 1000 m for human.*1400")
})

test_that("prepared fire of a scaling variant is the same as without it", {
  x <- ecccX()
  f <- prepareFire(x, framework = "ecccBoreal", variant = "zoiDouble", year = 2019L,
                   sources = fireTestSources())
  a <- ecccZ("zoiDouble", x)
  b <- ecccZ("zoiDouble", x, fire = f)
  expect_equal(sort(b$area_m2), sort(a$area_m2), tolerance = 1e-6)
})

# ---- tiers ----

zsRows <- function(framework, variant, unit, metric, value, units, type = NA_character_) {
  data.table::data.table(
    run = "t", scenario = "t", replicate = 1L, year = 2019L, framework = framework,
    variant = variant, herd = NA_character_, unit = unit, type = type, metric = metric,
    value = value, units = units, tier = NA_character_, calibrated = NA)
}

test_that("variant rows are never tiered; hypotheticalTier reads the plan ladder", {
  r <- rbind(
    zsRows("bathurstCLDF", "zoiHalf", "Area 2", "totalDisturbanceKm2", 6606, "km2"),
    zsRows("bathurstCLDF", "zoiDouble", "Area 2", "totalDisturbanceKm2", 9000.1, "km2"),
    zsRows("bathurstCLDF", "plan", "Area 2", "totalDisturbanceKm2", 100, "km2"),
    zsRows("bathurstCLDF", "zoiHalf", "Area 2", "typeContributionKm2", 50, "km2",
           type = "settlement"),
    zsRows("ecccBoreal", "zoiDouble", "NT1", "totalDisturbedPct", 40, "pct"),
    zsRows("ecccBoreal", "zoiHalf", "NT1", "totalDisturbedPct", 35, "pct"),
    zsRows("ecccBoreal", "zoiDouble", "NT1", "humanDisturbedPct", 20, "pct"))
  tiered <- assignTier(r)
  expect_identical(tiered$tier, c(NA, NA, "Desirable", NA, NA, NA, NA))
  expect_identical(tiered$calibrated[1:2], c(FALSE, FALSE))
  expect_identical(hypotheticalTier(r),
                   c("Cautionary", "High Risk", NA, NA, "Below", "Meets", NA))
  # A variant outside the plan's chain has no plan ladder.
  fw <- registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = c("alt", "altHalf"), parentVariant = c(NA, "alt"),
    metric = c("areaUnionKm2", NA), bufferRule = c("byType", NA),
    mergeRule = c("unionPrecedence", NA), fireTreatment = c("separate", NA),
    specialFun = NA_character_, methodVerified = FALSE, zoiScale = c(1, 0.5),
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  alt <- zsRows("bathurstCLDF", "altHalf", "Area 2", "totalDisturbanceKm2", 6606, "km2")
  expect_identical(hypotheticalTier(alt, frameworks = fw), NA_character_)
  expect_identical(hypotheticalTier(r[0]), character(0))
  expect_error(hypotheticalTier(r[, -"tier"]), "columns")
})

# ---- fix round 1 ----

test_that("ECCC (uniform) stops on a ranged rule, even where an override gives the distance", {
  x <- ecccX()
  ranged <- function(maxM) registry("zoiRules", overrides = data.frame(
    type = "allSeasonRoad", framework = "ecccBoreal", variant = "plan", zoiM = 500,
    zoiMaxM = maxM))
  ok <- data.frame(featureID = "h1", framework = "ecccBoreal", variant = "plan", zoiM = 500,
                   priority = NA_real_, source = NA_character_, evidence = "test")
  expect_error(ecccZ("zoiDouble", x, rules = ranged(800), overrides = ok, seed = 341L),
               "fixed zone widths.*allSeasonRoad")
  expect_error(ecccZ("plan", x, rules = ranged(500 + 1e-10)), "fixed zone widths.*allSeasonRoad")
  # A range of zero width (zoiMaxM equal to zoiM) is a fixed width.
  expect_no_error(ecccZ("zoiDouble", x, rules = ranged(500)))
})

test_that("hypotheticalTier matches framework and variant as two columns", {
  fw <- registry("frameworks", overrides = data.frame(
    framework = c("bathurstCLDF", "bathurstCLDF special"), variant = c("special test", "test"),
    parentVariant = c("plan", NA), metric = c(NA, "areaUnionKm2"), bufferRule = c(NA, "byType"),
    mergeRule = c(NA, "unionPrecedence"), fireTreatment = c(NA, "separate"),
    specialFun = NA_character_, methodVerified = FALSE, zoiScale = 1,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  r <- rbind(zsRows("bathurstCLDF", "special test", "Area 2", "totalDisturbanceKm2", 6606, "km2"),
             zsRows("bathurstCLDF special", "test", "Area 2", "totalDisturbanceKm2", 6606, "km2"))
  expect_identical(hypotheticalTier(r, frameworks = fw), c("Cautionary", NA))
})

test_that("a new frameworks override row without zoiScale (an older table) gets 1", {
  old <- data.frame(
    framework = "bathurstCLDF", variant = "legacy", parentVariant = "plan",
    metric = "areaUnionKm2", bufferRule = "byType", mergeRule = "unionPrecedence",
    fireTreatment = "separate", specialFun = NA_character_, methodVerified = FALSE,
    countsInventories = "cldf2019|ilc", countsOrigins = "simulated|scenario",
    source = NA_character_, evidence = "test")
  fw <- registry("frameworks", overrides = old)
  expect_identical(fw$zoiScale[fw$variant == "legacy"], 1)
  expect_identical(frameworkMethod("bathurstCLDF", "legacy", fw)$zoiScale, 1)
  # An existing row keeps its own value when the column is omitted.
  fw <- registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = "zoiHalf", evidence = "edited"))
  expect_identical(fw$zoiScale[fw$variant == "zoiHalf" & fw$framework == "bathurstCLDF"], 0.5)
  # Another missing column still stops a new row.
  expect_error(registry("frameworks", overrides = old[, names(old) != "metric"]),
               "needs every column.*metric")
  # An explicit value is validated.
  old$zoiScale <- -2
  expect_error(registry("frameworks", overrides = old), "zoiScale must be a finite number above 0")
})
