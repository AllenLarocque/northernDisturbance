# Method inheritance, the uniform check, metric groups, role-aware calibration,
# partial registry overrides and run streams. In-memory fixtures in ESRI:102002;
# no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
mkFeats <- function(wkt, type, yearOn = NA_integer_, widthM = NA_real_, simulated = FALSE) {
  n <- length(wkt)
  id <- paste0("g", seq_len(n))
  g <- terra::vect(wkt, crs = crs)
  g$featureID <- id
  addFeatures(newFeatures(),
              data.frame(featureID = id, type = type, status = "active",
                         yearOn = as.integer(yearOn), widthM = widthM,
                         origin = ifelse(type == "fire" & !simulated, "observed", "simulated"),
                         source = ifelse(type == "fire" & !simulated, "ecccFireHistory",
                                         NA_character_)), g)
}
ovr <- function(featureID, zoiM, framework = "ecccBoreal", variant = "plan") {
  data.frame(featureID = featureID, framework = framework, variant = variant,
             zoiM = zoiM, priority = NA_real_, source = NA_character_,
             evidence = "test")
}
ecccBI <- function(x, ..., year = 2020L) {
  buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = year,
                 sources = fireTestSources(), ...)
}
fwChild <- function(...) {
  # A partial override row: only the key columns and what is listed.
  registry("frameworks", overrides = data.frame(
    framework = "ecccBoreal", variant = "test", parentVariant = "plan",
    metric = NA_character_, bufferRule = NA_character_, mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_,
    methodVerified = FALSE, zoiScale = NA_real_, countsInventories = NA_character_,
    countsOrigins = NA_character_, source = NA_character_, evidence = "test", ...,
    stringsAsFactors = FALSE))
}

test_that("frameworkMethod inherits the method along the chain; its own flags stay", {
  fw <- fwChild()
  m <- frameworkMethod("ecccBoreal", "test", fw)
  expect_identical(m$metric, "percentDisturbed")
  expect_identical(m$bufferRule, "uniform:500")
  expect_identical(m$mergeRule, "unionFire")
  expect_identical(m$fireTreatment, "merged:40")
  expect_true(is.na(m$specialFun))
  expect_identical(m$methodVerified, FALSE)
  expect_identical(m$zoiScale, 1)
  fw2 <- registry("frameworks", overrides = data.frame(
    framework = "ecccBoreal", variant = "test", parentVariant = "plan",
    metric = NA_character_, bufferRule = "uniform:1000", mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_,
    methodVerified = FALSE, zoiScale = NA_real_, countsInventories = NA_character_,
    countsOrigins = NA_character_, source = NA_character_, evidence = "test"))
  expect_identical(frameworkMethod("ecccBoreal", "test", fw2)$bufferRule, "uniform:1000")
  # The parent's methodVerified is not inherited.
  fw3 <- data.table::copy(registry("frameworks"))
  fw3$methodVerified[fw3$framework == "ecccBoreal" & fw3$variant == "plan"] <- TRUE
  fw3 <- rbind(fw3, fw[fw$variant == "test"])
  expect_true(frameworkMethod("ecccBoreal", "plan", fw3)$methodVerified)
  expect_false(frameworkMethod("ecccBoreal", "test", fw3)$methodVerified)
  expect_error(frameworkMethod("noSuchFramework", "plan"), "unknown")
  expect_error(frameworkMethod("ecccBoreal", "nope"), "unknown")
})

test_that("an inherited method gives percent rows from unitMetrics", {
  x <- mkFeats(rect(2000, 2000, 3000, 3000), "settlement", 2000L)
  fw <- fwChild()
  z <- buildInfluence(x, framework = "ecccBoreal", variant = "test", year = 2020L,
                      frameworks = fw)
  u <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  u$unit <- "U"
  out <- unitMetrics(z, u, "ecccBoreal", "test", 2020L, "t", frameworks = fw)
  expect_identical(out$units, rep("pct", 3L))
  expect_identical(out$metric, c("humanDisturbedPct", "fireDisturbedPct",
                                 "totalDisturbedPct"))
})

test_that("uniform method: every counting human feature's effective distance is M, fire's 0", {
  line <- mkFeats("LINESTRING (1000 1000, 3000 1000)", "allSeasonRoad", 2000L)
  expect_s4_class(ecccBI(line), "SpatVector")
  # An override of 250 m on a human line is not 500.
  expect_error(ecccBI(line, overrides = ovr("g1", 250)), "250|uniform")
  expect_s4_class(ecccBI(line, overrides = ovr("g1", 500)), "SpatVector")
  fire <- mkFeats(rect(0, 0, 1000, 1000), "fire", 2010L)
  expect_s4_class(ecccBI(fire), "SpatVector")
  expect_error(ecccBI(fire, overrides = ovr("g1", 100)), "100|uniform")
  # Rules too: a human type whose rule width is not M.
  rules <- registry("zoiRules", overrides = data.frame(
    type = "allSeasonRoad", framework = "ecccBoreal", variant = "plan", zoiM = 300,
    zoiMaxM = NA_real_, priority = 1, countsStatus = "active",
    source = NA_character_, evidence = "test"))
  expect_error(ecccBI(line, rules = rules), "300|uniform")
})

test_that("the builder's parsed window governs filtering (merged:10)", {
  fw <- registry("frameworks", overrides = data.frame(
    framework = "ecccBoreal", variant = "plan", fireTreatment = "merged:10"))
  x <- mkFeats(c(rect(0, 0, 1000, 1000), rect(5000, 0, 6000, 1000),
                 rect(0, 5000, 1000, 6000)), "fire", c(2010L, 2011L, 2020L))
  z <- ecccBI(x, frameworks = fw)
  # 2020 - 10 + 1 = 2011: 2010 is out, 2011 and 2020 are in.
  expect_equal(z$area_m2[z$type == "fire"], 2e6, tolerance = 1e-6)
})

test_that("an unresolved fireTreatment keeps fire; only explicit separate drops it", {
  fw <- registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = "plan", fireTreatment = NA_character_))
  expect_true(is.na(frameworkMethod("bathurstCLDF", "plan", fw)$fireTreatment))
  rules <- registry("zoiRules", overrides = data.frame(
    type = "fire", framework = "bathurstCLDF", variant = "plan", zoiM = 0,
    zoiMaxM = NA_real_, priority = 1, countsStatus = "active",
    source = NA_character_, evidence = "test fixture"))
  x <- mkFeats(c(rect(0, 0, 1000, 1000), rect(5000, 5000, 6000, 6000)),
               c("settlement", "fire"), c(2000L, 1900L), simulated = TRUE)
  z <- buildInfluence(x, rules = rules, framework = "bathurstCLDF", variant = "plan",
                      frameworks = fw, year = 2020L)
  expect_setequal(z$type, c("settlement", "fire"))
  # Explicit separate (shipped) drops it.
  expect_message(z2 <- buildInfluence(x, rules = rules, framework = "bathurstCLDF",
                                      variant = "plan", year = 2020L), "fire")
  expect_identical(z2$type, "settlement")
})

test_that("direct percent reporting checks every zone type's metricGroup", {
  z <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  terra::values(z) <- data.frame(type = "fire", priority = 1, zoiUsedM = 0, area_m2 = 1e8)
  u <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  u$unit <- "U"
  um <- function(types) unitMetrics(z, u, "ecccBoreal", "plan", 2020L, "t", types = types)
  ok <- um(registry("disturbanceTypes"))
  expect_equal(ok$value, c(0, 100, 100))
  types <- registry("disturbanceTypes")
  expect_error(um(types[types$type != "fire"]), "fire.*disturbanceTypes")
  expect_error(um(types[, setdiff(names(types), "metricGroup"), with = FALSE]),
               "metricGroup")
  bad <- data.table::copy(types)
  bad$metricGroup[bad$type == "fire"] <- "wind"
  expect_error(um(bad), "metricGroup")
  bad$metricGroup[bad$type == "fire"] <- NA_character_
  expect_error(um(bad), "metricGroup")
  # The same checks stop buildInfluence() before it builds.
  x <- mkFeats(rect(0, 0, 1000, 1000), "fire", 2010L)
  expect_error(ecccBI(x, types = types[types$type != "fire"]), "fire.*disturbanceTypes")
  expect_error(ecccBI(x, types = bad), "metricGroup")
  # Square-kilometre reporting does not need the group column.
  zk <- z
  expect_s3_class(unitMetrics(zk, u, "bathurstCLDF", "plan", 2020L, "t",
                              types = types[, c("type", "class")]), "data.frame")
})

test_that("fireTreatment is parsed in one bounded place", {
  expect_identical(parseFireTreatment("separate"),
                   list(treatment = "separate", windowYears = NA_integer_))
  # Unresolved (NA) is not separate: no window, and fire is not dropped.
  expect_identical(parseFireTreatment(NA_character_),
                   list(treatment = "unspecified", windowYears = NA_integer_))
  expect_identical(parseFireTreatment("merged:40"),
                   list(treatment = "merged", windowYears = 40L))
  expect_identical(parseFireTreatment("merged:200")$windowYears, 200L)
  for (bad in c("merged:0", "merged:201", "merged:2147483648", "merged:", "merged:x",
                "merged:4.5", "merged:-1", "other", "merged:040x")) {
    expect_error(parseFireTreatment(bad), "fireTreatment", info = bad)
  }
  fw <- data.table::copy(registry("frameworks"))
  fw$fireTreatment[fw$framework == "ecccBoreal"] <- "merged:2147483648"
  expect_error(validateRegistry("frameworks", fw), "fireTreatment")
  x <- mkFeats(rect(0, 0, 1000, 1000), "fire", 2010L)
  expect_error(buildInfluence(x, framework = "ecccBoreal", variant = "plan",
                              year = 2020L, frameworks = fw), "fireTreatment")
})

# Thaw slump (human group, class natural) and fire fixture.
thawTypes <- function() {
  registry("disturbanceTypes", overrides = data.frame(
    type = "thawSlump", class = "natural", metricGroup = "human",
    defaultWidthM = NA_real_, recoveryRule = NA_character_, inUse = TRUE,
    operatingLife = NA_character_, vegSeverity = NA_real_,
    vegSeverityBasis = NA_character_, vegPrescription = NA_character_,
    source = NA_character_, evidence = "test fixture"))
}
thawRules <- function() {
  registry("zoiRules", overrides = data.frame(
    type = "thawSlump", framework = "ecccBoreal", variant = "plan", zoiM = 500,
    zoiMaxM = NA_real_, priority = 1, countsStatus = "active",
    source = NA_character_, evidence = "test fixture"))
}
thawFx <- function() {
  mkFeats(c(rect(2000, 2000, 3000, 3000),     # thaw slump, 1950
            rect(6000, 6000, 7000, 7000),     # fire 1950: outside the window
            rect(2500, 2000, 3500, 3000)),    # fire 2010: overlaps the slump
          type = c("thawSlump", "fire", "fire"), yearOn = c(1950L, 1950L, 2010L))
}

test_that("metricGroup drives the fire window, precedence and percent grouping", {
  types <- thawTypes()
  expect_identical(types$metricGroup[types$type == "thawSlump"], "human")
  expect_identical(types$metricGroup[types$type == "fire"], "fire")
  expect_true(all(types$metricGroup[!types$type %in% c("fire", "fireSnapshot")] == "human"))
  z <- ecccBI(thawFx(), rules = thawRules(), types = types)
  # The window: the 1950 slump counts, the 1950 fire does not, the 2010 fire does.
  expect_setequal(z$type, c("thawSlump", "fire"))
  slump <- 1e6 + 4 * 500 * 1000 + pi * 500^2
  expect_equal(z$area_m2[z$type == "thawSlump"], slump, tolerance = 1e-3)
  # Precedence: fire keeps its full area where it overlaps the slump.
  expect_equal(z$area_m2[z$type == "fire"], 1e6, tolerance = 1e-6)
  # Percent grouping: the slump is human, only fire is fire.
  u <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  u$unit <- "U"
  out <- unitMetrics(z, u, "ecccBoreal", "plan", 2020L, "t", types = types)
  expect_equal(out$value[out$metric == "humanDisturbedPct"], z$area_m2[z$type == "thawSlump"] / 1e8 * 100,
               tolerance = 1e-9)
  expect_equal(out$value[out$metric == "fireDisturbedPct"], 1, tolerance = 1e-6)
})

test_that("a counting type absent from disturbanceTypes errors", {
  x <- mkFeats(rect(2000, 2000, 3000, 3000), "thawSlump", 1950L)
  expect_error(ecccBI(x, rules = thawRules()), "thawSlump.*disturbanceTypes|disturbanceTypes.*thawSlump")
})

test_that("separate drops fire before rule matching, with a message", {
  x <- mkFeats(c(rect(0, 0, 1000, 1000), rect(5000, 5000, 6000, 6000)),
               c("settlement", "fire"), c(2000L, 2000L), simulated = TRUE)
  expect_message(z <- buildInfluence(x, framework = "bathurstCLDF", variant = "plan",
                                     year = 2020L), "fire")
  only <- buildInfluence(queryFeatures(x, featureID = "g1"), framework = "bathurstCLDF",
                         variant = "plan", year = 2020L)
  expect_equal(sum(z$area_m2), sum(only$area_m2))
  expect_identical(z$type, "settlement")
})

test_that("partial overrides: absent columns come from the shipped row, present ones as given", {
  dt <- registry("disturbanceTypes", overrides = data.frame(
    type = "seismic", recoveryRule = "fixedAge:10@yearOn"))
  shipped <- registry("disturbanceTypes")
  expect_identical(dt$recoveryRule[dt$type == "seismic"], "fixedAge:10@yearOn")
  expect_identical(dt$class[dt$type == "seismic"], "linear")
  expect_identical(dt$metricGroup[dt$type == "seismic"], "human")
  expect_identical(dt$evidence[dt$type == "seismic"], shipped$evidence[shipped$type == "seismic"])
  expect_identical(nrow(dt), nrow(shipped))
  # A column that is listed overrides on every row, NA included.
  # Start from a known non-missing recoveryRule on two types.
  base <- data.table::copy(shipped)
  base$recoveryRule[base$type %in% c("seismic", "trail")] <- "fixedAge:20@closed"
  keep <- applyOverrides("disturbanceTypes", base, data.frame(
    type = "seismic", evidence = "changed"))
  expect_identical(keep$recoveryRule[keep$type == "seismic"], "fixedAge:20@closed")
  clear <- applyOverrides("disturbanceTypes", base, data.frame(
    type = "seismic", recoveryRule = NA_character_))
  expect_true(is.na(clear$recoveryRule[clear$type == "seismic"]))
  expect_identical(clear$recoveryRule[clear$type == "trail"], "fixedAge:20@closed")
  both <- applyOverrides("disturbanceTypes", base, data.frame(
    type = c("seismic", "trail"), recoveryRule = c("fixedAge:10@yearOn", NA)))
  expect_true(is.na(both$recoveryRule[both$type == "trail"]))
  expect_identical(both$recoveryRule[both$type == "seismic"], "fixedAge:10@yearOn")
  # Key columns are required; a new key needs every column.
  expect_error(registry("disturbanceTypes", overrides = data.frame(recoveryRule = "fixedAge:10@yearOn")),
               "key")
  expect_error(registry("disturbanceTypes", overrides = data.frame(type = "newType",
                                                                    class = "linear")),
               "newType.*columns|columns.*newType")
  expect_error(registry("disturbanceTypes", overrides = data.frame(type = "seismic",
                                                                    noSuchColumn = 1)),
               "columns")
  expect_error(registry("disturbanceTypes", overrides = data.frame(
    type = c("seismic", "seismic"), recoveryRule = "fixedAge:10@yearOn")), "duplicate")
})

test_that("metricGroup is validated", {
  d <- data.table::copy(registry("disturbanceTypes"))
  d$metricGroup[1] <- "wind"
  expect_error(validateRegistry("disturbanceTypes", d), "metricGroup")
  d$metricGroup[1] <- NA_character_
  expect_error(validateRegistry("disturbanceTypes", d), "metricGroup")
})

fcRows <- function(variant = "plan", framework = "bathurstCLDF") {
  data.table::data.table(
    run = "t", scenario = "t", replicate = 1L, year = 2019L, framework = framework,
    variant = variant, herd = NA_character_, unit = "Area 2", type = NA_character_,
    metric = "totalDisturbanceKm2", value = 100, units = "km2",
    tier = NA_character_, calibrated = NA)
}
# The shipped registry with the Bathurst method set (un)verified.
bathurstFw <- function(verified) {
  fw <- data.table::copy(registry("frameworks"))
  fw$methodVerified[fw$framework == "bathurstCLDF"] <- verified
  fw
}

test_that("calibrated needs a verified method, the plan variant and a reference run", {
  # Only the Bathurst plan method is checked against its document so far.
  shipped <- registry("frameworks")
  expect_identical(shipped$framework[shipped$methodVerified], "bathurstCLDF")
  expect_true(assignTier(fcRows(), role = "reference")$calibrated)
  expect_false(assignTier(fcRows())$calibrated)
  fw <- bathurstFw(TRUE)
  expect_false(assignTier(fcRows(), frameworks = fw, role = "forecast")$calibrated)
  expect_false(assignTier(fcRows(), frameworks = fw)$calibrated)
  expect_true(assignTier(fcRows(), frameworks = fw, role = "reference")$calibrated)
  # Unverified: never calibrated.
  expect_false(assignTier(fcRows(), frameworks = bathurstFw(FALSE),
                          role = "reference")$calibrated)
  expect_error(assignTier(fcRows(), role = "other"), "role")
  # Plan only: a verified child variant is still not calibrated.
  child <- rbind(fw, data.table::data.table(
    framework = "bathurstCLDF", variant = "wider", parentVariant = "plan",
    metric = NA_character_, bufferRule = NA_character_, mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = TRUE, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  out <- assignTier(rbind(fcRows(), fcRows("wider")), frameworks = child, role = "reference")
  expect_identical(out$calibrated, c(TRUE, FALSE))
})

test_that("streamSeed registers stream codes and withStream restores the RNG", {
  expect_identical(streamSeed(1001, "zoi"), 100101L)
  expect_identical(streamSeed(1001, "accessBand"), 100102L)
  expect_error(streamSeed(1001, "nope"), "stream")
  expect_error(streamSeed(.Machine$integer.max, "zoi"), "integer")
  expect_error(streamSeed(2000999, "accessBand"), NA)
  set.seed(42)
  before <- .Random.seed
  a <- withStream(7, stats::runif(2))
  expect_identical(.Random.seed, before)
  b <- withStream(7, stats::runif(2))
  expect_identical(a, b)
  expect_false(identical(a, withStream(8, stats::runif(2))))
})

test_that("unitSets: one effective table is validated for both checks", {
  fu <- registry("frameworkUnits")
  bad <- data.table::data.table(unitSet = c(registry("unitSets")$unitSet, "madeUp"))
  expect_error(validateRegistry("frameworkUnits", fu, unitSets = bad), "unitSets")
  expect_error(assignTier(fcRows(), unitSets = bad), "unitSets")
  # NULL behaves like the default, for both checks.
  uni <- data.table::data.table(unitSet = "cldfRAA", unit = "Area 2",
                                framework = "bathurstCLDF")
  expect_identical(assignTier(fcRows(), units = uni, unitSets = NULL),
                   assignTier(fcRows(), units = uni))
})
