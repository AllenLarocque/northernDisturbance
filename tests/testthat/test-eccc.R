# ECCC boreal framework (percent disturbed: human + uniform 500 m buffer, fire
# in a 40-year window, union). Small in-memory fixtures in ESRI:102002; no
# network. Tests of the adapter supply their own eccc typeMaps rows.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
ecccMaps <- function() {
  rbind(registry("typeMaps"), data.table::data.table(
    sourceFamily = "eccc", sourceType = c("RoadX", "MineX"),
    type = c("allSeasonRoad", "mineActive"), defersToCodeClass = NA_character_,
    source = NA_character_, evidence = "test fixture"))
}
linesFx <- function() {
  v <- terra::vect(c("LINESTRING (4000 5000, 5000 5000)",
                     "LINESTRING (0 0, 100 0)"), crs = crs)
  v$OBJECTID <- c(1L, 2L)
  v$Class <- c("RoadX", "RoadX")
  v$HDYR <- "2020"
  v$Year_added <- c(1999L, NA)
  v
}
polysFx <- function() {
  v <- terra::vect(rect(0, 0, 100, 100), crs = crs)
  v$OBJECTID <- 7L
  v$Class <- "MineX"
  v$Year_added <- 2005L
  v$HDYR <- "2020"
  v
}
fireFx <- function(field = "FIRE_YR_PD", values = c("1985-1989", "2001-2024")) {
  v <- terra::vect(c(rect(0, 0, 10, 10), rect(20, 0, 30, 10)), crs = crs)
  v$OBJECTID <- c(5L, 6L)
  v[[field]] <- values
  v
}

test_that("adaptECCC: human features get active status, Class types and years", {
  out <- adaptECCC(lines = linesFx(), polys = polysFx(), maps = ecccMaps())
  a <- out$features$attr
  expect_s3_class(out$features, "disturbanceFeatures")
  expect_setequal(a$featureID, c("ecccHumanLines:1", "ecccHumanLines:2",
                                 "ecccHumanPolys:7"))
  expect_true(all(a$status == "active"))
  expect_identical(a$type[a$featureID == "ecccHumanLines:1"], "allSeasonRoad")
  expect_identical(a$type[a$featureID == "ecccHumanPolys:7"], "mineActive")
  # Year_added where present, else HDYR, the year of the mapping.
  expect_identical(a$yearOn[a$featureID == "ecccHumanPolys:7"], 2005L)
  expect_identical(a$yearOn[a$featureID == "ecccHumanLines:1"], 1999L)
  expect_identical(a$yearOn[a$featureID == "ecccHumanLines:2"], 2020L)
  expect_identical(unique(a$sourceType[a$source == "ecccHumanLines"]), "RoadX")
  expect_identical(nrow(out$overrides), 0L)
  expect_identical(names(out$overrides), names(northernDisturbance:::emptyOverrides()))
})

test_that("adaptECCC: layer 103 is a fireSnapshot at the vintage; layer 109 is annual fire", {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFire40", `:=`(coverageStart = 1985, coverageEnd = 2024)]
  a <- adaptECCC(fire = fireFx(), maps = ecccMaps(), sources = s)$features$attr
  expect_true(all(a$type == "fireSnapshot" & a$status == "active"))
  expect_identical(a$yearOn, c(2024L, 2024L))
  expect_identical(a$sourceDate[order(a$featureID)], c("1985-1989", "2001-2024"))
  expect_true(all(a$source == "ecccFire40"))
  h <- adaptECCCFireHistory(fireFx("YEAR", c(1970, 2015)), s)$features$attr
  expect_identical(h$yearOn[order(h$featureID)], c(1970L, 2015L))
  expect_true(all(h$source == "ecccFireHistory" & h$type == "fire"))
  expect_error(adaptECCC(fire = fireFx("OTHER", c("1", "2")), fireYearField = "OTHER",
                         maps = ecccMaps(), sources = s), "fire year field")
  expect_error(adaptECCC(fire = fireFx("YEAR", c(1970, 2015)), fireYearField = "YEAR",
                         maps = ecccMaps(), sources = s), "adaptECCCFireHistory")
})

test_that("adaptECCC stops on unmapped labels, missing fields and no input", {
  l <- linesFx()
  l$Class <- c("RoadX", "Weird")
  expect_error(adaptECCC(lines = l, maps = ecccMaps()), "unmapped source labels.*Weird")
  l <- linesFx()
  l$HDYR <- NULL
  expect_error(adaptECCC(lines = l, maps = ecccMaps()), "missing fields: HDYR")
  expect_error(adaptECCC(maps = ecccMaps()), "at least one")
  l <- linesFx()
  l$OBJECTID <- NULL
  expect_error(adaptECCC(lines = l, maps = ecccMaps()), "OBJECTID")
})

# Hand-computed fixture: a 10 x 10 km unit; a 1 km line (4000..5000, y 5000)
# buffered 500 m = 1 km x 1 km + a full disc of r 500 = 1,785,398 m2; a fire
# square 5000..7000 x 4000..6000 = 4,000,000 m2 that covers the line's right
# half-disc (392,699 m2). Union = 5,392,699 m2.
eccc <- function(fireYearOn = 2019L, line = TRUE) {
  x <- newFeatures()
  id <- character(0)
  if (line) {
    g <- terra::vect("LINESTRING (4000 5000, 5000 5000)", crs = crs)
    g$featureID <- "h1"
    x <- addFeatures(x, data.frame(featureID = "h1", type = "allSeasonRoad",
                                   status = "active", widthM = 0, yearOn = 2000L,
                                   origin = "observed", source = "ecccHumanLines"), g)
  }
  g <- terra::vect(rect(5000, 4000, 7000, 6000), crs = crs)
  g$featureID <- "f1"
  addFeatures(x, data.frame(featureID = "f1", type = "fire", status = "active",
                            yearOn = fireYearOn, origin = "observed",
                            source = "ecccFireHistory"), g)
}
zonesFor <- function(x, year = 2019L) {
  buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = year,
                 sources = fireTestSources())
}
unit10 <- function() {
  u <- terra::vect(rect(0, 0, 1e4, 1e4), crs = crs)
  u$unit <- "NT1"
  u
}

test_that("fire window: yearOn y-40 is out, y-39 and y are in, y+1 is out", {
  fireArea <- function(yr, year = 2019L) {
    z <- zonesFor(eccc(yr, line = FALSE), year)
    if (nrow(z)) sum(z$area_m2[z$type == "fire"]) else 0
  }
  expect_equal(fireArea(2019L - 40L), 0)
  expect_equal(fireArea(2019L - 39L), 4e6)
  expect_equal(fireArea(2019L), 4e6)
  expect_equal(fireArea(2020L), 0)
  x <- eccc(NA_integer_, line = FALSE)
  expect_error(zonesFor(x), "fire.*yearOn")
  expect_error(buildInfluence(eccc(), framework = "ecccBoreal", variant = "plan",
                              sources = fireTestSources()), "year")
})

test_that("fire is unbuffered and overlaps human zones; human is buffered 500 m", {
  z <- zonesFor(eccc())
  expect_setequal(z$type, c("allSeasonRoad", "fire"))
  expect_equal(z$area_m2[z$type == "fire"], 4e6, tolerance = 1e-6)
  expect_equal(z$area_m2[z$type == "allSeasonRoad"], 1e6 + pi * 500^2, tolerance = 1e-3)
})

test_that("unitMetrics percentDisturbed: human, fire and union percentages", {
  out <- unitMetrics(zonesFor(eccc()), unit10(), "ecccBoreal", "plan", 2019L, "t")
  expect_identical(names(out), c("run", "scenario", "replicate", "year", "framework",
                                 "variant", "herd", "unit", "type", "metric", "value",
                                 "units", "tier", "calibrated"))
  expect_identical(out$metric, c("humanDisturbedPct", "fireDisturbedPct",
                                 "totalDisturbedPct"))
  expect_true(all(out$units == "pct") && all(is.na(out$type)) && all(out$unit == "NT1"))
  human <- 1e6 + pi * 500^2
  union <- human + 4e6 - pi * 500^2 / 2
  expect_equal(out$value, c(human, 4e6, union) / 1e8 * 100, tolerance = 1e-3)
})

test_that("unitMetrics percentDisturbed: no zones gives 0 percent; unit sets the denominator", {
  z <- zonesFor(eccc(2019L - 40L, line = FALSE))
  out <- unitMetrics(z, unit10(), "ecccBoreal", "plan", 2019L, "t")
  expect_equal(out$value, c(0, 0, 0))
  # Fire only, in a 4 x 4 km unit: the 2 x 2 km corner of the fire is inside.
  u <- terra::vect(rect(4000, 4000, 8000, 8000), crs = crs)
  u$unit <- "S"
  out <- unitMetrics(zonesFor(eccc(line = FALSE)), u, "ecccBoreal", "plan", 2019L, "t")
  expect_equal(out$value[out$metric == "fireDisturbedPct"], 4e6 / 16e6 * 100)
})

test_that("existing CLDF unitMetrics rows are unchanged by the metric dispatch", {
  z <- terra::vect(rect(1e4, 1e4, 2e4, 2e4), crs = crs)
  terra::values(z) <- data.frame(type = "settlement", priority = 1, zoiUsedM = 0,
                                 area_m2 = 1e8)
  u <- terra::vect(rect(0, 0, 1e5, 1e5), crs = crs)
  u$unit <- "A"
  out <- unitMetrics(z, u, "bathurstCLDF", "plan", 2019L, "t")
  expect_identical(out$metric, c("totalDisturbanceKm2", "typeContributionKm2"))
})

planRowsEccc <- function(value, metric = "totalDisturbedPct", unit = "NT1") {
  data.table::data.table(
    run = "t", scenario = "t", replicate = 1L, year = 2019L, framework = "ecccBoreal",
    variant = "plan", herd = NA_character_, unit = unit, type = NA_character_,
    metric = metric, value = value, units = "pct", tier = NA_character_,
    calibrated = NA)
}

test_that("assignTier: 35 percent is Meets, 35.01 is Below; other metrics are not tiered", {
  out <- assignTier(planRowsEccc(c(0, 35, 35.01, 100)))
  expect_identical(out$tier, c("Meets", "Meets", "Below", "Below"))
  # Shipped methodVerified is FALSE, and a forecast is never calibrated.
  expect_false(any(out$calibrated))
  fw <- data.table::copy(registry("frameworks"))
  fw$methodVerified[fw$framework == "ecccBoreal"] <- TRUE
  expect_true(all(assignTier(planRowsEccc(c(0, 35)), frameworks = fw,
                             role = "reference")$calibrated))
  expect_false(any(assignTier(planRowsEccc(c(0, 35)), frameworks = fw)$calibrated))
  out <- assignTier(planRowsEccc(c(10, 10), metric = c("humanDisturbedPct",
                                                       "fireDisturbedPct")))
  expect_true(all(is.na(out$tier)))
  expect_error(assignTier(planRowsEccc(10, unit = "NT9")), "no thresholds.*NT9")
})

test_that("shipped registries: ECCC rows and the thresholds metric column", {
  th <- registry("thresholds")
  expect_identical(names(th)[1:4], c("framework", "unit", "metric", "tier"))
  expect_true(all(th$metric[th$framework == "bathurstCLDF"] == "totalDisturbanceKm2"))
  nt1 <- th[th$framework == "ecccBoreal"][order(tierOrder)]
  expect_identical(nt1$tier, c("Meets", "Below"))
  expect_identical(nt1$metric, rep("totalDisturbedPct", 2))
  expect_identical(c(nt1$lower, nt1$upper), c(0, 35, 35, Inf))
  expect_identical(nt1$upperInclusive, c(TRUE, FALSE))
  s <- registry("sources")
  ids <- c(ecccNT1Range = 96, ecccNT1Regions = 97, ecccHumanLines = 181,
           ecccHumanPolys = 182, ecccFire40 = 103, ecccFireHistory = 109)
  for (k in names(ids)) {
    expect_match(s$url[s$sourceKey == k],
                 paste0("/BiologicEcologic_LCC/MapServer/", ids[[k]], "$"), info = k)
  }
  sa <- registry("studyAreas")[studyArea == "nt1Boreal"]
  expect_identical(c(sa$extentSource, sa$unitSets, sa$resM),
                   c("ecccNT1Range", "nt1Range|nt1Regions", "250"))
  us <- registry("unitSets")[unitSet == "nt1Regions"]
  expect_identical(c(us$unitsSource, us$unitField), c("ecccNT1Regions", "REGION"))
  fw <- registry("frameworks")[framework == "ecccBoreal" & variant == "plan"]
  expect_identical(c(fw$variant, fw$metric, fw$bufferRule, fw$mergeRule, fw$fireTreatment),
                   c("plan", "percentDisturbed", "uniform:500", "unionFire", "merged:40"))
  expect_identical(registry("disturbanceTypes")[type == "fire"]$class, "natural")
  r <- resolveZoiRules("ecccBoreal", "plan")
  expect_identical(r$zoiM[r$type == "fire"], 0)
  expect_true(all(r$zoiM[!r$type %in% c("fire", "fireSnapshot")] == 500))
  expect_gt(nrow(registry("typeMaps")[sourceFamily == "eccc"]), 0L)
})

test_that("frameworks registry rejects a bad fireTreatment", {
  fw <- registry("frameworks")
  fw$fireTreatment[fw$framework == "ecccBoreal"] <- "merged:forty"
  expect_error(validateRegistry("frameworks", fw), "fireTreatment")
})

test_that("ecccReferenceMetrics reads BHDpct, FFPpct and TDISTpct per unit", {
  u <- terra::vect(c(rect(0, 0, 10, 10), rect(20, 0, 30, 10)), crs = crs)
  u$REGION <- c("NT1", "SB")
  u$BHDpct <- c(12.5, 30)
  u$FFPpct <- c(8, 1)
  u$TDISTpct <- c(19, 31)
  out <- ecccReferenceMetrics(u, "REGION")
  expect_s3_class(out, "data.table")
  expect_identical(names(out), c("unit", "humanDisturbedPct", "fireDisturbedPct",
                                 "totalDisturbedPct"))
  expect_identical(out$unit, c("NT1", "SB"))
  expect_equal(out$humanDisturbedPct, c(12.5, 30))
  expect_equal(out$fireDisturbedPct, c(8, 1))
  expect_equal(out$totalDisturbedPct, c(19, 31))
  v <- u
  v$BHDpct <- NULL
  expect_error(ecccReferenceMetrics(v, "REGION"), "BHDpct")
  v <- u
  v$REGION <- c("NT1", "NT1")
  expect_error(ecccReferenceMetrics(v, "REGION"), "duplicate")
})

test_that("adaptECCC: yearOn falls back to HDYR per feature where Year_added is NA", {
  p <- terra::vect(c(rect(0, 0, 100, 100), rect(200, 0, 300, 100)), crs = crs)
  p$OBJECTID <- c(1L, 2L)
  p$Class <- "MineX"
  p$Year_added <- c(NA, 2005L)
  p$HDYR <- 2020L
  a <- adaptECCC(polys = p, maps = ecccMaps())$features$attr
  expect_identical(a$yearOn[order(a$featureID)], c(2020L, 2005L))
  # No Year_added in the layer: every feature has the year of the mapping.
  p$Year_added <- NULL
  a <- adaptECCC(polys = p, maps = ecccMaps())$features$attr
  expect_identical(a$yearOn[order(a$featureID)], c(2020L, 2020L))
})

test_that("uniform:M must equal the rules' zone width; rule formats are checked", {
  rules <- registry("zoiRules")
  rules$zoiM[rules$framework == "ecccBoreal" & rules$type == "allSeasonRoad"] <- 400
  expect_error(buildInfluence(eccc(), rules = rules, framework = "ecccBoreal",
                              variant = "plan", year = 2019L,
                              sources = fireTestSources()),
               "uniform:500.*must be 500.*allSeasonRoad.*400 m")
  fw <- registry("frameworks")
  for (v in c("uniform:", "uniform:0", "uniform:-5", "uniform:abc", "other")) {
    b <- data.table::copy(fw)
    b$bufferRule[b$framework == "ecccBoreal"] <- v
    expect_error(validateRegistry("frameworks", b), "bufferRule", info = v)
  }
  b <- data.table::copy(fw)
  b$mergeRule[b$framework == "ecccBoreal"] <- "unionfire"
  expect_error(validateRegistry("frameworks", b), "mergeRule")
  expect_invisible(validateRegistry("frameworks", fw))
})
