# Derived feature status: statusAt() and the dated transitions table.
# Small in-memory fixtures in ESRI:102002; no network.
stCrs <- "ESRI:102002"
stSq <- function(x0, s = 500) {
  sprintf("POLYGON ((%s 0, %s 0, %s %s, %s %s, %s 0))", x0, x0 + s, x0 + s, s, x0, s, x0)
}
# One square feature per element, 100 km apart (zones never overlap), IDs s1, s2, ...
stFeats <- function(type, yearOn = NA_integer_, status = "active", origin = "observed",
                    yearOff = NA_integer_, source = NA_character_, yearBasis = NA_character_) {
  n <- length(type)
  id <- paste0("s", seq_len(n))
  attr <- data.frame(featureID = id, type = type,
                     status = rep(status, length.out = n),
                     yearOn = rep(as.integer(yearOn), length.out = n),
                     yearOff = rep(as.integer(yearOff), length.out = n),
                     origin = rep(origin, length.out = n),
                     source = rep(as.character(source), length.out = n),
                     yearBasis = rep(as.character(yearBasis), length.out = n),
                     stringsAsFactors = FALSE)
  g <- terra::vect(vapply(seq_len(n), function(i) stSq((i - 1) * 1e5), ""), crs = stCrs)
  g$featureID <- id
  addFeatures(newFeatures(), attr, g)
}
stTypes <- function(...) registry("disturbanceTypes", data.frame(..., stringsAsFactors = FALSE))
stRow <- function(s, id = "s1") s[s$featureID == id]
stArea <- function(zoi) {
  sum(terra::expanse(terra::buffer(terra::vect(stSq(0), crs = stCrs), zoi, quadsegs = 30L),
                     unit = "m", transform = FALSE))
}

test_that("fixedAge@yearOn recovers exactly N years after entry; stored values untouched", {
  x <- stFeats("allSeasonRoad", yearOn = 2019L)
  tp <- stTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:3@yearOn")
  before <- data.table::copy(x$attr)
  s21 <- statusAt(x, 2021L, tp)
  s22 <- statusAt(x, 2022L, tp)
  expect_identical(names(s22), c("featureID", "present", "status", "type", "entryYear",
                                 "closedYear", "recovery", "recoveredYear", "clockStarted"))
  expect_identical(s21$status, "active")
  expect_identical(s22$status, "recovered")
  expect_identical(s21$recoveredYear, 2022L)
  expect_identical(s22$recoveredYear, 2022L)
  expect_identical(s22$entryYear, 2019L)
  expect_true(s22$clockStarted)
  expect_equal(c(s21$recovery, s22$recovery), c(0, 1))
  # Pure: the object is unchanged, yearOff included, and an earlier evaluation
  # (an "ageing event") changes nothing.
  expect_identical(x$attr, before)
  expect_true(is.na(x$attr$yearOff))
  expect_identical(statusAt(stFeats("allSeasonRoad", yearOn = 2019L), 2022L, tp), s22)
  # linear: in proportion, capped at 1.
  tl <- stTypes(type = "allSeasonRoad", recoveryRule = "linear:40@yearOn")
  y <- stFeats("allSeasonRoad", yearOn = 2000L)
  expect_equal(statusAt(y, 2010L, tl)$recovery, 0.25)
  expect_identical(statusAt(y, 2010L, tl)$status, "active")
  expect_identical(statusAt(y, 2040L, tl)$status, "recovered")
  expect_equal(statusAt(y, 2100L, tl)$recovery, 1)
})

test_that("fixedAge@closed: no recovery while active; each closure restarts the clock", {
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  tp <- stTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:20@closed")
  s <- statusAt(x, 2100L, tp)
  expect_identical(s$status, "active")
  expect_true(is.na(s$recoveredYear))
  expect_true(is.na(s$closedYear))
  expect_true(is.na(s$clockStarted))
  y <- setStatus(x, "s1", "inactive", 2010L, source = "test")
  expect_identical(statusAt(y, 2009L, tp)$status, "active")
  s <- statusAt(y, 2029L, tp)
  expect_identical(s$status, "inactive")
  expect_identical(s$closedYear, 2010L)
  expect_identical(s$recoveredYear, 2030L)
  expect_identical(statusAt(y, 2030L, tp)$status, "recovered")
  z <- setStatus(y, "s1", "active", 2015L, source = "test")
  z <- setStatus(z, "s1", "inactive", 2020L, source = "test")
  s <- statusAt(z, 2016L, tp)
  expect_identical(s$status, "active")
  expect_true(is.na(s$closedYear))
  expect_identical(statusAt(z, 2030L, tp)$status, "inactive")
  s <- statusAt(z, 2039L, tp)
  expect_identical(s$closedYear, 2020L)
  expect_identical(s$recoveredYear, 2040L)
  expect_identical(statusAt(z, 2040L, tp)$status, "recovered")
})

test_that("inUse = FALSE types: inactive from entry, unknown closure; type transitions close", {
  dt <- registry("disturbanceTypes")
  expect_true(is.logical(dt$inUse) && !anyNA(dt$inUse))
  expect_setequal(dt$type[!dt$inUse], c("mineClosed", "remediation"))
  expect_true(all(is.na(dt$operatingLife)))
  expect_true(all(is.na(dt$recoveryRule)))
  tp <- stTypes(type = c("mineActive", "mineClosed"),
                recoveryRule = c("fixedAge:10@closed", "fixedAge:10@closed"))
  x <- stFeats(c("mineClosed", "mineActive"), yearOn = 1998L, status = c("active", "inactive"))
  s <- statusAt(x, 2100L, tp)
  expect_identical(s$status, c("inactive", "inactive"))
  expect_identical(s$type, c("mineClosed", "mineActive"))
  expect_true(all(is.na(s$closedYear)))
  expect_identical(s$clockStarted, c(FALSE, FALSE))
  expect_true(all(is.na(s$recoveredYear)))
  expect_identical(sum(!s$clockStarted, na.rm = TRUE), 2L)
  m <- setStatus(stFeats("mineActive", yearOn = 1998L), "s1", "inactive", 2005L,
                 type = "mineClosed", source = "test")
  expect_identical(statusAt(m, 2004L, tp)$type, "mineActive")
  s <- statusAt(m, 2014L, tp)
  expect_identical(s$type, "mineClosed")
  expect_identical(s$status, "inactive")
  expect_identical(s$closedYear, 2005L)
  expect_identical(s$recoveredYear, 2015L)
  expect_identical(statusAt(m, 2015L, tp)$status, "recovered")
  # A transition into an inUse = FALSE type that says active is refused (it
  # would read inactive); see fix1-2.
  expect_error(setStatus(stFeats("mineActive", yearOn = 1998L), "s1", "active", 2005L,
                         type = "mineClosed", source = "test"), "needs type =")
})

test_that("setStatus appends dated transitions and refuses impossible histories", {
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  expect_identical(nrow(x$transitions), 0L)
  expect_identical(names(x$transitions), c("featureID", "year", "status", "type", "source"))
  expect_error(setStatus(x, "s1", "recovered", 2020L, source = "test"), "recovered")
  r <- setStatus(x, "s1", "removed", 2020L, source = "test")
  # It never sets yearOff or the baseline status.
  expect_true(is.na(r$attr$yearOff))
  expect_identical(r$attr$status, "active")
  expect_identical(r$transitions$year, 2020L)
  expect_true(stRow(statusAt(r, 2019L))$present)
  s <- statusAt(r, 2020L)
  expect_false(s$present)
  expect_identical(s$status, "removed")
  # No resurrection.
  expect_error(setStatus(r, "s1", "active", 2025L, source = "test"), "removed")
  expect_error(setStatus(x, "s1", "inactive", 2030L, source = "test") |>
                 setStatus("s1", "removed", 2020L, source = "test"), "removed")
  # Identical retry: one row. Conflicting same-year transitions: error.
  expect_identical(nrow(setStatus(r, "s1", "removed", 2020L, source = "test")$transitions), 1L)
  expect_error(setStatus(r, "s1", "inactive", 2020L, source = "test"), "one year|same year")
  # Before entry, after an observed yearOff, unknown source, bad years.
  expect_error(setStatus(x, "s1", "inactive", 1990L, source = "test"), "before")
  ob <- stFeats("allSeasonRoad", yearOn = 2000L, yearOff = 2010L)
  expect_error(setStatus(ob, "s1", "inactive", 2012L, source = "test"), "yearOff")
  expect_error(setStatus(x, "s1", "inactive", 2010L), "source")
  expect_error(setStatus(x, "s1", "inactive", Inf, source = "test"), "year")
  expect_error(setStatus(x, "s1", "inactive", 3e9, source = "test"), "year")
  expect_error(setStatus(x, "s9", "inactive", 2010L, source = "test"), "s9")
  # The input is not modified.
  expect_identical(nrow(x$transitions), 0L)
})

test_that("operatingLife: simulated features expire; explicit transitions take precedence", {
  tp <- stTypes(type = c("mineActive", "mineClosed"),
                operatingLife = c("fixedLife:20>mineClosed", NA),
                recoveryRule = c(NA, "fixedAge:10@closed"))
  x <- stFeats(c("mineActive", "mineActive"), yearOn = 2025L,
               origin = c("simulated", "observed"))
  s44 <- statusAt(x, 2044L, tp)
  s45 <- statusAt(x, 2045L, tp)
  expect_identical(stRow(s44)$status, "active")
  expect_identical(stRow(s44)$type, "mineActive")
  expect_identical(stRow(s45)$status, "inactive")
  expect_identical(stRow(s45)$type, "mineClosed")
  expect_identical(stRow(s45)$closedYear, 2045L)
  expect_identical(stRow(s45)$recoveredYear, 2055L)
  expect_identical(stRow(statusAt(x, 2054L, tp))$status, "inactive")
  expect_identical(stRow(statusAt(x, 2055L, tp))$status, "recovered")
  # An observed feature of the same type is unaffected.
  expect_identical(stRow(s45, "s2")$status, "active")
  expect_identical(stRow(s45, "s2")$type, "mineActive")
  # 14 km mineActive rule in 2044, 5 km mineClosed rule in 2045.
  one <- queryFeatures(x, featureID = "s1")
  z44 <- buildInfluence(one, framework = "bathurstCLDF", variant = "plan", year = 2044L,
                        types = tp)
  z45 <- buildInfluence(one, framework = "bathurstCLDF", variant = "plan", year = 2045L,
                        types = tp)
  expect_identical(z44$type, "mineActive")
  expect_equal(z44$zoiUsedM, 14000)
  expect_equal(z44$area_m2, stArea(14000), tolerance = 1e-6)
  expect_identical(z45$type, "mineClosed")
  expect_equal(z45$zoiUsedM, 5000)
  expect_equal(z45$area_m2, stArea(5000), tolerance = 1e-6)
  # A reactivation in the expiry year is applied after the expiry and wins; no
  # further expiry is derived.
  re <- setStatus(x, "s1", "active", 2045L, type = "mineActive", source = "test")
  for (yr in c(2045L, 2065L, 2100L)) {
    s <- stRow(statusAt(re, yr, tp))
    expect_identical(c(s$status, s$type), c("active", "mineActive"))
  }
  # An explicit inactive before the expiry year cancels it.
  off <- setStatus(x, "s1", "inactive", 2030L, source = "test")
  s <- stRow(statusAt(off, 2050L, tp))
  expect_identical(c(s$status, s$type), c("inactive", "mineActive"))
  expect_identical(s$closedYear, 2030L)
  # A transition before expiry that is neither inactive, removed nor a type
  # change leaves it in place.
  keep <- setStatus(x, "s1", "active", 2030L, source = "test")
  expect_identical(stRow(statusAt(keep, 2045L, tp))$type, "mineClosed")
  # Expiry without a new type: inactive, same type.
  t2 <- stTypes(type = "mineActive", operatingLife = "fixedLife:5")
  s <- stRow(statusAt(x, 2030L, t2))
  expect_identical(c(s$status, s$type), c("inactive", "mineActive"))
  expect_identical(s$closedYear, 2030L)
  # A simulated feature loaded proposed enters when it becomes active.
  p <- setStatus(stFeats("mineActive", status = "proposed", origin = "simulated"), "s1",
                 "active", 2030L, source = "test")
  expect_identical(stRow(statusAt(p, 2029L, tp))$status, "proposed")
  expect_true(is.na(stRow(statusAt(p, 2029L, tp))$entryYear))
  expect_identical(stRow(statusAt(p, 2049L, tp))$entryYear, 2030L)
  expect_identical(stRow(statusAt(p, 2049L, tp))$type, "mineActive")
  expect_identical(stRow(statusAt(p, 2050L, tp))$type, "mineClosed")
})

test_that("operatingLife grammar and registry checks", {
  expect_error(stTypes(type = "mineActive", operatingLife = "fixedLife:0"), "operatingLife")
  expect_error(stTypes(type = "mineActive", operatingLife = "fixedLife:20>"), "operatingLife")
  expect_error(stTypes(type = "mineActive", operatingLife = "fixedLife:20>noSuchType"),
               "noSuchType")
  expect_error(stTypes(type = "mineActive", operatingLife = "life:20"), "operatingLife")
  expect_error(stTypes(type = "mineActive", inUse = NA), "inUse")
  expect_no_error(stTypes(type = "mineActive", operatingLife = "fixedLife:20>mineClosed"))
})

test_that("parseRecoveryRule needs the @yearOn or @closed suffix", {
  expect_identical(parseRecoveryRule("fixedAge:20@closed"),
                   list(kind = "fixedAge", years = 20L, anchor = "closed"))
  expect_identical(parseRecoveryRule("linear:30@yearOn"),
                   list(kind = "linear", years = 30L, anchor = "yearOn"))
  expect_identical(parseRecoveryRule(NA_character_),
                   list(kind = "none", years = NA_integer_, anchor = NA_character_))
  expect_identical(parseRecoveryRule(""),
                   list(kind = "none", years = NA_integer_, anchor = NA_character_))
  for (bad in c("fixedAge:20", "linear:30", "fixedAge:20@", "fixedAge:20@entry",
                "linear:0@yearOn", "linear:2.5@yearOn", "exp:10@yearOn")) {
    expect_error(parseRecoveryRule(bad), bad, fixed = TRUE)
  }
  expect_error(stTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:20"), "recoveryRule")
})

test_that("an ECCC mineClosed feature counts under ecccBoreal/plan", {
  plan <- registry("zoiRules")
  plan <- plan[plan$variant == "plan"]
  expect_true(all(plan$countsStatus %in% c("active|inactive|recovered", "none")))
  # In the boreal frameworks only ILC trails and cutlines never count.
  expect_setequal(plan[framework != "bathurstCLDF" & countsStatus == "none"]$type,
                  c("trail", "ilcCodeSL"))
  g <- terra::vect(stSq(0), crs = stCrs)
  g$featureID <- "h1"
  x <- addFeatures(newFeatures(), data.frame(
    featureID = "h1", type = "mineClosed", status = "active", yearOn = 2000L,
    origin = "observed", source = "ecccHumanPolys"), g)
  expect_identical(statusAt(x, 2020L)$status, "inactive")
  z <- buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = 2020L,
                      sources = fireTestSources())
  expect_identical(z$type, "mineClosed")
  expect_equal(z$area_m2, stArea(500), tolerance = 1e-6)
})

test_that("unknown entry year: an @yearOn clock never starts", {
  x <- stFeats("settlement", origin = "observed", source = "cldfFootprint")
  tp <- stTypes(type = "settlement", recoveryRule = "fixedAge:5@yearOn")
  s <- statusAt(x, 2100L, tp)
  expect_true(is.na(s$entryYear))
  expect_false(s$clockStarted)
  expect_identical(s$status, "active")
  expect_true(is.na(s$recoveredYear))
})

test_that("fire is evaluated at the fire year, human features at the report year", {
  fire <- stFeats(c("fire", "fire", "fireSnapshot", "allSeasonRoad", "allSeasonRoad"),
                  yearOn = c(2018L, 2022L, 2024L, 2022L, 2010L),
                  source = c("ecccFireHistory", "ecccFireHistory", "ecccFire40",
                             "ecccHumanPolys", "ecccHumanPolys"),
                  yearBasis = c("onset", "onset", "vintage", "onset", "onset"))
  expect_true(all(statusAt(fire, 2024L)$present))
  expect_identical(statusAt(fire, 2020L)$present, c(TRUE, FALSE, FALSE, FALSE, TRUE))
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFire40", `:=`(coverageStart = 1985, coverageEnd = 2024)]
  s[sourceKey == "ecccFireHistory", `:=`(coverageStart = 1985, coverageEnd = 2024)]
  annual <- queryFeatures(fire, featureID = c("s1", "s2", "s4", "s5"))
  z <- buildInfluence(annual, framework = "ecccBoreal", variant = "plan", year = 2020L,
                      fireYear = 2024L, sources = s)
  expect_equal(sum(z$area_m2[z$type == "fire"]), 2 * 500^2, tolerance = 1e-6)
  # The 2022 road is not there in 2020; the 2010 road is.
  expect_equal(sum(z$area_m2[z$type == "allSeasonRoad"]), stArea(500), tolerance = 1e-6)
  snap <- queryFeatures(fire, featureID = c("s3", "s4", "s5"))
  z <- buildInfluence(snap, framework = "ecccBoreal", variant = "plan", year = 2020L,
                      fireYear = 2024L, sources = s)
  expect_equal(sum(z$area_m2[z$type == "fireSnapshot"]), 500^2, tolerance = 1e-6)
  expect_equal(sum(z$area_m2[z$type == "allSeasonRoad"]), stArea(500), tolerance = 1e-6)
})

test_that("a legacy object upgrades, gives the same metrics, and keeps no derived status", {
  x <- stFeats(c("settlement", "mineActive"), yearOn = c(2000L, 2001L))
  phase1 <- c("featureID", "type", "sourceType", "status", "yearOn", "yearOff", "season",
              "widthM", "areaHa", "recovery", "origin", "originModule", "source", "sourceID",
              "sourceDate", "jurisdiction")
  legacy <- unclass(x)
  legacy$transitions <- NULL
  legacy$attr <- data.table::copy(x$attr)
  legacy$attr[, recovery := NA_real_]
  legacy$attr[, yearBasis := NULL]
  data.table::setcolorder(legacy$attr, phase1)
  class(legacy) <- "disturbanceFeatures"
  expect_false("recovery" %in% names(featureColumns()))
  expect_error(validateFeatures(legacy), "upgrade")
  up <- validateFeatures(legacy, upgrade = TRUE)
  expect_identical(names(up$attr), names(featureColumns()))
  expect_identical(nrow(up$transitions), 0L)
  bi <- function(f) buildInfluence(f, framework = "bathurstCLDF", variant = "plan", year = 2020L)
  expect_equal(bi(legacy)$area_m2, bi(x)$area_m2)
  expect_identical(bi(legacy)$type, bi(x)$type)
  # A row written recovered by the old ageing (status recovered, yearOff set)
  # cannot be told from an observed removal: an error naming it.
  bad <- legacy
  bad$attr <- data.table::copy(legacy$attr)
  bad$attr[featureID == "s2", `:=`(status = "recovered", yearOff = 2015L, recovery = 1)]
  expect_error(validateFeatures(bad, upgrade = TRUE), "s2")
  expect_error(bi(bad), "s2")
})

test_that("queryFeatures and mergeFeatures keep the history of the kept features", {
  x <- stFeats(c("allSeasonRoad", "allSeasonRoad"), yearOn = 2000L)
  y <- setStatus(x, "s1", "inactive", 2010L, source = "test")
  y <- setStatus(y, "s2", "removed", 2012L, source = "test")
  q <- queryFeatures(y, featureID = "s1")
  expect_identical(q$transitions$featureID, "s1")
  expect_identical(nrow(queryFeatures(y, type = "allSeasonRoad")$transitions), 2L)
  expect_identical(queryFeatures(y, status = "inactive", year = 2011L)$attr$featureID, "s1")
  expect_identical(queryFeatures(y, status = "active", year = 2011L)$attr$featureID, "s2")
  expect_identical(nrow(queryFeatures(y, status = "active", year = 2009L)$attr), 2L)
  expect_error(queryFeatures(y, status = "inactive"), "year")
  m <- mergeFeatures(q, queryFeatures(y, featureID = "s2"))
  expect_identical(m$attr, y$attr)
  expect_identical(m$transitions[order(featureID)], y$transitions[order(featureID)])
  expect_error(mergeFeatures(q, q), "duplicate")
})

test_that("validateFeatures checks the transitions table", {
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  bad <- x
  bad$transitions <- data.table::data.table(featureID = "s9", year = 2010L, status = "inactive",
                                            type = NA_character_, source = "test")
  expect_error(validateFeatures(bad), "s9")
  bad$transitions$featureID <- "s1"
  bad$transitions$status <- "recovered"
  expect_error(validateFeatures(bad), "recovered")
  bad$transitions$status <- "inactive"
  bad$transitions$year <- 2010.5
  expect_error(validateFeatures(bad), "year")
  bad$transitions <- NULL
  expect_error(validateFeatures(bad), "transitions")
  ok <- setStatus(x, "s1", "inactive", 2010L, type = "mineClosed", source = "test")
  expect_error(validateFeatures(ok, types = "allSeasonRoad"), "mineClosed")
})

test_that("a feature override applies only while the feature keeps its baseline type", {
  x <- stFeats("mineActive", yearOn = 2000L)
  x <- setStatus(x, "s1", "inactive", 2030L, type = "mineClosed", source = "test")
  o <- data.frame(featureID = "s1", framework = "bathurstCLDF", variant = "plan",
                  zoiM = 12000, priority = NA_real_, source = NA_character_, evidence = "test")
  z29 <- buildInfluence(x, overrides = o, framework = "bathurstCLDF", variant = "plan",
                        year = 2029L)
  expect_identical(z29$type, "mineActive")
  expect_equal(z29$area_m2, stArea(12000), tolerance = 1e-6)
  expect_message(z30 <- buildInfluence(x, overrides = o, framework = "bathurstCLDF",
                                       variant = "plan", year = 2030L),
                 "1 feature override")
  expect_identical(z30$type, "mineClosed")
  expect_equal(z30$area_m2, stArea(5000), tolerance = 1e-6)
})

test_that("a plan rule counts a recovered feature; a stricter variant does not", {
  tp <- stTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:5@yearOn")
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  fw <- registry("frameworks", data.frame(
    framework = "bathurstCLDF", variant = "bestScience", parentVariant = "plan",
    metric = NA_character_, bufferRule = NA_character_, mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = FALSE, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  rules <- registry("zoiRules", data.frame(
    type = "allSeasonRoad", framework = "bathurstCLDF", variant = "bestScience",
    zoiM = 5000, zoiMaxM = NA_real_, priority = 12, countsStatus = "active|inactive",
    source = NA_character_, evidence = "test"))
  expect_identical(statusAt(x, 2010L, tp)$status, "recovered")
  plan <- buildInfluence(x, rules = rules, framework = "bathurstCLDF", variant = "plan",
                         year = 2010L, types = tp, frameworks = fw)
  best <- buildInfluence(x, rules = rules, framework = "bathurstCLDF",
                         variant = "bestScience", year = 2010L, types = tp, frameworks = fw)
  expect_identical(plan$type, "allSeasonRoad")
  expect_equal(nrow(best), 0)
  expect_equal(nrow(buildInfluence(x, rules = rules, framework = "bathurstCLDF",
                                   variant = "bestScience", year = 2004L, types = tp,
                                   frameworks = fw)), 1)
})

test_that("years are bounded; registry override names are checked", {
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  for (bad in list(Inf, 3e9, 0, 2020.5, NA_real_, c(2020, 2021), "2020")) {
    expect_error(statusAt(x, bad), "year")
  }
  expect_error(buildInfluence(x, framework = "bathurstCLDF", variant = "plan"), "year")
  expect_error(featuresAtYear(x, 3e9), "year")
  z <- data.frame()
  expect_error(checkRegistryOverrides(list(zoiRules = z, zoiRules = z), "modX"), "duplicate")
  expect_error(checkRegistryOverrides(stats::setNames(list(z), NA_character_), "modX"),
               "named list")
  expect_error(checkRegistryOverrides(stats::setNames(list(z, z), c("zoiRules", "")), "modX"),
               "named list")
})

test_that("the vectorised replay equals evaluating each feature on its own", {
  tp <- stTypes(type = c("mineActive", "mineClosed", "allSeasonRoad"),
                operatingLife = c("fixedLife:20>mineClosed", NA, NA),
                recoveryRule = c("fixedAge:15@closed", "linear:10@closed", "fixedAge:5@yearOn"))
  x <- stFeats(c("mineActive", "allSeasonRoad", "mineActive", "mineClosed", "mineActive",
                 "allSeasonRoad", "mineActive"),
               yearOn = c(2000L, 2001L, NA, 1990L, 2010L, 2005L, 2002L),
               status = c("active", "active", "proposed", "inactive", "inactive", "active",
                          "active"),
               origin = c("simulated", "observed", "simulated", "observed", "observed",
                          "observed", "simulated"))
  x <- setStatus(x, "s1", "inactive", 2005L, source = "test")
  x <- setStatus(x, "s1", "active", 2008L, source = "test")
  x <- setStatus(x, "s3", "active", 2012L, source = "test")
  x <- setStatus(x, "s4", "active", 2000L, type = "mineActive", source = "test")
  x <- setStatus(x, "s4", "inactive", 2003L, source = "test")
  x <- setStatus(x, "s5", "active", 2015L, source = "test")
  x <- setStatus(x, "s5", "inactive", 2018L, type = "mineClosed", source = "test")
  x <- setStatus(x, "s6", "removed", 2030L, source = "test")
  for (yr in c(1995L, 2004L, 2010L, 2019L, 2022L, 2028L, 2032L, 2040L, 2060L)) {
    all <- statusAt(x, yr, tp)
    one <- data.table::rbindlist(lapply(x$attr$featureID, function(id) {
      statusAt(queryFeatures(x, featureID = id), yr, tp)
    }))
    expect_identical(all, one, info = yr)
  }
  # Spot checks of the histories above.
  s <- statusAt(x, 2032L, tp)
  # s1: the 2005 inactive transition, before the 2020 expiry, cancels it.
  expect_identical(c(stRow(s, "s1")$type, stRow(s, "s1")$status), c("mineActive", "active"))
  expect_true(is.na(stRow(s, "s1")$closedYear))
  expect_identical(stRow(s, "s3")$entryYear, 2012L)         # planned: entry at activation
  expect_identical(stRow(s, "s3")$type, "mineClosed")       # 2012 + 20 = 2032
  expect_identical(stRow(s, "s4")$closedYear, 2003L)
  expect_identical(stRow(s, "s4")$status, "recovered")      # 2003 + 15 = 2018
  expect_identical(stRow(s, "s5")$closedYear, 2018L)
  expect_equal(stRow(s, "s5")$recovery, 1)                  # linear:10 from 2018
  expect_false(stRow(s, "s6")$present)
  expect_identical(stRow(s, "s7")$closedYear, 2022L)        # 2002 + 20
  expect_identical(stRow(statusAt(x, 2006L, tp), "s1")$closedYear, 2005L)
  expect_true(is.na(stRow(statusAt(x, 2009L, tp), "s1")$closedYear))
})

# --- Fix round 1 ---------------------------------------------------------------

test_that("fix1-1: a planned feature enters at its first effective activation", {
  # A proposed mineClosed made "active" in 2025 stays inactive (inUse = FALSE);
  # it enters in 2030, when it becomes an active mineActive. The 2025 row is
  # put in directly: setStatus() refuses it (fix1-2).
  x <- stFeats("mineClosed", status = "proposed", origin = "simulated")
  x$transitions <- data.table::data.table(featureID = "s1", year = c(2025L, 2030L),
                                          status = "active", type = c(NA, "mineActive"),
                                          source = "test")
  tp <- stTypes(type = c("mineActive", "mineClosed"),
                recoveryRule = c("fixedAge:10@yearOn", NA),
                operatingLife = c(NA, NA))
  s <- statusAt(x, 2027L, tp)
  expect_identical(s$status, "inactive")
  expect_true(is.na(s$entryYear))
  s <- statusAt(x, 2035L, tp)
  expect_identical(s$entryYear, 2030L)
  expect_identical(s$recoveredYear, 2040L)
  expect_identical(statusAt(x, 2039L, tp)$status, "active")
  expect_identical(statusAt(x, 2040L, tp)$status, "recovered")
})

test_that("fix1-2: a status-only reactivation reverts an expiry; an explicit closed type needs type =", {
  tp <- stTypes(type = c("mineActive", "mineClosed"),
                operatingLife = c("fixedLife:20>mineClosed", NA),
                recoveryRule = c(NA, "fixedAge:10@closed"))
  x <- stFeats("mineActive", yearOn = 2025L, origin = "simulated")
  for (yr in c(2045L, 2048L)) {
    re <- setStatus(x, "s1", "active", yr, source = "scenario")
    for (at in c(yr, yr + 1L, 2080L)) {
      s <- statusAt(re, at, tp)
      expect_identical(c(s$status, s$type), c("active", "mineActive"), info = paste(yr, at))
      expect_true(is.na(s$closedYear))
      expect_true(is.na(s$recoveredYear))
    }
  }
  # Between the expiry and a later reactivation, the expiry holds.
  re <- setStatus(x, "s1", "active", 2048L, source = "scenario")
  s <- statusAt(re, 2046L, tp)
  expect_identical(c(s$status, s$type), c("inactive", "mineClosed"))
  # An explicitly set inUse = FALSE type (transition, same row or baseline) is
  # never silently reactivated: setStatus() stops.
  m <- setStatus(stFeats("mineActive", yearOn = 2000L), "s1", "inactive", 2010L,
                 type = "mineClosed", source = "test")
  expect_error(setStatus(m, "s1", "active", 2015L, source = "test"),
               "status active on inUse = FALSE type mineClosed needs type =")
  expect_no_error(setStatus(m, "s1", "active", 2015L, type = "mineActive", source = "test"))
  expect_error(setStatus(stFeats("mineClosed", yearOn = 1998L), "s1", "active", 2005L,
                         source = "test"), "needs type =")
  expect_error(setStatus(stFeats("mineActive", yearOn = 1998L), "s1", "active", 2005L,
                         type = "mineClosed", source = "test"), "needs type =")
  # validateFeatures() with the registry catches a hand-built table too.
  bad <- stFeats("mineClosed", yearOn = 1998L)
  bad$transitions <- data.table::data.table(featureID = "s1", year = 2005L, status = "active",
                                            type = NA_character_, source = "test")
  expect_error(validateFeatures(bad, types = registry("disturbanceTypes")), "needs type =")
})

test_that("fix1-3: transitions and operating lives may not cross the fire group", {
  road <- stFeats("allSeasonRoad", yearOn = 2020L, origin = "simulated")
  expect_error(setStatus(road, "s1", "active", 2022L, type = "fire", source = "test"),
               "fire.*s1")
  fire <- stFeats("fire", yearOn = 2020L, source = "ecccFireHistory")
  expect_error(setStatus(fire, "s1", "active", 2022L, type = "allSeasonRoad",
                         source = "test"), "fire.*s1")
  expect_error(stTypes(type = "allSeasonRoad", operatingLife = "fixedLife:5>fire"), "fire")
  # A hand-built crossing is refused by validation and by buildInfluence().
  road$transitions <- data.table::data.table(featureID = "s1", year = 2022L, status = "active",
                                             type = "fire", source = "test")
  expect_error(validateFeatures(road, types = registry("disturbanceTypes")), "fire.*s1")
  expect_error(buildInfluence(road, framework = "ecccBoreal", variant = "plan", year = 2024L),
               "fire.*s1")
})

test_that("fix1-4: the recovery year is bounded like every public year", {
  tp <- stTypes(type = "allSeasonRoad", recoveryRule = "fixedAge:3@yearOn")
  s <- statusAt(stFeats("allSeasonRoad", yearOn = 9996L), 9999L, tp)
  expect_identical(s$recoveredYear, 9999L)
  expect_identical(s$status, "recovered")
  expect_error(statusAt(stFeats("allSeasonRoad", yearOn = 9997L), 9999L, tp),
               "9999.*s1|s1.*9999")
})

test_that("fix1-5: a recovery clock never starts before the type that carries the rule", {
  invariant <- function(x, tp, from, to) {
    rY <- statusAt(x, to, tp)$recoveredYear
    for (y in from:to) {
      expect_identical(statusAt(x, y, tp)$status == "recovered", y >= rY, info = as.character(y))
    }
    rY
  }
  # A: closed in 2005 as mineClosed (no rule); remediation (@closed) from 2030.
  ta <- stTypes(type = "remediation", recoveryRule = "fixedAge:15@closed")
  a <- setStatus(stFeats("mineActive", yearOn = 2000L), "s1", "inactive", 2005L,
                 type = "mineClosed", source = "test")
  a <- setStatus(a, "s1", "inactive", 2030L, type = "remediation", source = "test")
  expect_identical(invariant(a, ta, 2000L, 2060L), 2045L)
  # B: an allSeasonRoad (no rule) from 1990 becomes a trail (@yearOn) in 2020.
  tb <- stTypes(type = "trail", recoveryRule = "fixedAge:20@yearOn")
  b <- setStatus(stFeats("allSeasonRoad", yearOn = 1990L), "s1", "active", 2020L,
                 type = "trail", source = "test")
  expect_identical(invariant(b, tb, 1990L, 2060L), 2040L)
})

test_that("fix1-6: an explicit activation of a recovered @yearOn feature restarts its clock", {
  tp <- stTypes(type = "seismic", recoveryRule = "fixedAge:10@yearOn")
  x <- stFeats("seismic", yearOn = 2000L)
  expect_identical(statusAt(x, 2012L, tp)$status, "recovered")
  cut <- setStatus(x, "s1", "active", 2015L, source = "re-cut")
  expect_identical(statusAt(cut, 2012L, tp)$status, "recovered")
  s <- statusAt(cut, 2015L, tp)
  expect_identical(s$status, "active")
  expect_identical(s$recoveredYear, 2025L)
  expect_identical(statusAt(cut, 2024L, tp)$status, "active")
  expect_identical(statusAt(cut, 2025L, tp)$status, "recovered")
  # An activation before the feature recovered does not move the clock.
  early <- setStatus(x, "s1", "active", 2005L, source = "test")
  expect_identical(statusAt(early, 2010L, tp)$recoveredYear, 2010L)
  # Repeated re-cuts each restart it.
  twice <- setStatus(cut, "s1", "active", 2030L, source = "re-cut")
  expect_identical(statusAt(twice, 2030L, tp)$recoveredYear, 2040L)
  expect_identical(statusAt(twice, 2027L, tp)$status, "recovered")
})

test_that("fix1-7: a rule that can never count an inUse = FALSE type stops", {
  x <- stFeats("mineClosed", yearOn = 2000L)
  rules <- registry("zoiRules", data.frame(type = "mineClosed", framework = "bathurstCLDF",
                                           variant = "plan", countsStatus = "active"))
  expect_error(buildInfluence(x, rules = rules, framework = "bathurstCLDF", variant = "plan",
                              year = 2020L), "mineClosed.*bathurstCLDF")
  ok <- registry("zoiRules", data.frame(type = "mineClosed", framework = "bathurstCLDF",
                                        variant = "plan", countsStatus = "active|recovered"))
  expect_no_error(buildInfluence(x, rules = ok, framework = "bathurstCLDF", variant = "plan",
                                 year = 2020L))
})

test_that("fix1-8: the legacy stops apply to every legacy schema", {
  x <- stFeats(c("settlement", "mineActive", "settlement"), yearOn = 2000L)
  # Current columns but no transitions component, a row aged to recovered.
  noTr <- unclass(x)
  noTr$transitions <- NULL
  noTr$attr <- data.table::copy(x$attr)
  noTr$attr[featureID == "s2", `:=`(status = "recovered", yearOff = 2022L)]
  class(noTr) <- "disturbanceFeatures"
  expect_error(validateFeatures(noTr, upgrade = TRUE), "s2")
  expect_error(statusAt(noTr, 2020L), "s2")
  # A legacy removed row whose yearOff is after yearOn loses its history.
  rm <- unclass(x)
  rm$transitions <- NULL
  rm$attr <- data.table::copy(x$attr)
  rm$attr[featureID == "s3", `:=`(status = "removed", yearOff = 2030L)]
  class(rm) <- "disturbanceFeatures"
  expect_error(validateFeatures(rm, upgrade = TRUE), "removed.*s3")
  # A legacy removed row with no yearOff upgrades (loaded removed).
  ok <- rm
  ok$attr <- data.table::copy(rm$attr)
  ok$attr[featureID == "s3", yearOff := NA_integer_]
  expect_no_error(validateFeatures(ok, upgrade = TRUE))
})

test_that("fix1-9: a feature loaded recovered has recovery 1", {
  s <- statusAt(stFeats("allSeasonRoad", yearOn = 2000L, status = "recovered"), 2020L)
  expect_identical(s$status, "recovered")
  expect_equal(s$recovery, 1)
})

test_that("fix1-10: setStatus() checks the type against the registry at write time", {
  x <- stFeats("allSeasonRoad", yearOn = 2000L)
  expect_error(setStatus(x, "s1", "inactive", 2010L, type = "noSuchType", source = "test"),
               "noSuchType")
  tp <- registry("disturbanceTypes", data.frame(
    type = "gravelRoad", class = "road", metricGroup = "human", defaultWidthM = 8,
    recoveryRule = NA_character_, inUse = TRUE, operatingLife = NA_character_,
    vegSeverity = NA_real_, vegSeverityBasis = NA_character_, vegPrescription = NA_character_,
    source = NA_character_, evidence = "test"))
  y <- setStatus(x, "s1", "active", 2010L, type = "gravelRoad", source = "test", types = tp)
  expect_identical(statusAt(y, 2010L, tp)$type, "gravelRoad")
})

# --- Fix round 2 ---------------------------------------------------------------

test_that("fix2-1: a rule that can never count stops up front, whatever the year", {
  rules <- registry("zoiRules", data.frame(type = "mineClosed", framework = "bathurstCLDF",
                                           variant = "plan", countsStatus = "active"))
  tp <- stTypes(type = "mineActive", operatingLife = "fixedLife:20>mineClosed")
  x <- stFeats("mineActive", yearOn = 2000L, origin = "simulated")
  # 2010: no mineClosed is present yet (the mine expires in 2020); still stops.
  expect_identical(statusAt(x, 2010L, tp)$type, "mineActive")
  expect_error(buildInfluence(x, rules = rules, framework = "bathurstCLDF", variant = "plan",
                              year = 2010L, types = tp), "mineClosed.*bathurstCLDF")
  # Even with no features at all.
  expect_error(buildInfluence(newFeatures(), rules = rules, framework = "bathurstCLDF",
                              variant = "plan", year = 2010L), "mineClosed")
})

test_that("fix2-2: the transition rules run without a full registry in every entry point", {
  bad <- stFeats("mineClosed", yearOn = 1998L)
  bad$transitions <- data.table::data.table(featureID = "s1", year = 2005L, status = "active",
                                            type = NA_character_, source = "test")
  expect_error(validateFeatures(bad), "needs type =")
  expect_error(validateFeatures(bad, types = c("mineClosed", "mineActive")), "needs type =")
  expect_error(mergeFeatures(bad, newFeatures()), "needs type =")
  expect_error(buildInfluence(bad, framework = "bathurstCLDF", variant = "plan", year = 2010L),
               "needs type =")
  # A fire crossing likewise.
  road <- stFeats("allSeasonRoad", yearOn = 2000L)
  road$transitions <- data.table::data.table(featureID = "s1", year = 2005L, status = "active",
                                             type = "fire", source = "test")
  expect_error(validateFeatures(road), "fire.*s1")
  expect_error(mergeFeatures(newFeatures(), road), "fire.*s1")
})

test_that("fix2-3: a same-year status-only reactivation does not move a @yearOn clock", {
  tp <- stTypes(type = c("winterRoad", "trail"),
                operatingLife = c("fixedLife:5>trail", NA),
                recoveryRule = c("fixedAge:30@yearOn", NA))
  x <- stFeats("winterRoad", yearOn = 2000L, origin = "simulated")
  re <- setStatus(x, "s1", "active", 2005L, source = "scenario")
  for (yr in c(2005L, 2010L, 2029L)) {
    s <- statusAt(re, yr, tp)
    expect_identical(c(s$status, s$type), c("active", "winterRoad"), info = as.character(yr))
    expect_identical(s$recoveredYear, 2030L, info = as.character(yr))
  }
  expect_identical(statusAt(re, 2030L, tp)$status, "recovered")
})

test_that("fix2-4: accepted interpretations (re-cut in the recovery year; removed with no yearOn)", {
  tp <- stTypes(type = "seismic", recoveryRule = "fixedAge:10@yearOn")
  cut <- setStatus(stFeats("seismic", yearOn = 2000L), "s1", "active", 2010L, source = "re-cut")
  s <- statusAt(cut, 2010L, tp)
  expect_identical(s$status, "active")
  expect_identical(s$recoveredYear, 2020L)
  expect_identical(statusAt(cut, 2020L, tp)$status, "recovered")
  x <- stFeats(c("settlement", "settlement"), yearOn = c(2000L, NA))
  rm <- unclass(x)
  rm$transitions <- NULL
  rm$attr <- data.table::copy(x$attr)
  rm$attr[featureID == "s2", `:=`(status = "removed", yearOff = 2030L)]
  class(rm) <- "disturbanceFeatures"
  expect_error(validateFeatures(rm, upgrade = TRUE), "removed.*s2")
})
