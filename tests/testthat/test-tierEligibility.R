# Tier eligibility: a plan total row is tiered only where frameworkUnits says so
# for its (framework, unit set, metric). In-memory fixtures; no network.
rowsFx <- function(framework, unit, metric, value, units = "pct") {
  data.table::data.table(
    run = "t", scenario = "t", replicate = 1L, year = 2019L, framework = framework,
    variant = "plan", herd = NA_character_, unit = unit, type = NA_character_,
    metric = metric, value = value, units = units, tier = NA_character_,
    calibrated = NA)
}
reportUnits <- function() {
  data.table::data.table(
    unitSet = c("nt1Range", "nt1Regions", "nt1Regions", "nt1Regions", "nt1Regions", "nt1Regions"),
    unit = c("NT1", "North Slave", "South Slave", "North Slave", "South Slave", "Other"),
    framework = c(rep("ecccBoreal", 3), rep("gnwtTest", 3)))
}
# gnwtTest: a test framework with human-disturbed ladders for two regions.
fwOv <- function() {
  data.table::data.table(
    framework = "gnwtTest", variant = "plan", parentVariant = NA_character_,
    metric = "percentDisturbed", bufferRule = "uniform:500", mergeRule = "unionFire",
    fireTreatment = "merged:40", specialFun = NA_character_, calibrated = TRUE,
    source = NA_character_, evidence = "test fixture")
}
ladder <- function(unit, metric = "humanDisturbedPct", framework = "gnwtTest") {
  data.table::data.table(
    framework = framework, unit = unit, metric = metric, tier = c("Meets", "Below"),
    tierOrder = c(1, 2), lower = c(0, 20), upper = c(20, Inf),
    upperInclusive = c(TRUE, FALSE), units = "pct", source = NA_character_,
    evidence = "test fixture")
}
fuOv <- function(...) {
  data.table::data.table(
    framework = "gnwtTest", unitSet = "nt1Regions", metric = "humanDisturbedPct",
    tiered = TRUE, unitFilter = "North Slave|South Slave", source = NA_character_,
    evidence = "test fixture")
}
setupFx <- function(thresholdUnits = c("North Slave", "South Slave")) {
  list(
    th = registry("thresholds", overrides = data.table::rbindlist(lapply(thresholdUnits, ladder))),
    fw = registry("frameworks", overrides = fwOv()),
    fu = registry("frameworkUnits", overrides = fuOv()))
}

test_that("registryKeys: thresholds are keyed by metric; new registries exist", {
  k <- registryKeys()
  expect_identical(k$thresholds, c("framework", "unit", "metric", "tier"))
  expect_identical(k$unitSets, "unitSet")
  expect_identical(k$frameworkUnits, c("framework", "unitSet", "metric"))
})

test_that("shipped unitSets and frameworkUnits hold the agreed rows", {
  us <- registry("unitSets")
  expect_setequal(us$unitSet, c("cldfRAA", "nt1Range", "nt1Regions"))
  expect_identical(us[unitSet == "nt1Range"]$unitConst, "NT1")
  expect_true(is.na(us[unitSet == "nt1Range"]$unitField))
  expect_identical(us[unitSet == "cldfRAA"]$unitField, "RAA")
  fu <- registry("frameworkUnits")
  tiered <- fu[tiered == TRUE]
  expect_setequal(paste(tiered$framework, tiered$unitSet, tiered$metric, sep = "/"),
                  c("bathurstCLDF/cldfRAA/totalDisturbanceKm2",
                    "ecccBoreal/nt1Range/totalDisturbedPct"))
  expect_true(all(fu$unitSet[fu$framework == "ecccBoreal"] %in% c("nt1Range", "nt1Regions")))
  sa <- registry("studyAreas")
  expect_identical(names(sa)[3:4], c("extentSource", "unitSets"))
  expect_identical(sa[studyArea == "nt1Boreal"]$unitSets, "nt1Range|nt1Regions")
  expect_false(any(c("unitsSource", "unitField") %in% names(registry("frameworks"))))
})

test_that("unitSets needs exactly one of unitField and unitConst", {
  us <- registry("unitSets")
  both <- data.table::copy(us)[1, unitConst := "X"]
  expect_error(validateRegistry("unitSets", both), "exactly one of unitField and unitConst")
  none <- data.table::copy(us)[1, unitField := NA_character_]
  expect_error(validateRegistry("unitSets", none), "exactly one of unitField and unitConst")
})

test_that("assignTier: NT1 30 percent meets; regional totals NA without error", {
  r <- rbind(rowsFx("ecccBoreal", "NT1", "totalDisturbedPct", 30),
             rowsFx("ecccBoreal", c("North Slave", "South Slave"), "totalDisturbedPct",
                    c(NA_real_, 50)))
  out <- assignTier(r, frameworkUnits = registry("frameworkUnits"), units = reportUnits())
  expect_identical(out$tier, c("Meets", NA, NA))
})

test_that("assignTier: ECCC human rows are NA despite gnwtTest ladders; gnwtTest regions tier", {
  s <- setupFx()
  r <- rbind(rowsFx("ecccBoreal", c("North Slave", "South Slave"), "humanDisturbedPct", c(5, 50)),
             rowsFx("gnwtTest", c("North Slave", "South Slave", "Other"),
                    "humanDisturbedPct", c(5, 50, 99)))
  out <- assignTier(r, s$th, s$fw, s$fu, units = reportUnits())
  expect_identical(out$tier, c(NA, NA, "Meets", "Below", NA))
})

test_that("assignTier: an eligible unit without a ladder errors, naming the key", {
  s <- setupFx(thresholdUnits = "South Slave")
  r <- rowsFx("gnwtTest", "North Slave", "humanDisturbedPct", 5)
  expect_error(assignTier(r, s$th, s$fw, s$fu, units = reportUnits()),
               "no thresholds.*gnwtTest.*North Slave.*humanDisturbedPct")
  # Removing the only NT1 ladder is an error too.
  th <- registry("thresholds")[framework != "ecccBoreal"]
  expect_error(
    assignTier(rowsFx("ecccBoreal", "NT1", "totalDisturbedPct", 30), th,
               frameworkUnits = registry("frameworkUnits"), units = reportUnits()),
    "no thresholds.*ecccBoreal.*NT1.*totalDisturbedPct")
})

test_that("assignTier: an override adding NT1 human ladders keeps the total ladder", {
  th <- registry("thresholds", overrides = ladder("NT1", framework = "ecccBoreal"))
  expect_identical(sum(th$framework == "ecccBoreal"), 4L)
  r <- rbind(rowsFx("ecccBoreal", "NT1", "totalDisturbedPct", 30),
             rowsFx("ecccBoreal", "NT1", "humanDisturbedPct", 30))
  out <- assignTier(r, th, frameworkUnits = registry("frameworkUnits"), units = reportUnits())
  # The human ladder exists but the metric is not marked tiered: still NA.
  expect_identical(out$tier, c("Meets", NA))
  fu <- registry("frameworkUnits", overrides = data.table::data.table(
    framework = "ecccBoreal", unitSet = "nt1Range", metric = "humanDisturbedPct",
    tiered = TRUE, unitFilter = NA_character_, source = NA_character_, evidence = "test"))
  out <- assignTier(r, th, frameworkUnits = fu, units = reportUnits())
  expect_identical(out$tier, c("Meets", "Below"))
})

test_that("assignTier: units must name every plan total unit; units are unique per framework", {
  r <- rowsFx("ecccBoreal", "Nowhere", "totalDisturbedPct", 30)
  expect_error(assignTier(r, units = reportUnits()), "not in units.*Nowhere")
  dup <- rbind(reportUnits(), data.table::data.table(
    unitSet = "nt1Range", unit = "North Slave", framework = "ecccBoreal"))
  expect_error(assignTier(r, units = dup), "unit values must be unique.*North Slave")
})
