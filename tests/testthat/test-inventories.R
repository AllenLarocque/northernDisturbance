# Inventory selection as data (Task 20). Small in-memory fixtures in ESRI:102002.
invCrs <- "ESRI:102002"
invSq <- function(x0, s = 500) {
  sprintf("POLYGON ((%s 0, %s 0, %s %s, %s %s, %s 0))", x0, x0 + s, x0 + s, s, x0, s, x0)
}
# One feature per row: x0 (m east), source, origin, type.
invFeats <- function(x0, source, origin = "observed", type = "mineActive",
                     yearOn = 2015L) {
  n <- length(x0)
  id <- paste0("g", seq_len(n))
  attr <- data.frame(featureID = id, type = type, status = "active",
                     yearOn = yearOn, origin = origin,
                     source = source, stringsAsFactors = FALSE)
  g <- terra::vect(vapply(x0, invSq, ""), crs = invCrs)
  g$featureID <- id
  addFeatures(newFeatures(), attr, g)
}
invSources <- function() {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFire40", `:=`(coverageStart = 1985, coverageEnd = 2024)]
  s[sourceKey == "ecccFireHistory", `:=`(coverageStart = 1985, coverageEnd = 2024)]
  # A fixture inventory in its own coverage group (a later Nunavut inventory).
  rbind(s, data.table::data.table(
    sourceKey = "nunavutTest", url = NA_character_, geometry = "polygons",
    licence = NA_character_, jurisdiction = "NU", adapter = NA_character_,
    coverageStart = NA_real_, coverageEnd = NA_real_, fireKind = NA_character_,
    inventory = "nunavutTest", coverageGroup = "bathurstNU", checksum = NA_character_,
    accessed = NA_character_, recordNamespace = NA_character_, source = NA_character_,
    evidence = "test fixture"))
}
invFrameworks <- function() {
  fw <- data.table::copy(registry("frameworks"))
  fw[framework == "bathurstCLDF" & variant == "plan",
     countsInventories := "cldf2019|ilc|nunavutTest"]
  fw
}
invArea <- function(x0, source, zoi, quad = 30L) {
  sum(terra::expanse(terra::buffer(terra::vect(invSq(x0), crs = invCrs), zoi,
                                   quadsegs = quad), unit = "m", transform = FALSE))
}
bi2 <- function(x, framework, frameworks = invFrameworks(), ...) {
  buildInfluence(x, framework = framework, variant = "plan", year = 2020L,
                 sources = invSources(), frameworks = frameworks, ...)
}

test_that("shipped registries carry inventory, coverageGroup and the counted sets", {
  s <- registry("sources")
  si <- northernDisturbance:::sourceInventories(s)
  pick <- function(k) as.list(si[si$sourceKey == k, c("inventory", "coverageGroup")])
  expect_identical(pick("cldfFootprint"), list(inventory = "cldf2019", coverageGroup = "humanNT"))
  expect_identical(pick("ilcLines"), list(inventory = "ilc", coverageGroup = "humanNT"))
  expect_identical(pick("ilcAreas"), list(inventory = "ilc", coverageGroup = "humanNT"))
  expect_identical(pick("ecccHumanPolys"), list(inventory = "ecccHuman2020", coverageGroup = "humanNT"))
  expect_identical(pick("ecccFire40"), list(inventory = "ecccFireSnapshot", coverageGroup = "ecccFire"))
  expect_identical(pick("ecccFireHistory"), list(inventory = "ecccFireAnnual", coverageGroup = "ecccFire"))
  # Defaults: the inventory is the source key, the group is the inventory.
  expect_identical(pick("cldfRAA"), list(inventory = "cldfRAA", coverageGroup = "cldfRAA"))
  m <- frameworkMethod("bathurstCLDF", "plan")
  expect_identical(m$countsInventories, "cldf2019|ilc")
  expect_identical(m$countsOrigins, "simulated|scenario")
  m <- frameworkMethod("ecccBoreal", "plan")
  expect_identical(m$countsInventories, "ecccHuman2020|ilcAfterECCC|ilc|ecccFireSnapshot|ecccFireAnnual")
  # An inventory in two groups, and malformed lists, are refused.
  bad <- data.table::copy(s)
  bad[sourceKey == "ilcAreas", coverageGroup := "other"]
  expect_error(validateRegistry("sources", bad), "one coverageGroup.*ilc in")
  bad <- data.table::copy(s)
  bad[sourceKey == "ilcAreas", inventory := "a|b"]
  expect_error(validateRegistry("sources", bad), "inventory must be one name")
  fw <- data.table::copy(registry("frameworks"))
  fw[1, countsOrigins := "simulated||scenario"]
  expect_error(validateRegistry("frameworks", fw), "countsOrigins")
  fw[1, countsOrigins := "simulated|made up"]
  expect_error(validateRegistry("frameworks", fw), "countsOrigins must be from.*made up")
})

test_that("a child variant with empty countsInventories inherits the parent's", {
  fw <- registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = "child", parentVariant = "plan",
    metric = NA_character_, bufferRule = NA_character_, mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = FALSE, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  m <- frameworkMethod("bathurstCLDF", "child", fw)
  expect_identical(m$countsInventories, "cldf2019|ilc")
  expect_identical(m$countsOrigins, "simulated|scenario")
  # A child's own value wins.
  fw[variant == "child", countsInventories := "ilc"]
  expect_identical(frameworkMethod("bathurstCLDF", "child", fw)$countsInventories, "ilc")
})

test_that("CLDF and ECCC mineActive 50 km apart: each framework counts only its inventory", {
  x <- invFeats(c(0, 50000), source = c("cldfFootprint", "ecccHumanPolys"))
  cldfOnly <- bi2(invFeats(0, "cldfFootprint"), "bathurstCLDF")
  ecccOnly <- bi2(invFeats(50000, "ecccHumanPolys"), "ecccBoreal")
  expect_message(cl <- bi2(x, "bathurstCLDF"), "not counted.*inventory ecccHuman2020 \\(1\\)")
  expect_equal(sum(cl$area_m2), sum(cldfOnly$area_m2))
  expect_equal(sum(cl$area_m2), invArea(0, "ilcAreas", 14000), tolerance = 1e-6)
  expect_message(ec <- bi2(x, "ecccBoreal"), "inventory cldf2019 \\(1\\)")
  expect_equal(sum(ec$area_m2), sum(ecccOnly$area_m2))
  expect_equal(sum(ec$area_m2), invArea(50000, "ecccHumanPolys", 500), tolerance = 1e-6)
  expect_gt(sum(cl$area_m2), sum(ec$area_m2))
})

test_that("alternatives of one coverage group are refused, naming both", {
  fp <- invFeats(c(0, 50000), source = c("cldfFootprint", "ilcAreas"))
  expect_error(bi2(fp, "bathurstCLDF"), "humanNT holds inventories cldf2019 and ilc")
  expect_error(checkInventories(fp, "bathurstCLDF", "plan", invFrameworks(), invSources()),
               "coverage group humanNT holds inventories cldf2019 and ilc")
  # Both ECCC fire layers: two inventories of group ecccFire under one framework.
  fire <- invFeats(c(0, 5000), source = c("ecccFire40", "ecccFireHistory"),
                   type = "wildfire", yearOn = 2015L)
  expect_error(checkInventories(fire, "ecccBoreal", "plan", invFrameworks(), invSources()),
               "ecccFireSnapshot and ecccFireAnnual.*ecccFire")
  expect_error(bi2(fire, "ecccBoreal"), "ecccFire")
  # Only the one the framework would not count: no clash (it is excluded).
  expect_message(
    out <- checkInventories(fp, "bathurstCLDF", "plan",
                            {f <- invFrameworks(); f[framework == "bathurstCLDF",
                                                     countsInventories := "ilc"]; f},
                            invSources()),
    "cldf2019")
  expect_identical(out$attr$source, "ilcAreas")
})

test_that("one inventory with two sources is accepted", {
  x <- invFeats(c(0, 50000), source = c("ilcLines", "ilcAreas"))
  out <- checkInventories(x, "bathurstCLDF", "plan", invFrameworks(), invSources())
  expect_setequal(out$attr$featureID, x$attr$featureID)
  expect_no_error(bi2(x, "bathurstCLDF"))
})

test_that("inventories of different coverage groups combine", {
  x <- invFeats(c(0, 50000), source = c("ilcAreas", "nunavutTest"))
  both <- bi2(x, "bathurstCLDF")
  expect_equal(sum(both$area_m2),
               invArea(0, "ilcAreas", 14000) + invArea(50000, "nunavutTest", 14000),
               tolerance = 1e-6)
  # Without the Nunavut inventory in the framework's list it is left out.
  expect_message(
    alone <- bi2(x, "bathurstCLDF", frameworks = registry("frameworks")),
    "inventory nunavutTest")
  expect_equal(sum(alone$area_m2), invArea(0, "ilcAreas", 14000), tolerance = 1e-6)
})

test_that("simulated and scenario features count under every framework; unknown sources stop", {
  for (origin in c("simulated", "scenario")) {
    x <- invFeats(0, source = NA_character_, origin = origin)
    expect_identical(checkInventories(x, "bathurstCLDF", "plan", invFrameworks(),
                                      invSources())$attr$featureID, "g1")
    expect_identical(checkInventories(x, "ecccBoreal", "plan", invFrameworks(),
                                      invSources())$attr$featureID, "g1")
  }
  # A simulated feature next to an observed one of an alternative inventory.
  mix <- invFeats(c(0, 50000), source = c("cldfFootprint", NA), origin = c("observed", "simulated"))
  expect_equal(nrow(checkInventories(mix, "ecccBoreal", "plan", invFrameworks(),
                                     invSources())$attr), 1L)
  unk <- invFeats(c(0, 50000), source = c("ilcAreas", "unknownSrc"))
  expect_error(checkInventories(unk, "bathurstCLDF", "plan", invFrameworks(), invSources()),
               "g2.*unknownSrc")
  expect_error(bi2(unk, "ecccBoreal"), "unknownSrc")
  # An observed feature with no source is never silently dropped either.
  expect_error(checkInventories(invFeats(0, NA_character_), "bathurstCLDF", "plan",
                                invFrameworks(), invSources()), "g1")
  # A framework with no counted sets says so.
  fw <- invFrameworks()
  fw[framework == "bathurstCLDF", countsInventories := NA_character_]
  expect_error(checkInventories(invFeats(0, "ilcAreas"), "bathurstCLDF", "plan", fw,
                                invSources()), "countsInventories")
})

test_that("checkFireInputs: fire sources of different coverage groups are each checked", {
  s <- invSources()
  s <- rbind(s, data.table::data.table(
    sourceKey = "nunavutFire", url = NA_character_, geometry = "polygons",
    licence = NA_character_, jurisdiction = "NU", adapter = NA_character_,
    coverageStart = 1985, coverageEnd = 2024, fireKind = "annual",
    inventory = "nunavutFire", coverageGroup = "nunavutFireGroup",
    checksum = NA_character_, accessed = NA_character_, recordNamespace = NA_character_, source = NA_character_,
    evidence = "test fixture"))
  none <- newFeatures()
  # Same group: refused. Different groups: accepted, and each is checked.
  expect_error(checkFireInputs(none, year = 2024L, sources = s,
                               selectedSources = c("ecccFire40", "ecccFireHistory"),
                               fireTreatment = "merged:40"), "same ground.*ecccFire")
  expect_no_error(checkFireInputs(none, year = 2024L, sources = s,
                                  selectedSources = c("ecccFireHistory", "nunavutFire"),
                                  fireTreatment = "merged:40"))
  s[sourceKey == "nunavutFire", coverageStart := 2000]
  expect_error(checkFireInputs(none, year = 2024L, sources = s,
                               selectedSources = c("ecccFireHistory", "nunavutFire"),
                               fireTreatment = "merged:40"), "nunavutFire coverage is 2000")
})

# --- Fix round 1 ---------------------------------------------------------------
test_that("omitting sources never double counts: inventory provenance needs the registry", {
  fp <- invFeats(c(0, 50000), source = c("cldfFootprint", "ilcAreas"))
  expect_error(buildInfluence(fp, framework = "bathurstCLDF", variant = "plan", year = 2020L),
               "sources")
  ilc <- invFeats(c(0, 50000), source = c("ilcAreas", "ecccHumanPolys"))
  expect_error(buildInfluence(ilc, framework = "ecccBoreal", variant = "plan", year = 2020L),
               "sources")
  # Each single-inventory Phase 1 lane: its features carry a source, so the
  # inventory cannot be checked without the registry.
  for (src in c("cldfFootprint", "ilcAreas")) {
    expect_error(buildInfluence(invFeats(0, src), framework = "bathurstCLDF",
                                variant = "plan", year = 2020L), "sources")
    # ... and pass with it.
    expect_no_error(buildInfluence(invFeats(0, src), framework = "bathurstCLDF",
                                   variant = "plan", sources = registry("sources"),
                                   year = 2020L))
  }
  # Features with no source (simulated, or hand-built) still need none.
  expect_no_error(buildInfluence(invFeats(0, NA_character_, origin = "simulated"),
                                 framework = "bathurstCLDF", variant = "plan",
                                 year = 2020L))
})

test_that("inferred fire selection is taken before inventory filtering", {
  s <- invSources()
  s[sourceKey == "ecccFireHistory", `:=`(coverageStart = 2000, coverageEnd = 2024)]
  fw <- data.table::copy(registry("frameworks"))
  fw[framework == "ecccBoreal", countsInventories := "ecccHuman2020"]
  x <- invFeats(c(0, 50000), source = c("ecccHumanPolys", "ecccFireHistory"),
                type = c("mineActive", "fire"), yearOn = c(2015L, 1990L))
  run <- function(...) {
    suppressMessages(buildInfluence(x, framework = "ecccBoreal", variant = "plan",
                                    year = 2024L, sources = s, frameworks = fw, ...))
  }
  # The uncovered fire source is selected whether or not it is named.
  expect_error(run(selectedSources = "ecccFireHistory"), "ecccFireHistory coverage is 2000")
  expect_error(run(), "ecccFireHistory coverage is 2000")
})

test_that("registry overrides cannot let both shipped fire alternatives count", {
  # Moving ecccFireHistory to another group, or giving it the snapshot's inventory.
  expect_error(registry("sources", overrides = data.frame(
    sourceKey = "ecccFireHistory", coverageGroup = "elsewhere")), "ecccFire40.*ecccFireHistory")
  expect_error(registry("sources", overrides = data.frame(
    sourceKey = "ecccFireHistory", inventory = "ecccFireSnapshot")), "ecccFire40.*ecccFireHistory")
  # The same on a hand-built effective registry reaching the checkers.
  s <- invSources()
  s[sourceKey == "ecccFireHistory", coverageGroup := "elsewhere"]
  expect_error(checkInventories(invFeats(0, "ilcAreas"), "bathurstCLDF", "plan",
                                invFrameworks(), s), "ecccFire40.*ecccFireHistory")
  # A custom fire inventory in its own group is still fine.
  ok <- invSources()
  ok <- rbind(ok, data.table::copy(ok[sourceKey == "ecccFireHistory"])[
    , `:=`(sourceKey = "ykFire", adapter = NA_character_, inventory = "ykFire",
           coverageGroup = "ykFireGroup")])
  expect_no_error(validateRegistry("sources", ok))
})

test_that("both shipped fire layers selected is refused through the area path too", {
  s <- invSources()
  x <- invFeats(c(0, 5000), source = c("ecccFire40", "ecccFireHistory"),
                type = c("fireSnapshot", "fire"), yearOn = 2024L)
  expect_error(buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = 2024L,
                              sources = s, frameworks = invFrameworks()),
               "ecccFireSnapshot and ecccFireAnnual")
})

test_that("an old frameworks table without the new columns is refused clearly", {
  old <- registry("frameworks")[, -c("countsInventories", "countsOrigins")]
  expect_error(frameworkMethod("bathurstCLDF", "plan", old), "columns must be")
})
