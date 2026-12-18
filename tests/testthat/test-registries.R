# Small in-memory registries for chain and resolution tests.
chainFrameworks <- function(parents = c(plan = NA, b = "plan", c = "b")) {
  data.table::data.table(
    framework = "fw", variant = names(parents), parentVariant = unname(parents),
    metric = "areaUnionKm2",
    bufferRule = "byType", mergeRule = "unionPrecedence", fireTreatment = "separate",
    specialFun = NA_character_, methodVerified = TRUE, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test fixture"
  )
}
chainRules <- function() {
  data.table::data.table(
    type = c("road", "mine", "road", "pad"), framework = "fw",
    variant = c("plan", "plan", "c", "c"), zoiM = c(1000, 5000, 2000, 300),
    zoiMaxM = NA_real_, priority = c(2, 1, 2, 3), countsStatus = "active|inactive",
    source = NA_character_, evidence = "test fixture"
  )
}

test_that("registryKeys() names every registry and its key columns", {
  k <- registryKeys()
  expect_setequal(names(k), c("studyAreas", "unitSets", "frameworkUnits", "herds", "sources", "typeMaps",
                              "disturbanceTypes", "zoiRules", "frameworks",
                              "thresholds", "generatorMaps", "recordCorrections"))
  expect_identical(k$zoiRules, c("type", "framework", "variant"))
  expect_identical(k$frameworks, c("framework", "variant"))
})

test_that("every registry CSV loads, is typed, and validates", {
  for (nm in names(registryKeys())) {
    dt <- registry(nm)
    expect_true(data.table::is.data.table(dt), info = nm)
    expect_identical(names(dt), names(registryColumns(nm)), info = nm)
    expect_identical(vapply(dt, function(col) class(col)[1], ""),
                     registryColumns(nm), info = nm)
    expect_invisible(validateRegistry(nm, dt))
    expect_true(all(c("source", "evidence") %in% names(dt)), info = nm)
  }
})

test_that("a header-only registry file reads as a 0-row table with the right classes", {
  for (nm in c("typeMaps", "disturbanceTypes", "zoiRules", "thresholds")) {
    f <- tempfile(fileext = ".csv")
    writeLines(paste(names(registryColumns(nm)), collapse = ","), f)
    dt <- readRegistryFile(nm, f)
    unlink(f)
    expect_identical(nrow(dt), 0L, info = nm)
    expect_identical(vapply(dt, function(col) class(col)[1], ""),
                     registryColumns(nm), info = nm)
  }
})

test_that("seeded rows hold the agreed values, with NA for empty fields", {
  sa <- registry("studyAreas")
  expect_setequal(sa$studyArea, c("bathurstRAA", "nt1Boreal"))
  expect_identical(sa[studyArea == "bathurstRAA"]$crs, "ESRI:102002")
  expect_identical(sa[studyArea == "bathurstRAA"]$resM, 250)

  fw <- registry("frameworks")
  row <- fw[framework == "bathurstCLDF" & variant == "plan"]
  expect_identical(nrow(row), 1L)
  expect_true(is.na(row$parentVariant))
  expect_true(is.na(row$specialFun))
  expect_identical(row$methodVerified, TRUE)
  expect_match(row$source, "ISBN 978-0-7708-0267-7")
  expect_match(row$evidence, "Appendix B")
  expect_no_match(row$evidence, "FALSE|TODO|Assumption")
  # App. B names storage, not fuel storage: the mapping is the package's.
  expect_match(row$evidence, "[Ff]uel storage.*by analogy")
  expect_identical(row$metric, "areaUnionKm2")

  src <- registry("sources")
  expect_setequal(src$sourceKey, c("cldfRAA", "cldfFootprint", "cldfTotal",
                                   "ilcLines", "ilcAreas", "ecccNT1Range",
                                   "ecccNT1Regions", "ecccHumanLines", "ecccHumanPolys",
                                   "ilcLinesAfterECCC", "ilcAreasAfterECCC",
                                   "ecccFire40", "ecccFireHistory",
                                   "gnwt2019Framework"))
  expect_true(all(is.na(src$licence)))
  # The framework is a document (see test-gnwt2019.R); the others are GNWT layers.
  expect_true(all(startsWith(
    src[sourceKey != "gnwt2019Framework"]$url, "https://www.apps.geomatics.gov.nt.ca/arcgis/rest/services/GNWT/")))
  expect_identical(src[sourceKey == "ilcLines"]$url, paste0(
    "https://www.apps.geomatics.gov.nt.ca/arcgis/rest/services/GNWT/",
    "Environment_LCC/MapServer/213"))

  h <- registry("herds")
  expect_identical(h$herd, "bathurst")
  expect_identical(h$frameworks, "bathurstCLDF")
})

test_that("overrides replace a keyed row and append a new one", {
  ov <- data.table::data.table(
    studyArea = c("bathurstRAA", "testArea"), jurisdiction = c("NT", "YT"),
    extentSource = "cldfRAA", unitSets = "cldfRAA", crs = "ESRI:102002",
    resM = c(100, 30), source = NA_character_, evidence = "test override"
  )
  dt <- registry("studyAreas", overrides = ov)
  expect_identical(nrow(dt), 3L)
  expect_identical(dt[studyArea == "bathurstRAA"]$resM, 100)
  expect_identical(dt[studyArea == "testArea"]$jurisdiction, "YT")
  # The shipped registry is not changed.
  expect_identical(registry("studyAreas")[studyArea == "bathurstRAA"]$resM, 250)
})

test_that("overrides with wrong columns error", {
  ov <- data.table::data.table(studyArea = "x", resM = 1)
  expect_error(registry("studyAreas", overrides = ov), "columns")
})

test_that("validateRegistry errors on wrong columns and duplicate keys", {
  dt <- registry("studyAreas")
  expect_error(validateRegistry("studyAreas", dt[, -"crs"]), "columns")
  expect_error(validateRegistry("studyAreas", rbind(dt, dt)),
               "duplicate key.*bathurstRAA")
  expect_error(validateRegistry("nope", dt), "unknown registry")
  rules <- chainRules()
  expect_error(validateRegistry("zoiRules", rbind(rules, rules[1])),
               "duplicate key.*road / fw / plan")
})

test_that("validateRegistry checks zoiRules ranges and countsStatus", {
  rules <- chainRules()
  expect_invisible(validateRegistry("zoiRules", rules))
  bad <- data.table::copy(rules)[1, zoiMaxM := 500]
  expect_error(validateRegistry("zoiRules", bad), "zoiMaxM < zoiM")
  bad <- data.table::copy(rules)[2, countsStatus := "active|built"]
  expect_error(validateRegistry("zoiRules", bad), "countsStatus.*built")
  ok <- data.table::copy(rules)[1, `:=`(zoiMaxM = 3000, countsStatus = NA_character_)]
  expect_invisible(validateRegistry("zoiRules", ok))
})

test_that("variantChain walks from the variant to its root", {
  fw <- chainFrameworks()
  expect_identical(variantChain("fw", "c", frameworks = fw), c("c", "b", "plan"))
  expect_identical(variantChain("fw", "plan", frameworks = fw), "plan")
  expect_identical(variantChain("bathurstCLDF", "plan"), "plan")
})

test_that("variantChain errors on a loop and on a missing parent", {
  loop <- chainFrameworks(c(plan = NA, a = "b", b = "c", c = "a"))
  expect_error(variantChain("fw", "a", frameworks = loop),
               "variant chain loops: a -> b -> c -> a")
  self <- chainFrameworks(c(plan = NA, a = "a"))
  expect_error(variantChain("fw", "a", frameworks = self), "variant chain loops")
  orphan <- chainFrameworks(c(plan = NA, b = "gone"))
  expect_error(variantChain("fw", "b", frameworks = orphan),
               "unknown parent variant.*gone")
  expect_error(variantChain("fw", "zzz", frameworks = chainFrameworks()),
               "unknown variant.*zzz")
})

test_that("resolveZoiRules: the most specific variant wins per type", {
  fw <- chainFrameworks()
  rules <- chainRules()
  res <- resolveZoiRules("fw", "c", rules = rules, frameworks = fw)
  expect_identical(nrow(res), 3L)
  expect_identical(anyDuplicated(res$type), 0L)
  expect_identical(res[type == "road"]$zoiM, 2000)
  expect_identical(res[type == "road"]$variant, "c")
  # The parent's other row comes through unchanged.
  expect_equal(res[type == "mine"], rules[type == "mine"], ignore_attr = TRUE)
  # A type defined only in the child variant is included.
  expect_identical(res[type == "pad"]$zoiM, 300)
  expect_identical(res[type == "pad"]$variant, "c")
  # From the root only the plan rows apply.
  plan <- resolveZoiRules("fw", "plan", rules = rules, frameworks = fw)
  expect_identical(plan[type == "road"]$zoiM, 1000)
  expect_setequal(plan$type, c("road", "mine"))
  # The middle variant b lists nothing, so it inherits the plan rows.
  b <- resolveZoiRules("fw", "b", rules = rules, frameworks = fw)
  expect_setequal(b$type, c("road", "mine"))
  # Rules of other frameworks are ignored.
  other <- data.table::copy(rules)[, framework := "other"]
  res2 <- resolveZoiRules("fw", "c", rules = rbind(rules, other), frameworks = fw)
  expect_identical(nrow(res2), 3L)
})

test_that("resolveZoiRules and variantChain filter by framework (regression)", {
  # Inside `[.data.table`, a bare `framework` is the column, so a filter
  # written `r[r$framework == framework]` kept every framework.
  fw <- chainFrameworks()
  rules <- chainRules()
  other <- data.table::data.table(
    type = c("road", "only"), framework = "other", variant = c("c", "plan"),
    zoiM = c(9999, 1), zoiMaxM = NA_real_, priority = c(9, 9),
    countsStatus = "active|inactive", source = NA_character_, evidence = "test fixture"
  )
  otherFw <- chainFrameworks(c(plan = NA, c = "plan"))[, framework := "other"]
  frameworks <- rbind(otherFw, fw)
  expect_identical(variantChain("fw", "c", frameworks = frameworks), c("c", "b", "plan"))
  expect_identical(variantChain("other", "c", frameworks = frameworks), c("c", "plan"))
  res <- resolveZoiRules("fw", "c", rules = rbind(other, rules), frameworks = frameworks)
  expect_setequal(res$type, c("road", "mine", "pad"))
  expect_true(all(res$framework == "fw"))
  expect_identical(res[type == "road"]$zoiM, 2000)
  res2 <- resolveZoiRules("other", "c", rules = rbind(other, rules), frameworks = frameworks)
  expect_setequal(res2$type, c("road", "only"))
  expect_identical(res2[type == "road"]$zoiM, 9999)
})

test_that("resolveZoiRules on the shipped registry gives one row per type", {
  res <- resolveZoiRules("bathurstCLDF", "plan")
  expect_identical(anyDuplicated(res$type), 0L)
  expect_identical(names(res), names(registryColumns("zoiRules")))
  expect_identical(res[type == "mineActive"]$zoiM, 14000)
})

test_that("shipped thresholds: three tiers per RAA, contiguous, Desirable lowest", {
  th <- registry("thresholds")[framework == "bathurstCLDF"]
  expect_setequal(th$unit, paste("Area", 1:5))
  for (u in unique(th$unit)) {
    t <- th[unit == u][order(tierOrder)]
    expect_identical(t$tier, c("Desirable", "Cautionary", "High Risk"), info = u)
    expect_identical(t$lower[1], 0, info = u)
    expect_identical(t$upper[1:2], t$lower[2:3], info = u)
    expect_identical(t$upper[3], Inf, info = u)
    expect_true(all(t$units == "km2"), info = u)
  }
  a2 <- th[unit == "Area 2"][order(tierOrder)]
  expect_identical(a2$lower, c(0, 4500, 9000))
})

test_that("sampleZoi is reproducible, in range, and leaves the RNG untouched", {
  rules <- data.table::data.table(
    type = c("a", "b", "c"), zoiM = c(100, 500, 0), zoiMaxM = c(NA, 1500, 10)
  )
  set.seed(42)
  before <- .Random.seed
  s1 <- sampleZoi(rules, seed = 7)
  expect_identical(.Random.seed, before)
  s2 <- sampleZoi(rules, seed = 7)
  expect_identical(s1$zoiUsedM, s2$zoiUsedM)
  expect_identical(s1$zoiUsedM[1], 100)
  expect_true(s1$zoiUsedM[2] >= 500 && s1$zoiUsedM[2] <= 1500)
  expect_true(s1$zoiUsedM[3] >= 0 && s1$zoiUsedM[3] <= 10)
  expect_false(identical(sampleZoi(rules, seed = 8)$zoiUsedM, s1$zoiUsedM))
  expect_false("zoiUsedM" %in% names(rules))
})

test_that("sampleZoi removes .Random.seed if it did not exist before", {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) saved <- get(".Random.seed", envir = globalenv())
  on.exit(if (had) assign(".Random.seed", saved, envir = globalenv()))
  if (had) rm(".Random.seed", envir = globalenv())
  rules <- data.table::data.table(type = "a", zoiM = 1, zoiMaxM = 2)
  sampleZoi(rules, seed = 1)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("quoted empty CSV fields become NA, so variantChain still works", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c(
    paste(names(registryColumns("frameworks")), collapse = ","),
    'fw,plan,"",areaUnionKm2,byType,unionPrecedence,separate,"",TRUE,"","","","","test fixture"'
  ), f)
  dt <- readRegistryFile("frameworks", f)
  expect_true(is.na(dt$parentVariant))
  expect_true(is.na(dt$specialFun))
  expect_true(is.na(dt$zoiScale))
  expect_true(is.na(dt$source))
  expect_identical(variantChain("fw", "plan", frameworks = dt), "plan")
})

test_that("empty strings in overrides become NA", {
  ov <- chainFrameworks(c(plan = ""))
  dt <- registry("frameworks", overrides = ov)
  expect_true(is.na(dt[framework == "fw"]$parentVariant))
  expect_identical(variantChain("fw", "plan", frameworks = dt), "plan")
})

test_that("integer columns in overrides become numeric", {
  ov <- data.table::data.table(
    studyArea = "bathurstRAA", jurisdiction = "NT", extentSource = "cldfRAA",
    unitSets = "cldfRAA", crs = "ESRI:102002", resM = 100L, source = NA_character_,
    evidence = "test override"
  )
  dt <- registry("studyAreas", overrides = ov)
  expect_identical(dt[studyArea == "bathurstRAA"]$resM, 100)
  r <- data.table::copy(chainRules())[, priority := as.integer(priority)]
  expect_true(is.integer(r$priority))
  expect_invisible(validateRegistry("zoiRules", r))
})

test_that("missing key values error, naming the column", {
  rules <- chainRules()
  bad <- data.table::copy(rules)[2, type := NA_character_]
  expect_error(validateRegistry("zoiRules", bad), "key column type has missing values")
  bad <- data.table::copy(rules)[1, variant := ""]
  expect_error(validateRegistry("zoiRules", bad), "key column variant has missing values")
  ov <- data.table::data.table(
    studyArea = NA_character_, jurisdiction = "NT", extentSource = "cldfRAA",
    unitSets = "cldfRAA", crs = "ESRI:102002", resM = 1, source = NA_character_,
    evidence = "test override"
  )
  expect_error(registry("studyAreas", overrides = ov),
               "key column studyArea has missing values")
  ov$studyArea <- ""
  expect_error(registry("studyAreas", overrides = ov),
               "key column studyArea has missing values")
})

test_that("duplicate keys compare columns, not pasted strings", {
  tm <- data.table::data.table(
    sourceFamily = c("a / b", "a"), sourceType = c("c", "b / c"),
    type = c("x", "y"), defersToCodeClass = NA_character_,
    source = NA_character_, evidence = "test fixture"
  )
  expect_invisible(validateRegistry("typeMaps", tm))
  # An override with one of these keys replaces only its own row.
  dt <- registry("typeMaps", overrides = tm)
  expect_identical(nrow(dt), nrow(registry("typeMaps")) + 2L)
  ov <- data.table::copy(tm[1])[, type := "z"]
  dt2 <- applyOverrides("typeMaps", dt, ov)
  expect_identical(nrow(dt2), nrow(dt))
  expect_identical(dt2[sourceFamily == "a / b"]$type, "z")
  expect_identical(dt2[sourceFamily == "a"]$type, "y")
  expect_error(validateRegistry("typeMaps", rbind(tm, tm[2])), "duplicate key")
})

test_that("a row needs source or evidence", {
  sa <- registry("studyAreas")
  bad <- data.table::copy(sa)[, `:=`(source = NA_character_, evidence = NA_character_)]
  expect_error(validateRegistry("studyAreas", bad), "neither source nor evidence")
  bad <- data.table::copy(sa)[, `:=`(source = "", evidence = "")]
  expect_error(validateRegistry("studyAreas", bad), "neither source nor evidence")
  # Every shipped row is sourced or labelled.
  for (nm in names(registryKeys())) {
    dt <- registry(nm)
    expect_false(any(is.na(dt$source) & is.na(dt$evidence)), info = nm)
  }
  # Shipped rows without a source say they are assumptions.
  for (nm in names(registryKeys())) {
    dt <- registry(nm)
    ev <- dt$evidence[is.na(dt$source)]
    expect_true(all(grepl("Assumption", ev)), info = nm)
  }
})

test_that("countsStatus with an empty entry errors clearly", {
  rules <- chainRules()
  for (cs in c("active||inactive", "|active", "active|", "")) {
    bad <- data.table::copy(rules)[1, countsStatus := cs]
    expect_error(validateRegistry("zoiRules", bad), "empty entry", info = cs)
  }
})

test_that("variantChain and resolveZoiRules validate their tables", {
  fw <- chainFrameworks()
  expect_error(variantChain("fw", "c", frameworks = fw[, -"metric"]), "columns")
  expect_error(variantChain("fw", "c", frameworks = rbind(fw, fw[3])), "duplicate key")
  rules <- chainRules()
  expect_error(resolveZoiRules("fw", "c", rules = rbind(rules, rules[1]),
                               frameworks = fw), "duplicate key")
  bad <- data.table::copy(rules)[1, zoiMaxM := 1]
  expect_error(resolveZoiRules("fw", "c", rules = bad, frameworks = fw), "zoiMaxM")
})

test_that("countsStatus none is a whole value: the type never counts", {
  rules <- registry("zoiRules")
  ok <- data.table::copy(rules)[1, countsStatus := "none"]
  expect_invisible(validateRegistry("zoiRules", ok))
  for (cs in c("none|active", "active|none", "none|none")) {
    bad <- data.table::copy(rules)[1, countsStatus := cs]
    expect_error(validateRegistry("zoiRules", bad), "none.*alone", info = cs)
  }
})
