# Small in-memory fixtures in ESRI:102002; no network.
lcSq <- function(x0, y0 = 0, s = 500) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x0 + s, y0,
          x0 + s, y0 + s, x0, y0 + s, x0, y0)
}
lcFeats <- function(type, yearOn, yearOff = NA_integer_, status = "active") {
  n <- length(yearOn)
  id <- paste0("f", seq_len(n))
  attr <- data.frame(featureID = id, type = type, status = status,
                     yearOn = as.integer(yearOn),
                     yearOff = rep(as.integer(yearOff), length.out = n))
  g <- terra::vect(vapply(seq_len(n), function(i) lcSq(i * 1000), ""),
                   crs = "ESRI:102002")
  g$featureID <- id
  addFeatures(newFeatures(), attr, g)
}
lcTypes <- function(rule, type = "road") {
  registry("disturbanceTypes", data.frame(
    type = type, class = "linear", metricGroup = "human", defaultWidthM = NA_real_, recoveryRule = rule,
    vegSeverity = NA_real_, vegSeverityBasis = NA_character_,
    vegPrescription = NA_character_, source = NA_character_, evidence = "test"))
}
lcRow <- function(x, id = "f1") x$attr[x$attr$featureID == id]

test_that("parseRecoveryRule follows the grammar", {
  expect_identical(parseRecoveryRule("linear:30"), list(kind = "linear", years = 30L))
  expect_identical(parseRecoveryRule("fixedAge:20"), list(kind = "fixedAge", years = 20L))
  expect_identical(parseRecoveryRule(NA_character_), list(kind = "none", years = NA_integer_))
  expect_identical(parseRecoveryRule(""), list(kind = "none", years = NA_integer_))
  for (bad in c("linear:x", "linear:", "linear:0", "linear:-3", "linear:2.5",
                "exp:10", "fixedAge", "linear:10:2", "Linear:10")) {
    expect_error(parseRecoveryRule(bad), bad, fixed = TRUE)
  }
  expect_error(parseRecoveryRule(c("linear:3", "none")), "single")
})

test_that("fixedAge recovers at exactly N years", {
  x <- lcFeats("road", 2000L)
  tp <- lcTypes("fixedAge:20")
  a <- ageFeatures(x, 2019L, tp)
  expect_equal(lcRow(a)$recovery, 0)
  expect_identical(lcRow(a)$status, "active")
  expect_true(is.na(lcRow(a)$yearOff))
  b <- ageFeatures(x, 2020L, tp)
  expect_equal(lcRow(b)$recovery, 1)
  expect_identical(lcRow(b)$status, "recovered")
  expect_identical(lcRow(b)$yearOff, 2020L)
  expect_s3_class(b, "disturbanceFeatures")
  expect_identical(nrow(b$attr), 1L)
  expect_equal(nrow(b$polygons), 1)
})

test_that("linear recovers in proportion and caps at 1", {
  x <- lcFeats("road", 2000L)
  tp <- lcTypes("linear:40")
  expect_equal(lcRow(ageFeatures(x, 2010L, tp))$recovery, 0.25)
  expect_identical(lcRow(ageFeatures(x, 2010L, tp))$status, "active")
  expect_equal(lcRow(ageFeatures(x, 2000L, tp))$recovery, 0)
  r <- ageFeatures(x, 2045L, tp)
  expect_equal(lcRow(r)$recovery, 1)
  expect_identical(lcRow(r)$status, "recovered")
  expect_identical(lcRow(r)$yearOff, 2045L)
})

test_that("none leaves recovery NA and status unchanged; inactive is aged too", {
  x <- lcFeats("road", 2000L)
  a <- ageFeatures(x, 2050L, lcTypes(NA_character_))
  expect_true(is.na(lcRow(a)$recovery))
  expect_identical(lcRow(a)$status, "active")
  y <- lcFeats("road", 2000L, status = "inactive")
  b <- ageFeatures(y, 2010L, lcTypes("linear:40"))
  expect_equal(lcRow(b)$recovery, 0.25)
  expect_identical(lcRow(b)$status, "inactive")
})

test_that("observed yearOff, other statuses, future and unknown-age features are untouched", {
  x <- lcFeats("road", c(2000L, 2000L, 2000L, 2030L, NA),
               yearOff = c(2015L, NA, NA, NA, NA),
               status = c("active", "proposed", "removed", "active", "active"))
  a <- ageFeatures(x, 2020L, lcTypes("fixedAge:5"))
  expect_identical(lcRow(a, "f1")$yearOff, 2015L)
  expect_identical(lcRow(a, "f1")$status, "active")
  expect_true(is.na(lcRow(a, "f1")$recovery))
  expect_true(is.na(lcRow(a, "f2")$recovery))
  expect_identical(lcRow(a, "f2")$status, "proposed")
  expect_true(is.na(lcRow(a, "f3")$recovery))
  expect_true(is.na(lcRow(a, "f4")$recovery))
  expect_true(is.na(lcRow(a, "f5")$recovery))
  expect_identical(lcRow(a, "f5")$status, "active")
})

test_that("a future observed yearOff is not overwritten", {
  x <- lcFeats("road", 2000L, yearOff = 2030L)
  a <- ageFeatures(x, 2020L, lcTypes("fixedAge:5"))
  expect_identical(lcRow(a)$yearOff, 2030L)
  expect_identical(lcRow(a)$status, "active")
})

test_that("ageFeatures stops on a type missing from the registry, and on a bad year", {
  x <- lcFeats("zzz", 2000L)
  expect_error(ageFeatures(x, 2020L, lcTypes("fixedAge:5")), "zzz")
  expect_error(ageFeatures(x, 2020.5, lcTypes("fixedAge:5")), "whole year")
  expect_error(ageFeatures(list(), 2020L), "disturbanceFeatures")
})

test_that("ageFeatures on an empty object returns it", {
  a <- ageFeatures(newFeatures(), 2020L)
  expect_identical(nrow(a$attr), 0L)
})

test_that("validateRegistry rejects a bad recoveryRule; the shipped registry has none set", {
  expect_error(lcTypes("linear:x"), "recoveryRule")
  expect_error(lcTypes("exp:3"), "exp:3")
  expect_no_error(lcTypes("linear:30"))
  expect_true(all(is.na(registry("disturbanceTypes")$recoveryRule)))
})

test_that("checkRegistryOverrides checks the shape and names the caller", {
  expect_null(checkRegistryOverrides(NULL))
  ov <- list(zoiRules = data.frame())
  expect_identical(checkRegistryOverrides(ov, "modX"), ov)
  expect_error(checkRegistryOverrides(list(source = 1), "modX"),
               "modX: registryOverrides has unknown registry name\\(s\\): source")
  expect_error(checkRegistryOverrides(data.frame(a = 1), "modX"),
               "modX: registryOverrides must be a named list")
  expect_error(checkRegistryOverrides(list(1)), "module: registryOverrides must be")
})
