# Recovery and operating-life grammars, and the registry checks that use them.
# Status in a year (the former ageFeatures()) is tested in test-status.R.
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
    type = type, class = "linear", metricGroup = "human", defaultWidthM = NA_real_,
    recoveryRule = rule, inUse = TRUE, operatingLife = NA_character_,
    vegSeverity = NA_real_, vegSeverityBasis = NA_character_,
    vegPrescription = NA_character_, source = NA_character_, evidence = "test"))
}
lcRow <- function(s, id = "f1") s[s$featureID == id]

test_that("parseRecoveryRule follows the grammar", {
  expect_identical(parseRecoveryRule("linear:30@yearOn"),
                   list(kind = "linear", years = 30L, anchor = "yearOn"))
  expect_identical(parseRecoveryRule("fixedAge:20@closed"),
                   list(kind = "fixedAge", years = 20L, anchor = "closed"))
  expect_identical(parseRecoveryRule("fixedAge:9999@yearOn")$years, 9999L)
  expect_identical(parseRecoveryRule(NA_character_)$kind, "none")
  expect_identical(parseRecoveryRule("")$kind, "none")
  for (bad in c("linear:x@yearOn", "linear:@yearOn", "linear:0@yearOn", "linear:-3@yearOn",
                "linear:2.5@yearOn", "exp:10@yearOn", "fixedAge@yearOn",
                "linear:10:2@yearOn", "Linear:10@yearOn", "linear:10000@yearOn",
                "linear:10", "linear:10@Closed", "linear:10@yearOn@closed")) {
    expect_error(parseRecoveryRule(bad), bad, fixed = TRUE)
  }
  expect_error(parseRecoveryRule(c("linear:3@yearOn", "none")), "single")
})

test_that("parseOperatingLife follows the grammar", {
  expect_identical(parseOperatingLife("fixedLife:20"),
                   list(years = 20L, newType = NA_character_))
  expect_identical(parseOperatingLife("fixedLife:20>mineClosed"),
                   list(years = 20L, newType = "mineClosed"))
  expect_identical(parseOperatingLife(NA_character_),
                   list(years = NA_integer_, newType = NA_character_))
  expect_identical(parseOperatingLife("")$years, NA_integer_)
  for (bad in c("fixedLife:0", "fixedLife:", "fixedLife:2.5", "fixedLife:20>",
                "fixedLife:20>>a", "fixedLife:10000", "life:20", "fixedLife:20 > a")) {
    expect_error(parseOperatingLife(bad), bad, fixed = TRUE)
  }
  expect_error(parseOperatingLife(c("fixedLife:3", "")), "single")
})

test_that("observed yearOff, other statuses, future and unknown-age features do not recover", {
  x <- lcFeats("road", c(2000L, 2000L, 2000L, 2030L, NA),
               yearOff = c(2015L, NA, NA, NA, NA),
               status = c("active", "proposed", "removed", "active", "active"))
  s <- statusAt(x, 2020L, lcTypes("fixedAge:5@yearOn"))
  expect_false(lcRow(s, "f1")$present)
  expect_true(is.na(lcRow(s, "f1")$recovery))
  expect_identical(lcRow(s, "f2")$status, "proposed")
  expect_true(is.na(lcRow(s, "f2")$recovery))
  expect_identical(lcRow(s, "f3")$status, "removed")
  expect_false(lcRow(s, "f4")$present)
  expect_true(is.na(lcRow(s, "f4")$recoveredYear))
  expect_identical(lcRow(s, "f5")$status, "active")
  expect_false(lcRow(s, "f5")$clockStarted)
  # The object is not modified: an observed yearOff stays as it was.
  expect_identical(x$attr$yearOff, c(2015L, NA, NA, NA, NA))
})

test_that("no rule: no recovery, status unchanged; inactive features recover too", {
  x <- lcFeats("road", 2000L)
  s <- statusAt(x, 2050L, lcTypes(NA_character_))
  expect_true(is.na(s$recovery))
  expect_true(is.na(s$clockStarted))
  expect_identical(s$status, "active")
  y <- lcFeats("road", 2000L, status = "inactive")
  s <- statusAt(y, 2010L, lcTypes("linear:40@yearOn"))
  expect_equal(s$recovery, 0.25)
  expect_identical(s$status, "inactive")
})

test_that("statusAt stops on a type missing from the registry, and on a bad year", {
  x <- lcFeats("zzz", 2000L)
  expect_error(statusAt(x, 2020L, lcTypes("fixedAge:5@yearOn")), "zzz")
  expect_error(statusAt(lcFeats("road", 2000L), 2020.5, lcTypes(NA_character_)),
               "whole year")
  expect_error(statusAt(list(), 2020L), "disturbanceFeatures")
})

test_that("statusAt on an empty object gives an empty table", {
  s <- statusAt(newFeatures(), 2020L)
  expect_identical(nrow(s), 0L)
  expect_identical(names(s), c("featureID", "present", "status", "type", "entryYear",
                               "closedYear", "recovery", "recoveredYear", "clockStarted"))
})

test_that("validateRegistry rejects a bad recoveryRule; the shipped registry has none set", {
  expect_error(lcTypes("linear:x@yearOn"), "recoveryRule")
  expect_error(lcTypes("exp:3@yearOn"), "exp:3")
  expect_error(lcTypes("linear:30"), "recoveryRule")
  expect_no_error(lcTypes("linear:30@yearOn"))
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
