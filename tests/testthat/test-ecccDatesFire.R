# ECCC dates, fire records and fire-input checks (Task 21). Small in-memory
# fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
rect <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0,
          x1, y1, x0, y1, x0, y0)
}
maps <- function() {
  rbind(registry("typeMaps"), data.table::data.table(
    sourceFamily = "eccc", sourceType = "MineX", type = "mineActive",
    defersToCodeClass = NA_character_, source = NA_character_,
    evidence = "test fixture"))
}
# The shipped sources with the fire coverage filled in (the shipped values wait
# for a live read): layer 103 is a snapshot with vintage 2024, layer 109 holds
# annual fire for 1985-2024.
srcs <- function(start109 = 1985L, end109 = 2024L, vintage = 2024L) {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFire40", `:=`(coverageStart = 1985, coverageEnd = vintage)]
  s[sourceKey == "ecccFireHistory", `:=`(coverageStart = start109, coverageEnd = end109)]
  s
}
polysDates <- function(Year_added, HDYR) {
  n <- length(Year_added)
  v <- terra::vect(vapply(seq_len(n), function(i) rect(i * 200, 0, i * 200 + 100, 100), ""),
                   crs = crs)
  v$OBJECTID <- seq_len(n)
  v$Class <- "MineX"
  v$Year_added <- Year_added
  v$HDYR <- HDYR
  v
}
fireLayer <- function(field, values, n = length(values)) {
  v <- terra::vect(vapply(seq_len(n), function(i) rect(i * 20, 0, i * 20 + 10, 10), ""),
                   crs = crs)
  v$OBJECTID <- seq_len(n)
  v[[field]] <- values
  v
}

test_that("dates: blank vs invalid, the fallback only where the primary is blank", {
  a <- adaptECCC(polys = polysDates(c("2015", ""), c("x", "2010")),
                 maps = maps())$features$attr
  a <- a[order(a$featureID)]
  expect_identical(a$yearOn, c(2015L, 2010L))
  # Row 1's invalid HDYR is never parsed; the basis records which field spoke.
  expect_identical(a$yearBasis, c("onset", "detection"))
  expect_error(adaptECCC(polys = polysDates("abc", "2010"), maps = maps()),
               "Year_added.*ecccHumanPolys:1.*abc")
  expect_error(adaptECCC(polys = polysDates(c("2015", ""), c("2010", "zz")), maps = maps()),
               "HDYR.*ecccHumanPolys:2.*zz")
  # Both blank: NA year, NA basis.
  b <- adaptECCC(polys = polysDates("", ""), maps = maps())$features$attr
  expect_true(is.na(b$yearOn) && is.na(b$yearBasis))
})

test_that("dates: years outside 1900 to the current year error, human and fire", {
  thisYear <- as.integer(format(Sys.Date(), "%Y"))
  expect_error(adaptECCC(polys = polysDates(c("1899", "2015"), "2000"), maps = maps()),
               "Year_added.*ecccHumanPolys:1.*1899")
  expect_error(adaptECCC(polys = polysDates(as.character(thisYear + 1L), "2000"),
                         maps = maps()), "Year_added")
  expect_error(adaptECCCFireHistory(fireLayer("YEAR", c(0, 9999)), srcs()),
               "YEAR.*ecccFireHistory:1.*ecccFireHistory:2")
  expect_error(adaptECCCFireHistory(fireLayer("YEAR", c(2000, NA)), srcs()),
               "YEAR.*missing.*ecccFireHistory:2")
  expect_error(adaptECCC(fire = fireLayer("FIRE_YR_PD", c("1985-1989", NA)), sources = srcs()),
               "FIRE_YR_PD.*missing.*ecccFire40:2")
})

test_that("layer 103 becomes fireSnapshot dated at the source vintage", {
  out <- adaptECCC(fire = fireLayer("FIRE_YR_PD", c("1985-1989", "2020-2024")),
                   sources = srcs())
  a <- out$features$attr[order(featureID)]
  expect_true(all(a$type == "fireSnapshot" & a$status == "active"))
  expect_identical(a$yearOn, c(2024L, 2024L))
  expect_identical(a$sourceDate, c("1985-1989", "2020-2024"))
  expect_identical(a$yearBasis, c("vintage", "vintage"))
  expect_identical(registry("disturbanceTypes")[type == "fireSnapshot"]$metricGroup, "fire")
  r <- registry("zoiRules")[type == "fireSnapshot" & framework == "ecccBoreal"]
  expect_identical(r$zoiM, 0)
  # No vintage on record: stop, never infer it from the records.
  expect_error(adaptECCC(fire = fireLayer("FIRE_YR_PD", "2020-2024"),
                         sources = registry("sources")), "ecccFire40.*vintage")
  expect_error(adaptECCC(fire = fireLayer("FIRE_YR_PD", "abcd"), sources = srcs()),
               "FIRE_YR_PD.*ecccFire40:1.*abcd")
})

test_that("annual fire: adaptECCCFireHistory is exported, dispatched and dated", {
  expect_true("adaptECCCFireHistory" %in% getNamespaceExports("northernDisturbance"))
  out <- adaptECCCFireHistory(fireLayer("YEAR", c(1970, 2015)), srcs(1950L, 2024L))
  a <- out$features$attr[order(featureID)]
  expect_true(all(a$type == "fire" & a$source == "ecccFireHistory"))
  expect_identical(a$yearOn, c(1970L, 2015L))
  expect_identical(a$yearBasis, c("onset", "onset"))
  expect_identical(nrow(out$overrides), 0L)
  s <- srcs()
  expect_identical(s[sourceKey == "ecccFireHistory"]$adapter, "adaptECCCFireHistory:fire")
  r <- runAdapters(list(ecccFireHistory = fireLayer("YEAR", c(2001, 2002))), s)
  expect_identical(sort(r$features$attr$featureID),
                   c("ecccFireHistory:1", "ecccFireHistory:2"))
})

test_that("featureColumns has yearBasis; other adapters leave it NA", {
  expect_identical(unname(featureColumns()["yearBasis"]), "character")
  x <- adaptECCC(polys = polysDates("2015", ""), maps = maps())$features
  expect_invisible(validateFeatures(x))
})

test_that("sources registry: coverage columns and fireKind are validated", {
  expect_true(all(c("coverageStart", "coverageEnd", "fireKind") %in%
                    names(registryColumns("sources"))))
  s <- srcs()
  expect_invisible(validateRegistry("sources", s))
  bad <- data.table::copy(s)
  bad[sourceKey == "ecccFireHistory", `:=`(coverageStart = 2000, coverageEnd = 1990)]
  expect_error(validateRegistry("sources", bad), "coverageStart.*ecccFireHistory")
  bad <- data.table::copy(s)
  bad[sourceKey == "ecccFireHistory", coverageEnd := 2024.5]
  expect_error(validateRegistry("sources", bad), "coverage.*whole")
  bad <- data.table::copy(s)
  bad[sourceKey == "ecccFireHistory", fireKind := "weekly"]
  expect_error(validateRegistry("sources", bad), "fireKind.*ecccFireHistory")
})

# --- checkFireInputs ---------------------------------------------------------
fireFeatures <- function(sourceKey = "ecccFireHistory", type = "fire", yearOn = 2022L) {
  g <- terra::vect(rect(0, 0, 10, 10), crs = crs)
  g$featureID <- "ff:1"
  addFeatures(newFeatures(),
              data.frame(featureID = "ff:1", type = type, status = "active",
                         yearOn = yearOn, source = sourceKey), g[, "featureID"])
}
chk <- function(x = fireFeatures(), year = 2024L, fireYear = NA, sources = srcs(),
                selected = "ecccFireHistory", treatment = "merged:40", prov = FALSE) {
  checkFireInputs(x, year = year, fireYear = fireYear, sources = sources,
                  selectedSources = selected, types = registry("disturbanceTypes"),
                  fireTreatment = treatment, allowProvisionalFire = prov)
}

test_that("checkFireInputs: snapshot only at its vintage (both directions error)", {
  x <- fireFeatures("ecccFire40", "fireSnapshot", 2024L)
  expect_no_error(chk(x, 2024L, selected = "ecccFire40"))
  expect_error(chk(x, 2020L, selected = "ecccFire40"), "ecccFire40.*vintage 2024.*2020")
  expect_error(chk(x, 2025L, selected = "ecccFire40"), "ecccFire40.*vintage 2024.*2025")
  s <- srcs(vintage = 2024L)
  expect_error(chk(x, 2023L, selected = "ecccFire40", sources = s), "vintage")
  expect_error(chk(x, 2025L, selected = "ecccFire40", sources = s), "vintage")
  # fireYear replaces the report year as F.
  expect_no_error(chk(x, 2020L, fireYear = 2024L, selected = "ecccFire40"))
  # A snapshot with zero records still errors at the wrong F.
  expect_error(chk(newFeatures(), 2020L, selected = "ecccFire40"), "vintage")
  # No vintage on record.
  expect_error(chk(x, 2024L, selected = "ecccFire40", sources = registry("sources")),
               "ecccFire40.*coverage")
})

test_that("checkFireInputs: annual fire needs [F-N+1, F] inside the coverage", {
  expect_no_error(chk(year = 2024L))
  expect_error(chk(year = 2024L, sources = srcs(1990L, 2024L)), "ecccFireHistory coverage is 1990 to 2024.*1985 to 2024")
  expect_error(chk(year = 2020L, sources = srcs(1985L, 2020L), fireYear = 2024L),
               "coverage")
  # merged:20 with F = 2024 checks 2005-2024 only.
  expect_no_error(chk(year = 2024L, sources = srcs(2005L, 2024L), treatment = "merged:20"))
  expect_error(chk(year = 2024L, sources = srcs(2006L, 2024L), treatment = "merged:20"),
               "2005")
  # F after the coverage end.
  expect_error(chk(year = 2030L), "coverage")
  # Provisional fire is the one way past a coverage gap, and it is reported.
  r <- suppressMessages(chk(year = 2030L, prov = TRUE))
  expect_true(r$provisional)
  expect_false(chk(year = 2024L)$provisional)
})

test_that("checkFireInputs: annual fire dated 2022 at report year 2020, fireYear 2024 passes", {
  x <- fireFeatures(yearOn = 2022L)
  expect_no_error(chk(x, year = 2020L, fireYear = 2024L))
})

test_that("checkFireInputs: a selected source with zero records and full coverage passes", {
  expect_no_error(chk(newFeatures(), year = 2024L))
  zi <- buildInfluence(newFeatures(), framework = "ecccBoreal", variant = "plan",
                       year = 2024L, sources = srcs(), selectedSources = "ecccFireHistory")
  expect_equal(nrow(zi), 0)
  # A selected source that is missing from the registry is not zero fire.
  expect_error(chk(newFeatures(), selected = "nope"), "unknown.*nope")
})

test_that("checkFireInputs: separate never checks; unselected fire sources are ignored", {
  expect_no_error(chk(year = 2030L, treatment = "separate"))
  expect_no_error(chk(newFeatures(), year = 2030L, selected = "ecccHumanLines"))
  expect_error(chk(treatment = "merged:0"), "fireTreatment")
})

test_that("checkFireInputs: both fire inventories selected is an error", {
  expect_error(chk(newFeatures(), selected = c("ecccFire40", "ecccFireHistory")),
               "ecccFire40.*ecccFireHistory")
})

test_that("buildInfluence: checks before subsetting, F sets the window, separate drops fire", {
  x <- fireFeatures(yearOn = 2022L)
  # Report year 2020, F = 2024: the 2022 fire is in the window and counts.
  z <- buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = 2020L,
                      fireYear = 2024L, sources = srcs(), selectedSources = "ecccFireHistory")
  expect_equal(sum(z$area_m2[z$type == "fire"]), 100)
  # Coverage error is raised from buildInfluence before anything is subset.
  expect_error(buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = 2024L,
                              sources = srcs(1990L, 2024L), selectedSources = "ecccFireHistory"),
               "coverage")
  # Provisional passes.
  expect_no_error(suppressMessages(buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = 2024L,
                                 sources = srcs(1990L, 2024L), selectedSources = "ecccFireHistory",
                                 allowProvisionalFire = TRUE)))
  # Bathurst (separate): a fire source with bad coverage never stops the run.
  expect_no_error(suppressMessages(
    buildInfluence(x, framework = "bathurstCLDF", variant = "plan", year = 2024L,
                   sources = srcs(2030L, 2031L), selectedSources = "ecccFireHistory")))
})
