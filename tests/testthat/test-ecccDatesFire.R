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
# The shipped sources with fire coverage for the fixtures: layer 103 is a
# snapshot with vintage 2024, layer 109 holds annual fire for 1985-2024.
srcs <- function(start109 = 1985L, end109 = 2024L, vintage = 2024L) {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFire40", `:=`(coverageStart = 1985, coverageEnd = vintage)]
  s[sourceKey == "ecccFireHistory", `:=`(coverageStart = start109, coverageEnd = end109)]
  s
}
# The shipped sources with no coverage for `key`.
noCoverage <- function(key) {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == key, `:=`(coverageStart = NA_real_, coverageEnd = NA_real_)]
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
  a <- adaptECCC(polys = polysDates(c("2015", ""), "2020"),
                 maps = maps())$features$attr
  a <- a[order(a$featureID)]
  expect_identical(a$yearOn, c(2015L, 2020L))
  # The basis records which field spoke.
  expect_identical(a$yearBasis, c("onset", "detection"))
  expect_error(adaptECCC(polys = polysDates("abc", "2020"), maps = maps()),
               "Year_added.*ecccHumanPolys:1.*abc")
  expect_error(adaptECCC(polys = polysDates(c("2015", ""), c("2020", "zz")), maps = maps()),
               "HDYR.*ecccHumanPolys:2.*zz")
})

test_that("dates: years outside 1900 to the current year error, human and fire", {
  thisYear <- as.integer(format(Sys.Date(), "%Y"))
  expect_error(adaptECCC(polys = polysDates(c("1899", "2015"), "2020"), maps = maps()),
               "Year_added.*ecccHumanPolys:1.*1899")
  expect_error(adaptECCC(polys = polysDates(as.character(thisYear + 1L), "2020"),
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
                         sources = noCoverage("ecccFire40")), "ecccFire40.*vintage")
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
  x <- adaptECCC(polys = polysDates("2015", "2020"), maps = maps())$features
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
                         yearOn = yearOn, origin = "observed",
                         source = sourceKey), g[, "featureID"])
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
  expect_error(chk(x, 2024L, selected = "ecccFire40", sources = noCoverage("ecccFire40")),
               "ecccFire40.*coverage")
})

test_that("adaptECCC: a snapshot whose records state another period than the registry stops", {
  fire <- function(...) adaptECCC(fire = fireLayer("FIRE_YR_PD", c(...)), sources = registry("sources"))
  # An older copy of layer 103: as a 2024 snapshot it would put 1981-1984 in and leave 2021-2024 out.
  expect_error(fire("1981-2020"),
               "ecccFire40.*FIRE_YR_PD.*1981 to 2020.*sources registry.*1985 to 2024")
  expect_error(fire("1986-2025", "1990"), "1986 to 2025.*1985 to 2024")
  expect_error(fire("1985-2023"), "1985 to 2023")
  expect_error(fire("1984-2024"), "1984 to 2024")
  # Records may state narrower periods when the layer as a whole agrees.
  a <- fire("1985-1989", "2001", "1990-2024")$features$attr
  expect_identical(a$yearOn, rep(2024L, 3))
  # With no first year in the registry, what the records state cannot be confirmed.
  s <- srcs()
  s[sourceKey == "ecccFire40", coverageStart := NA_real_]
  expect_error(adaptECCC(fire = fireLayer("FIRE_YR_PD", "1981-2024"), sources = s),
               "ecccFire40 has no coverageStart")
})

test_that("the shipped fire coverage: 1985-2024 for the snapshot, 1965-2024 for the yearly layer", {
  s <- registry("sources")
  # Read live 2026-12-17: FIRE_YR_PD is 1985-2024 on every record of layer 103.
  a <- adaptECCC(fire = fireLayer("FIRE_YR_PD", "1985-2024"), sources = s)$features
  expect_identical(a$attr$yearOn, 2024L)
  expect_no_error(chk(a, 2024L, selected = "ecccFire40", sources = s))
  expect_error(chk(a, 2024L, selected = "ecccFire40", sources = s, treatment = "merged:41"),
               "covers 1985 to 2024 but the fire window is 1984 to 2024.*misses 1984")
  # Layer 109 states no coverage: 1965-2024 is the project lead's assumption
  # (2026-12-17). It covers the 40-year and the 41-year window of 2024 and of 2005,
  # whose 41-year window starts in 1965; not those of 2004 or 2025.
  f <- fireFeatures("ecccFireHistory", "fire", 2000L)
  for (n in c("merged:40", "merged:41")) {
    for (y in c(2005L, 2024L)) expect_no_error(chk(f, y, sources = s, treatment = n))
    expect_error(chk(f, 2025L, sources = s, treatment = n), "coverage is 1965 to 2024")
  }
  expect_error(chk(f, 2004L, sources = s, treatment = "merged:41"),
               "coverage is 1965 to 2024 but the fire window is 1964 to 2004")
  expect_match(s[sourceKey == "ecccFireHistory"]$evidence, "Assumption")
})

test_that("checkFireInputs: an annual source without coverage stops", {
  s <- noCoverage("ecccFireHistory")
  expect_error(chk(fireFeatures("ecccFireHistory", "fire", 2022L), 2024L, sources = s),
               "ecccFireHistory has no coverageStart/coverageEnd")
})

# A snapshot is one merged layer dated at its vintage: its coverage must be the
# fire window exactly. `start` is its coverageStart (vintage 2024).
snapChk <- function(start = 1985, ..., treatment = "merged:40") {
  s <- srcs()
  s[sourceKey == "ecccFire40", coverageStart := start]
  chk(fireFeatures("ecccFire40", "fireSnapshot", 2024L), sources = s,
      selected = "ecccFire40", treatment = treatment, ...)
}

test_that("checkFireInputs: a snapshot without coverageStart is an error", {
  expect_error(snapChk(NA_real_),
               "ecccFire40 has no coverageStart.*fill it from the layer's metadata")
})

test_that("checkFireInputs: a snapshot covering exactly the window passes", {
  r <- snapChk(1985, treatment = "merged:40")
  expect_false(r$provisional)
  expect_identical(r$sources, "ecccFire40")
  expect_false(snapChk(1984, treatment = "merged:41")$provisional)
})

test_that("checkFireInputs: a snapshot that starts after the window misses years", {
  expect_error(snapChk(1985, treatment = "merged:41"),
               "ecccFire40.*covers 1985 to 2024.*1984 to 2024.*misses 1984$")
  expect_error(snapChk(1990, treatment = "merged:40"), "misses 1985 to 1989$")
})

test_that("checkFireInputs: a snapshot with fire older than the window is an error", {
  expect_error(snapChk(1984, treatment = "merged:40"),
               "ecccFire40.*covers 1984 to 2024.*1985 to 2024.*1984.*cannot be trimmed")
  expect_error(snapChk(1985, treatment = "merged:20"),
               "1985 to 2004.*cannot be trimmed")
})

test_that("checkFireInputs: allowProvisionalFire does not relax a snapshot's window", {
  expect_error(snapChk(1985, treatment = "merged:41", prov = TRUE), "misses 1984")
  expect_error(snapChk(1984, treatment = "merged:40", prov = TRUE), "cannot be trimmed")
  expect_error(snapChk(NA_real_, prov = TRUE), "coverageStart")
  expect_error(snapChk(1985, year = 2025L, prov = TRUE), "vintage 2024.*2025")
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

# --- Fix round 1 ---------------------------------------------------------------
bi <- function(x, ..., year = 2024L) {
  buildInfluence(x, framework = "ecccBoreal", variant = "plan", year = year, ...)
}

test_that("buildInfluence: merged fire without a sources registry is an error", {
  snap <- fireFeatures("ecccFire40", "fireSnapshot", 2024L)
  expect_error(bi(snap, year = 2023L), "sources")
  expect_error(bi(snap, year = 2025L), "sources")
  # An explicit selection with zero rows also needs the registry.
  expect_error(bi(newFeatures(), selectedSources = "ecccFireHistory"), "sources")
  # No fire and no selection: the registry may be omitted.
  expect_no_error(bi(newFeatures()))
  # Separate: never needed.
  expect_no_error(suppressMessages(
    buildInfluence(snap, framework = "bathurstCLDF", variant = "plan", year = 2023L,
                   sources = srcs())))
})

test_that("buildInfluence: a snapshot counts at its vintage, and errors on either side", {
  snap <- fireFeatures("ecccFire40", "fireSnapshot", 2024L)
  z <- bi(snap, sources = srcs(), selectedSources = "ecccFire40")
  expect_equal(sum(z$area_m2[z$type == "fireSnapshot"]), 100)
  expect_error(bi(snap, year = 2023L, sources = srcs(), selectedSources = "ecccFire40"),
               "vintage 2024")
  expect_error(bi(snap, year = 2025L, sources = srcs(), selectedSources = "ecccFire40"),
               "vintage 2024")
})

test_that("zero-row fire layers dispatch to empty valid features", {
  s <- srcs()
  for (spec in list(list("ecccFireHistory", "YEAR", c(2000, 2001)),
                    list("ecccFire40", "FIRE_YR_PD", c("1985-1989", "2020-2024")))) {
    empty <- fireLayer(spec[[2]], spec[[3]])[0, ]
    r <- runAdapters(setNames(list(empty), spec[[1]]), s)
    expect_equal(nrow(r$features$attr), 0)
    expect_invisible(validateFeatures(r$features))
    # Covered and selected: zero area. Uncovered: error.
    z <- bi(r$features, sources = s, selectedSources = spec[[1]])
    expect_equal(nrow(z), 0)
  }
  r <- runAdapters(list(ecccFireHistory = fireLayer("YEAR", 2000)[0, ]), srcs())
  expect_error(bi(r$features, sources = srcs(1990L, 2024L), selectedSources = "ecccFireHistory"),
               "coverage")
})

test_that("a fire source's fireKind must match its adapter", {
  s <- srcs()
  bad <- data.table::copy(s)
  bad[sourceKey == "ecccFireHistory", fireKind := NA_character_]
  expect_error(validateRegistry("sources", bad), "fireKind.*annual.*ecccFireHistory")
  bad <- data.table::copy(s)
  bad[sourceKey == "ecccFire40", fireKind := "annual"]
  expect_error(validateRegistry("sources", bad), "fireKind.*snapshot.*ecccFire40")
  # So a selected-empty check cannot be bypassed with a cleared or swapped kind.
  expect_error(chk(newFeatures(), sources = bad, selected = "ecccFire40"), "fireKind")
  # The shipped registry is consistent.
  expect_invisible(validateRegistry("sources", registry("sources")))
})

test_that("a snapshot vintage must be a real whole year", {
  for (v in c(9999, 2024.5, 1850)) {
    s <- srcs()
    s[sourceKey == "ecccFire40", coverageEnd := v]
    expect_error(validateRegistry("sources", s), "coverage")
    expect_error(adaptECCC(fire = fireLayer("FIRE_YR_PD", "2020-2024"), sources = s),
                 "coverageEnd.*ecccFire40")
  }
})

test_that("the raw fire period is stored as given", {
  a <- adaptECCC(fire = fireLayer("FIRE_YR_PD", c(" 1985-1989 ", "2024")),
                 sources = srcs())$features$attr[order(featureID)]
  expect_identical(a$sourceDate, c(" 1985-1989 ", "2024"))
})

test_that("a feature object from before yearBasis is upgraded at the entry points", {
  x <- fireFeatures(yearOn = 2022L)
  old <- x
  old$attr <- data.table::copy(x$attr)
  old$attr[, yearBasis := NULL]
  expect_false("yearBasis" %in% names(old$attr))
  z <- bi(old, sources = srcs(), selectedSources = "ecccFireHistory")
  expect_equal(sum(z$area_m2[z$type == "fire"]), 100)
  up <- queryFeatures(old, type = "fire")
  expect_true(all(is.na(up$attr$yearBasis)))
  expect_identical(up$attr$yearOn, 2022L)
  expect_identical(featuresAtYear(old, 2024L)$attr$yearOn, 2022L)
})

test_that("a zero-row human layer adapts to empty features", {
  expect_equal(nrow(adaptECCC(polys = polysDates("2015", "2020")[0, ], maps = maps())$features$attr), 0)
})

# --- Fix round 2 ---------------------------------------------------------------
test_that("an override cannot clear a shipped fire source out of the coverage check", {
  for (key in c("ecccFireHistory", "ecccFire40")) {
    expect_error(
      registry("sources", overrides = data.frame(sourceKey = key, adapter = NA_character_,
                                                 fireKind = NA_character_)),
      "fireKind")
  }
  # The through-builder case: the cleared registry never reaches the checker.
  expect_error(
    buildInfluence(newFeatures(), framework = "ecccBoreal", variant = "plan", year = 2024L,
                   sources = registry("sources", overrides = data.frame(
                     sourceKey = "ecccFireHistory", adapter = NA_character_,
                     fireKind = NA_character_)),
                   selectedSources = "ecccFireHistory"), "fireKind")
  # A cleared kind on a hand-built table is also stopped by the checker.
  s <- srcs()
  s[sourceKey == "ecccFireHistory", `:=`(adapter = NA_character_, fireKind = NA_character_)]
  expect_error(chk(newFeatures(), sources = s), "fireKind")
})

test_that("the snapshot sourceType stays trimmed while sourceDate is raw", {
  a <- adaptECCC(fire = fireLayer("FIRE_YR_PD", " 1985-2024 "), sources = srcs())$features$attr
  expect_identical(a$sourceType, "1985-2024")
  expect_identical(a$sourceDate, " 1985-2024 ")
})

test_that("checkFireInputs under separate does not touch the feature schema", {
  x <- fireFeatures()
  old <- x
  old$attr <- data.table::copy(x$attr)
  old$attr[, yearBasis := NULL]
  expect_no_error(chk(old, treatment = "separate"))
})

# --- Fix round 3 ---------------------------------------------------------------
test_that("swapping the shipped fire adapters and kinds is rejected", {
  swap <- data.frame(sourceKey = c("ecccFireHistory", "ecccFire40"),
                     adapter = c("adaptECCC:fire", "adaptECCCFireHistory:fire"),
                     fireKind = c("snapshot", "annual"),
                     coverageStart = c(2000, NA_real_), coverageEnd = c(2024, NA_real_))
  expect_error(registry("sources", overrides = swap), "shipped fire source")
  # An effective table built by hand reaches the builder's checker.
  s <- srcs()
  s[sourceKey == "ecccFireHistory", `:=`(adapter = "adaptECCC:fire", fireKind = "snapshot",
                                         coverageStart = 2000, coverageEnd = 2024)]
  s[sourceKey == "ecccFire40", `:=`(adapter = "adaptECCCFireHistory:fire", fireKind = "annual")]
  expect_error(buildInfluence(newFeatures(), framework = "ecccBoreal", variant = "plan",
                              year = 2024L, sources = s, selectedSources = "ecccFireHistory"),
               "shipped fire source")
  # A swapped adapter with the right-looking kind on a new key is stopped too.
  t <- srcs()
  t <- rbind(t, data.table::data.table(
    sourceKey = "other", url = NA_character_, geometry = "polygons", licence = NA_character_,
    jurisdiction = "NT", adapter = "adaptECCC:fire", coverageStart = NA_real_,
    coverageEnd = NA_real_, fireKind = "annual", inventory = NA_character_,
    coverageGroup = NA_character_, checksum = NA_character_, accessed = NA_character_, recordNamespace = NA_character_,
    source = NA_character_, evidence = "test"))
  t[sourceKey == "ecccFire40", adapter := NA_character_]
  expect_error(validateRegistry("sources", t), "fireKind|shipped")
})
