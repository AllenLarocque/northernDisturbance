# tierOf(), collectMetrics(), annualTiers(), tierCrossings(), crossingSummary()
# and tierOccupancy(). Synthetic values only; the boundaries are the published
# thresholds in the shipped registry (Bathurst Area 1: 6,000 / 12,000 km2;
# ECCC NT1: 35 %).

# Logical index built outside `[`: inside `[.data.table` the names would be the columns.
ladderOf <- function(fw, un, me) {
  th <- registry("thresholds")
  keep <- th$framework == fw & th$unit == un & th$metric == me
  th[keep]
}
area1 <- function() ladderOf("bathurstCLDF", "Area 1", "totalDisturbanceKm2")
nt1 <- function() ladderOf("ecccBoreal", "NT1", "totalDisturbedPct")
TH <- function() registry("thresholds")

# frameworkMetrics rows: one required (type NA) row per value.
mRows <- function(value, year, replicate = 1L, unit = "Area 1", scenario = "s1",
                  framework = "bathurstCLDF", metric = "totalDisturbanceKm2",
                  type = NA_character_, units = "km2", variant = "plan") {
  n <- max(length(value), length(year), length(unit), length(metric), length(type))
  data.table::data.table(
    run = scenario, scenario = scenario, replicate = as.integer(replicate),
    year = as.integer(rep_len(year, n)), framework = framework, variant = variant,
    herd = NA_character_, unit = rep_len(unit, n), type = rep_len(type, n),
    metric = rep_len(metric, n), value = as.double(rep_len(value, n)),
    units = units, tier = NA_character_, calibrated = NA)
}
# Bathurst totals of one replicate over the report years 2025, 2030, 2035.
bath <- function(values, replicate = 1L, years = c(2025L, 2030L, 2035L), ...) {
  mRows(values, years, replicate = replicate, ...)
}
# The three ECCC percent rows of one replicate, per year, for units NT1 and Sahtu.
nt1Rows <- function(total, replicate = 1L, years = 2024L, scenario = "n1",
                    units = c("NT1", "Sahtu")) {
  do.call(rbind, lapply(seq_along(years), function(i) do.call(rbind, lapply(units, function(u) {
    mRows(c(10, total[i] - 10, total[i]), years[i], replicate = replicate,
          unit = u, scenario = scenario, framework = "ecccBoreal",
          metric = c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct"),
          units = "pct")
  }))))
}

# Reporting units as northStudyArea gives them (framework: "|"-separated).
bathUnits <- function(units = "Area 1") {
  data.table::data.table(unitSet = "cldfRAA", unit = units, framework = "bathurstCLDF")
}
nt1Units <- function() {
  data.table::data.table(unitSet = c("nt1Range", "nt1Regions"), unit = c("NT1", "Sahtu"),
                         framework = c("ecccBoreal", "ecccBoreal|gnwtBoreal2019"))
}

# A whole manifest as tools/scenarios.R writes it (the fields used here).
manifestOf <- function(scenario = "s1", replicate = 1L, replicates = 4L, ndRef = "abc123",
                       fire = "frozen:2024", studyArea = "bathurstRAA",
                       frameworks = "bathurstCLDF/plan", start = 2025L, end = 2035L,
                       interval = 5L) {
  data.table::data.table(
    name = c("row.scenario", "row.studyArea", "row.frameworks", "row.start", "row.end",
             "row.reportInterval", "row.replicates", "replicate", "runSeed", "ndRef",
             "fireTreatment", "publishable", "formatVersion"),
    value = c(scenario, studyArea, frameworks, start, end,
              if (is.na(interval)) NA else interval, replicates, replicate,
              1000 + replicate, ndRef, fire, "TRUE", "2"))
}
# The expected manifest of each replicate: a function of k.
expectFor <- function(...) {
  args <- list(...)
  function(k) {
    m <- do.call(manifestOf, c(list(replicate = k), args))
    stats::setNames(m$value, m$name)
  }
}
nt1Expect <- function(...) {
  expectFor(scenario = "n1", studyArea = "nt1Boreal", frameworks = "ecccBoreal/plan",
            start = 2024L, end = 2030L, interval = 6L, ...)
}
collect <- function(root, scenario = "s1", expected = expectFor(), units = bathUnits(), ...) {
  collectMetrics(root, scenario, expected, units = units, ...)
}
# Writes a replicate as tools/scenarios.R lays it out: <root>/<scenario>/r<k>/.
writeRep <- function(root, metrics, manifest, scenario = "s1", k = 1L, done = TRUE) {
  d <- file.path(root, scenario, paste0("r", k))
  dir.create(file.path(d, "frameworkReport"), recursive = TRUE, showWarnings = FALSE)
  if (!is.null(metrics)) {
    data.table::fwrite(metrics, file.path(d, "frameworkReport", "frameworkMetrics.csv"), na = "NA")
  }
  if (!is.null(manifest)) data.table::fwrite(manifest, file.path(d, "manifest.csv"), na = "NA")
  if (done) writeLines("2026-12-18T00:00:00+0000", file.path(d, "DONE"))
  invisible(d)
}

# The risk-set fixture: A at or above High Risk at baseline, B crossing in
# 2030, C never crossing, D failed (no DONE).
riskSet <- function(root) {
  writeRep(root, bath(c(12500, 13000, 13500), 1L), manifestOf(replicate = 1L), k = 1L)
  writeRep(root, bath(c(8000, 12500, 12600), 2L), manifestOf(replicate = 2L), k = 2L)
  writeRep(root, bath(c(8000, 9000, 9500), 3L), manifestOf(replicate = 3L), k = 3L)
  writeRep(root, bath(c(8000, 9000, 9500), 4L), manifestOf(replicate = 4L), k = 4L,
           done = FALSE)
  root
}
completeStatus <- function(replicate = 1L, scenario = "s1") {
  data.table::data.table(scenario = scenario, replicate = replicate, status = "complete",
                         expected = TRUE, reason = "")
}

# ---- tierOf: one boundary evaluator ----

test_that("tierOf: the plan boundaries, upperInclusive honoured", {
  expect_identical(tierOf(c(0, 5999.99, 6000, 12000, 12000.01), area1()),
                   c("Desirable", "Desirable", "Cautionary", "Cautionary", "High Risk"))
  expect_identical(tierOf(c(34.99, 35, 35.01), nt1()), c("Meets", "Meets", "Below"))
  th <- area1()
  th$upperInclusive[th$tier == "Cautionary"] <- FALSE
  expect_identical(tierOf(12000, th), "High Risk")
})

test_that("tierOf equals the tier assignTier() writes, for every fixture value", {
  vals <- c(0, 5999.99, 6000, 8000, 9000, 12000, 12000.01, 12500, 13000, 13500)
  expect_identical(tierOf(vals, area1()), assignTier(mRows(vals, 2025L))$tier)
  pct <- c(0, 10, 34.99, 35, 35.01, 60)
  rows <- mRows(pct, 2024L, unit = "NT1", framework = "ecccBoreal",
                metric = "totalDisturbedPct", units = "pct")
  expect_identical(tierOf(pct, nt1()), assignTier(rows)$tier)
})

test_that("tierOf: stops on bad values and bad ladders", {
  expect_error(tierOf(NA_real_, area1()), "tierOf: .*NA")
  expect_error(tierOf(Inf, area1()), "tierOf: .*non-finite")
  expect_error(tierOf(-1, area1()), "below the lowest tier")
  gap <- area1()
  gap$lower[gap$tier == "Cautionary"] <- 6100
  expect_error(tierOf(1, gap), "gap or overlap")
  expect_error(tierOf(1, TH()), "one framework / unit / metric")
  na <- area1()
  na$upperInclusive[1] <- NA
  expect_error(tierOf(1, na), "upperInclusive")
})

# ---- collectMetrics: status ----

test_that("collectMetrics: complete, failed, stale and unexpected replicates", {
  root <- riskSet(withr::local_tempdir())
  # r5: stale (another ndRef); r9: not an expected replicate.
  writeRep(root, bath(c(1, 2, 3), 5L), manifestOf(replicate = 5L, ndRef = "old"), k = 5L)
  writeRep(root, bath(c(1, 2, 3), 9L), manifestOf(replicate = 9L), k = 9L)
  out <- collect(root, replicates = 1:5)
  st <- out$status
  expect_identical(st$replicate, c(1L, 2L, 3L, 4L, 5L, 9L))
  expect_identical(st$status, c("complete", "complete", "complete", "failed", "stale",
                                "unexpected"))
  expect_identical(st$expected, c(rep(TRUE, 5), FALSE))
  expect_match(st$reason[st$replicate == 4L], "DONE")
  expect_match(st$reason[st$replicate == 5L], "ndRef")
  expect_identical(sort(unique(out$metrics$replicate)), 1:3)
  expect_identical(names(out$metrics), northernDisturbance:::metricsColumns)
  expect_identical(sort(unique(out$manifests$replicate)), 1:3)
  expect_true(all(c("replicate", "name", "value") %in% names(out$manifests)))
  # The scope it checked against, for the tier functions.
  expect_identical(out$years, c(2025L, 2030L, 2035L))
  expect_identical(out$units$unit, "Area 1")
})

test_that("collectMetrics: the manifest is compared on both name sets and every value", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  extra <- rbind(manifestOf(replicate = 2L), data.table::data.table(name = "module.old", value = "x"))
  writeRep(root, bath(c(1, 2, 3), 2L), extra, k = 2L)
  writeRep(root, bath(c(1, 2, 3), 3L), manifestOf(replicate = 3L), k = 3L)
  more <- function(k) c(expectFor()(k), if (k == 3L) c(module.new = "y"))
  out <- collect(root, expected = more, replicates = 1:3)
  expect_identical(out$status$status, c("complete", "stale", "stale"))
  expect_match(out$status$reason[2], "module.old")
  expect_match(out$status$reason[3], "module.new")
})

test_that("collectMetrics: expected is the whole current manifest per replicate, with its identity", {
  root <- riskSet(withr::local_tempdir())
  expect_error(collect(root, expected = expectFor()(1L)), "function")
  expect_error(collect(root, expected = function(k) c(expectFor()(k), row.scenario = "s2")[-1]),
               "row.scenario")
  wrongRep <- function(k) { e <- expectFor()(k); e[["replicate"]] <- "1"; e }
  expect_error(collect(root, expected = wrongRep, replicates = 1:2), "replicate")
  noRef <- function(k) { e <- expectFor()(k); e[["ndRef"]] <- NA; e }
  expect_error(collect(root, expected = noRef), "ndRef")
  # Replicate IDs default to 1:row.replicates.
  expect_identical(collect(root)$status$replicate, 1:4)
})

test_that("collectMetrics: the writer's mandatory manifest fields are required, in both manifests", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  for (f in c("formatVersion", "runSeed", "row.start", "row.end", "row.reportInterval")) {
    drop <- function(k) { e <- expectFor()(k); e[names(e) != f] }
    expect_error(collect(root, expected = drop, replicates = 1L), f)
  }
  # Missing in the saved manifest only: stale.
  m <- manifestOf(replicate = 1L)
  writeRep(root, bath(c(1, 2, 3), 1L), m[m$name != "runSeed"], k = 1L)
  out <- collect(root, replicates = 1L)
  expect_identical(out$status$status, "stale")
  expect_match(out$status$reason, "runSeed")
  # A present, empty interval is one report at start.
  writeRep(root, bath(1, 1L, years = 2025L), manifestOf(replicate = 1L, end = 2025L, interval = NA),
           k = 1L)
  out <- collect(root, expected = expectFor(end = 2025L, interval = NA), replicates = 1L)
  expect_identical(out$status$status, "complete")
  expect_identical(out$years, 2025L)
})

test_that("collectMetrics: a unit set with no admitted units is fine if the framework has some", {
  root <- withr::local_tempdir()
  # The regional filter admitted no unit of the layer: only the whole range reports.
  n <- nt1Rows(c(20, 40), years = c(2024L, 2030L), units = "NT1")
  man <- manifestOf("n1", 1L, 1L, studyArea = "nt1Boreal", frameworks = "ecccBoreal/plan",
                    start = 2024L, end = 2030L, interval = 6L)
  writeRep(root, n, man, scenario = "n1")
  rangeOnly <- nt1Units()[unit == "NT1"]
  out <- collect(root, "n1", nt1Expect(replicates = 1L), units = rangeOnly)
  expect_identical(out$status$status, "complete")
  expect_identical(out$units$unit, "NT1")
  # No admitted unit at all for the framework: stop.
  expect_error(collect(root, "n1", nt1Expect(replicates = 1L), units = rangeOnly[0]),
               "no reporting units.*ecccBoreal")
})

test_that("collectMetrics: a missing or malformed manifest or metrics file fails the replicate; a check hook can fail it", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, 2, 3), 1L), NULL, k = 1L)
  writeRep(root, NULL, manifestOf(replicate = 2L), k = 2L)
  writeRep(root, bath(c(1, 2, 3), 3L), manifestOf(replicate = 3L), k = 3L)
  out <- collect(root, replicates = 1:4)
  expect_identical(out$status$status, c("failed", "failed", "complete", "failed"))
  expect_match(out$status$reason[1], "manifest")
  expect_match(out$status$reason[2], "frameworkMetrics")
  expect_match(out$status$reason[4], "not run")
  hook <- function(dir, replicate) if (replicate == 3L) "inputs changed" else TRUE
  out <- collect(root, replicates = 1:4, check = hook)
  expect_identical(out$status$status[3], "failed")
  expect_match(out$status$reason[3], "inputs changed")
})

test_that("collectMetrics: ragged manifest records fail the replicate", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  m <- manifestOf(replicate = 1L)
  # A two-column header over three-field records: read.csv would take the
  # first field as row names.
  writeLines(c("name,value", paste0("x", seq_len(nrow(m)), ",", m$name, ",", m$value)),
             file.path(root, "s1", "r1", "manifest.csv"))
  out <- collect(root, replicates = 1L)
  expect_identical(out$status$status, "failed")
  expect_match(out$status$reason, "malformed")
})

test_that("collectMetrics: a metrics record the reader would discard stops the call", {
  root <- withr::local_tempdir()
  d <- writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  cat("s1,s1\n", file = file.path(d, "frameworkReport", "frameworkMetrics.csv"), append = TRUE)
  expect_error(collect(root, replicates = 1L), "frameworkMetrics.csv")
})

# ---- collectMetrics: the grid ----

test_that("collectMetrics: contribution rows are sparse but unique on the full key, inside the grid", {
  root <- withr::local_tempdir()
  m <- rbind(bath(c(300, 400, 500), 1L),
             mRows(c(100, 150, 50), 2030L, type = c("settlement", "mineActive", "roadAll"),
                   metric = "typeContributionKm2"))
  writeRep(root, m, manifestOf(replicate = 1L), k = 1L)
  out <- collect(root, replicates = 1L)
  expect_identical(out$status$status, "complete")
  expect_identical(sum(out$metrics$metric == "typeContributionKm2"), 3L)
  dup <- rbind(m, mRows(1, 2030L, type = "settlement", metric = "typeContributionKm2"))
  writeRep(root, dup, manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "duplicate contribution.*settlement")
  # A contribution of a unit, year or framework outside the report grid.
  for (bad in list(mRows(1, 2030L, unit = "Area 9", type = "settlement", metric = "typeContributionKm2"),
                   mRows(1, 2031L, type = "settlement", metric = "typeContributionKm2"),
                   mRows(1, 2030L, framework = "ecccBoreal", type = "settlement",
                         metric = "typeContributionKm2"))) {
    writeRep(root, rbind(bath(c(300, 400, 500), 1L), bad), manifestOf(replicate = 1L), k = 1L)
    expect_error(collect(root, replicates = 1L), "contribution rows outside the report grid")
  }
})

test_that("collectMetrics: the required grid comes from the schedule and the reporting units", {
  root <- withr::local_tempdir()
  # Area 2 lacks its 2035 total.
  m <- rbind(bath(c(1, 2, 3), 1L), bath(c(1, 2), 1L, years = c(2025L, 2030L), unit = "Area 2"))
  writeRep(root, m, manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L, units = bathUnits(c("Area 1", "Area 2"))),
               "missing required.*2035.*Area 2")
  # A unit of the reporting scope with no rows at all.
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L, units = bathUnits(c("Area 1", "Area 2"))),
               "missing required.*Area 2")
  # The baseline year missing from every replicate.
  writeRep(root, bath(c(2, 3), 1L, years = c(2030L, 2035L)), manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "missing required.*2025")
  # A header-only file.
  writeRep(root, bath(1, 1L, years = 2025L)[0], manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "missing required")
  # Explicit years replace the schedule.
  expect_error(collect(root, replicates = 1L, years = 2025L), "missing required.*2025")
  writeRep(root, bath(c(1, 2), 1L, years = c(2025L, 2030L)), manifestOf(replicate = 1L), k = 1L)
  expect_identical(collect(root, replicates = 1L, years = c(2025L, 2030L))$status$status,
                   "complete")
  expect_error(collect(root, replicates = 1L, years = 2025L), "not in the report grid.*2030")
  # Across replicates: r2 lacks 2035.
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  writeRep(root, bath(c(1, 2), 2L, years = c(2025L, 2030L)), manifestOf(replicate = 2L), k = 2L)
  expect_error(collect(root, replicates = 1:2), "missing required.*replicate 2.*2035")
  # A duplicate required row.
  writeRep(root, rbind(bath(c(1, 2, 3), 2L), bath(4, 2L, years = 2030L)),
           manifestOf(replicate = 2L), k = 2L)
  expect_error(collect(root, replicates = 1:2), "duplicate required.*2030")
  # Reporting units of a unit set of the scope must be given.
  expect_error(collect(root, replicates = 1:2, units = bathUnits()[0]), "no reporting units.*bathurstCLDF")
})

test_that("collectMetrics: an ECCC replicate needs all three percent metrics in every unit", {
  root <- withr::local_tempdir()
  n <- nt1Rows(c(20, 40), years = c(2024L, 2030L))
  writeRep(root, n[n$metric != "fireDisturbedPct"], manifestOf("n1", 1L, 1L, studyArea = "nt1Boreal",
           frameworks = "ecccBoreal/plan", start = 2024L, end = 2030L, interval = 6L), scenario = "n1")
  expect_error(collect(root, "n1", nt1Expect(replicates = 1L), units = nt1Units()),
               "missing required.*fireDisturbedPct")
})

test_that("collectMetrics: a child variant inherits its metric", {
  root <- withr::local_tempdir()
  fw <- rbind(registry("frameworks"), data.table::data.table(
    framework = "bathurstCLDF", variant = "wider", parentVariant = "plan",
    metric = NA_character_, bufferRule = "uniform:1000", mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = NA, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  writeRep(root, bath(c(1, 2, 3), 1L, variant = "wider"),
           manifestOf(replicate = 1L, frameworks = "bathurstCLDF/wider"), k = 1L)
  out <- collect(root, expected = expectFor(frameworks = "bathurstCLDF/wider"), replicates = 1L,
                 frameworks = fw)
  expect_identical(out$status$status, "complete")
})

test_that("collectMetrics: stops on non-finite values and on rows of another scenario or replicate", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, NA, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "non-finite")
  writeRep(root, bath(c(1, 2, 3), 2L), manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "replicate 2.*r1")
  writeRep(root, bath(c(1, 2, 3), 1L, scenario = "other"), manifestOf(replicate = 1L), k = 1L)
  expect_error(collect(root, replicates = 1L), "scenario other")
})

test_that("collectMetrics: fire = none gives no fire or total percent rows", {
  root <- withr::local_tempdir()
  man <- function(k) manifestOf("n1", k, 2L, fire = "none", studyArea = "nt1Boreal",
                                frameworks = "ecccBoreal/plan", start = 2024L, end = 2030L,
                                interval = 6L)
  writeRep(root, nt1Rows(c(20, 40), years = c(2024L, 2030L)), man(1L), scenario = "n1")
  # Without the fire rows too: their omission is allowed.
  n <- nt1Rows(c(20, 40), 2L, years = c(2024L, 2030L))
  writeRep(root, n[n$metric == "humanDisturbedPct"], man(2L), scenario = "n1", k = 2L)
  out <- collect(root, "n1", nt1Expect(replicates = 2L, fire = "none"), units = nt1Units())
  expect_identical(out$status$status, c("complete", "complete"))
  expect_identical(unique(out$metrics$metric), "humanDisturbedPct")
  cr <- tierCrossings(out, TH())
  expect_false("totalDisturbedPct" %in% cr$crossings$metric)
  expect_identical(nrow(tierOccupancy(out, TH())), 0L)
})

# ---- annualTiers / tierCrossings ----

test_that("tierCrossings: first year at or above each tier, from the risk set", {
  out <- collect(riskSet(withr::local_tempdir()))
  cr <- tierCrossings(out, TH())
  expect_identical(names(cr), c("crossings", "annual"))
  x <- cr$crossings
  expect_identical(names(x), c("scenario", "replicate", "framework", "variant", "unit",
                               "metric", "tier", "tierOrder", "baselineYear", "baselineTier",
                               "baselineAtOrAbove", "firstYear"))
  hr <- x[x$tier == "High Risk"]
  expect_identical(hr$replicate, 1:3)
  expect_identical(hr$baselineTier, c("High Risk", "Cautionary", "Cautionary"))
  expect_identical(hr$baselineAtOrAbove, c(TRUE, FALSE, FALSE))
  expect_identical(hr$firstYear, c(NA, 2030L, NA))
  expect_false("Desirable" %in% x$tier)
  expect_identical(nrow(cr$annual), 9L)
})

test_that("tierCrossings: boundaries as assignTier() draws them", {
  at <- tierCrossings(bath(c(8000, 12000, 12000)), TH(), units = bathUnits())$crossings
  expect_identical(at$firstYear[at$tier == "High Risk"], NA_integer_)
  over <- tierCrossings(bath(c(8000, 12000.01, 12000)), TH(), units = bathUnits())$crossings
  expect_identical(over$firstYear[over$tier == "High Risk"], 2030L)
  nt <- function(v) {
    n <- nt1Rows(v, years = c(2024L, 2030L), units = "NT1")
    tierCrossings(n, TH(), units = nt1Units())$crossings
  }
  meets <- nt(c(20, 35))
  expect_identical(meets$metric, "totalDisturbedPct")
  expect_identical(meets$firstYear, NA_integer_)
  below <- nt(c(20, 35.01))
  expect_identical(below$tier, "Below")
  expect_identical(below$firstYear, 2030L)
})

test_that("tierCrossings: a reversal keeps the first year; a jump crosses every tier", {
  rev <- tierCrossings(bath(c(5000, 7000, 5000), years = 2024:2026), TH(), units = bathUnits())$crossings
  expect_identical(rev$firstYear[rev$tier == "Cautionary"], 2025L)
  expect_identical(rev$firstYear[rev$tier == "High Risk"], NA_integer_)
  jump <- tierCrossings(bath(c(5000, 13000, 13000)), TH(), units = bathUnits())$crossings
  expect_identical(jump$tier, c("Cautionary", "High Risk"))
  expect_identical(jump$firstYear, c(2030L, 2030L))
})

test_that("tierCrossings: numeric tier orders are kept as they are", {
  th <- TH()
  keep <- th$framework == "bathurstCLDF"
  th$tierOrder[keep] <- th$tierOrder[keep] / 10
  jump <- tierCrossings(bath(c(5000, 13000, 13000)), th, units = bathUnits())
  expect_identical(jump$crossings$tierOrder, c(0.2, 0.3))
  expect_identical(jump$crossings$firstYear, c(2030L, 2030L))
  expect_identical(jump$annual$tierOrder, c(0.1, 0.3, 0.3))
})

test_that("tierCrossings: two metrics on one unit stay separate", {
  m <- mRows(c(5, 20, 12, 35), rep(c(2024L, 2030L), each = 2), unit = "Sahtu",
             framework = "gnwtBoreal2019",
             metric = c("humanDisturbedPct", "totalDisturbedPct"), units = "pct")
  cr <- tierCrossings(m, TH(), units = nt1Units())$crossings
  expect_setequal(unique(cr$metric), c("humanDisturbedPct", "totalDisturbedPct"))
  h <- cr[cr$metric == "humanDisturbedPct"]
  expect_identical(h$tier, c("Tier 2", "Tier 3"))
  expect_identical(h$firstYear, c(2030L, NA))
  t <- cr[cr$metric == "totalDisturbedPct"]
  expect_identical(t$tier, "At or over limit")
  expect_identical(t$firstYear, 2030L)
})

test_that("annualTiers: the report's eligibility, ladders from the registry, checked against the run", {
  m <- bath(c(8000, 12500, 12600))
  a <- annualTiers(m, TH(), units = bathUnits())
  expect_identical(a$tier, c("Cautionary", "High Risk", "High Risk"))
  expect_identical(a$tierOrder, c(2, 3, 3))
  # Contribution rows and other variants are not tiered.
  fw <- rbind(registry("frameworks"), data.table::data.table(
    framework = "bathurstCLDF", variant = "wider", parentVariant = "plan",
    metric = NA_character_, bufferRule = "uniform:1000", mergeRule = NA_character_,
    fireTreatment = NA_character_, specialFun = NA_character_, methodVerified = NA, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
  m2 <- rbind(m, mRows(100, 2025L, type = "settlement", metric = "typeContributionKm2"),
              bath(1, years = 2025L, variant = "wider"))
  expect_identical(nrow(annualTiers(m2, TH(), units = bathUnits(), frameworks = fw)), 3L)
  # A metric the report leaves untiered (frameworkUnits) gets no tier, ladder or not.
  fu <- registry("frameworkUnits")
  fu$tiered[fu$framework == "bathurstCLDF"] <- FALSE
  expect_identical(nrow(annualTiers(m, TH(), units = bathUnits(), frameworkUnits = fu)), 0L)
  expect_identical(nrow(tierCrossings(m, TH(), units = bathUnits(), frameworkUnits = fu)$crossings), 0L)
  # A tier written by the run that the ladder does not give: ladder drift.
  m$tier <- c("Cautionary", "Cautionary", "High Risk")
  expect_error(annualTiers(m, TH(), units = bathUnits()), "differs from the run's tier")
})

test_that("the tier functions need the report's units: the collected result, or units given", {
  m <- bath(c(8000, 12500, 12600))
  expect_error(annualTiers(m, TH()), "units")
  expect_error(tierCrossings(m, TH()), "units")
  expect_error(tierOccupancy(m, TH()), "units")
  out <- collect(riskSet(withr::local_tempdir()))
  expect_error(annualTiers(out, TH(), units = bathUnits()), "units")
  expect_identical(nrow(annualTiers(out, TH())), 9L)
})

test_that("an ECCC report over the whole range and a region tiers the range only, through the documented calls", {
  root <- withr::local_tempdir()
  man <- function(k) manifestOf("n1", k, 1L, studyArea = "nt1Boreal", frameworks = "ecccBoreal/plan",
                                start = 2024L, end = 2030L, interval = 6L)
  writeRep(root, nt1Rows(c(20, 40), years = c(2024L, 2030L)), man(1L), scenario = "n1")
  out <- collect(root, "n1", nt1Expect(replicates = 1L), units = nt1Units())
  expect_identical(out$status$status, "complete")
  cr <- tierCrossings(out, TH())
  expect_identical(unique(cr$crossings$unit), "NT1")
  expect_identical(cr$crossings$firstYear, 2030L)
  expect_identical(unique(tierOccupancy(out, TH())$unit), "NT1")
  cs <- crossingSummary(cr, c(2024L, 2030L), out$status)
  expect_equal(cs$shareEverCrossed, c(0, 1))
})

# ---- crossingSummary ----

test_that("crossingSummary: the risk set excludes replicates at or above at baseline", {
  out <- collect(riskSet(withr::local_tempdir()))
  cs <- crossingSummary(tierCrossings(out, TH()),
                        c(2025L, 2030L, 2035L), out$status)
  hr <- cs[cs$tier == "High Risk"]
  expect_identical(hr$year, c(2025L, 2030L, 2035L))
  expect_identical(hr$nComplete, rep(3L, 3))
  expect_identical(hr$nBaselineAtOrAbove, rep(1L, 3))
  expect_identical(hr$nAtRisk, rep(2L, 3))
  expect_equal(hr$shareEverCrossed, c(0, 0.5, 0.5))
  expect_equal(hr$shareAtOrAbove, c(1, 2, 2) / 3)
  expect_true(all(is.na(hr$forecastCoverage)))
  expect_false(any(grepl("prob", names(cs), ignore.case = TRUE)))
})

test_that("crossingSummary: nobody at risk gives NA, never 0", {
  root <- withr::local_tempdir()
  for (k in 1:2) writeRep(root, bath(c(12500, 13000, 13500), k), manifestOf(replicate = k), k = k)
  out <- collect(root, replicates = 1:2)
  cs <- crossingSummary(tierCrossings(out, TH()), 2030L, out$status)
  hr <- cs[cs$tier == "High Risk"]
  expect_identical(hr$nAtRisk, 0L)
  expect_identical(hr$shareEverCrossed, NA_real_)
  expect_equal(hr$shareAtOrAbove, 1)
})

test_that("crossingSummary: after a reversal the crossed share stays, the share at or above drops", {
  m <- bath(c(5000, 7000, 5000), years = 2024:2026)
  cs <- crossingSummary(tierCrossings(m, TH(), units = bathUnits()), 2024:2026, completeStatus())
  ca <- cs[cs$tier == "Cautionary"]
  expect_equal(ca$shareEverCrossed, c(0, 1, 1))
  expect_equal(ca$shareAtOrAbove, c(0, 1, 0))
  occ <- tierOccupancy(m, TH(), units = bathUnits())
  expect_equal(occ[tier == "Cautionary"]$share, c(0, 1, 0))
  expect_equal(occ[tier == "Desirable"]$share, c(1, 0, 1))
  expect_identical(occ[tier == "Cautionary"]$year, 2024:2026)
})

test_that("crossingSummary: crossings and their annual history must be one trajectory", {
  up <- tierCrossings(bath(c(5000, 13000, 13000)), TH(), units = bathUnits())
  flat <- tierCrossings(bath(c(5000, 5000, 5000)), TH(), units = bathUnits())
  mixed <- list(crossings = up$crossings, annual = flat$annual)
  expect_error(crossingSummary(mixed, 2030L, completeStatus()), "do not agree")
  expect_error(crossingSummary(up$crossings, 2030L, completeStatus()), "tierCrossings")
})

test_that("crossingSummary: forecastCoverage is optional; status and replicates must match", {
  m <- rbind(bath(c(5000, 7000, 5000), years = 2024:2026),
             bath(c(1, 2, 3), years = 2024:2026, unit = "Area 2"))
  cr <- tierCrossings(m, TH(), units = bathUnits(c("Area 1", "Area 2")))
  cov <- data.table::data.table(framework = "bathurstCLDF", unit = "Area 1", forecastCoverage = 0.8)
  cs <- crossingSummary(cr, 2025L, completeStatus(), forecastCoverage = cov)
  expect_equal(cs[unit == "Area 1"]$forecastCoverage, c(0.8, 0.8))
  expect_true(all(is.na(cs[unit == "Area 2"]$forecastCoverage)))
  expect_error(crossingSummary(cr, 2040L, completeStatus()), "2040")
  expect_error(crossingSummary(cr, 2025L, completeStatus(1:2)), "complete replicates")
  expect_error(crossingSummary(cr, 2025L, completeStatus(c(1L, 1L))), "duplicate.*status")
})

test_that("tierOccupancy: every tier of the ladder, per year, shares sum to 1", {
  out <- collect(riskSet(withr::local_tempdir()))
  occ <- tierOccupancy(out, TH())
  expect_identical(names(occ), c("scenario", "framework", "variant", "unit", "metric", "year",
                                 "tier", "tierOrder", "nComplete", "n", "share"))
  expect_identical(nrow(occ), 9L)
  s <- occ[, list(total = sum(share)), by = "year"]
  expect_equal(s$total, rep(1, 3))
  expect_equal(occ[year == 2030L & tier == "High Risk"]$share, 2 / 3)
})
