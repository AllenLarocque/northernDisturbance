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
# Bathurst Area 1 totals of one replicate over the years.
bath <- function(values, replicate = 1L, years = c(2024L, 2030L, 2035L), ...) {
  mRows(values, years, replicate = replicate, ...)
}
# The three NT1 percent rows of one replicate, per year.
nt1Rows <- function(total, replicate = 1L, years = 2024L, scenario = "n1") {
  do.call(rbind, lapply(seq_along(years), function(i) {
    mRows(c(10, total[i] - 10, total[i]), years[i], replicate = replicate,
          unit = "NT1", scenario = scenario, framework = "ecccBoreal",
          metric = c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct"),
          units = "pct")
  }))
}

manifestOf <- function(scenario = "s1", replicate = 1L, replicates = 4L, ndRef = "abc123",
                       fire = "frozen:2024", publishable = "TRUE") {
  data.table::data.table(
    name = c("row.scenario", "row.replicates", "replicate", "ndRef", "fireTreatment",
             "publishable", "formatVersion"),
    value = c(scenario, as.character(replicates), as.character(replicate), ndRef, fire,
              publishable, "2"))
}
# Expected manifest fields shared by every replicate.
expectedOf <- function(scenario = "s1", replicates = 4L, ndRef = "abc123", fire = "frozen:2024") {
  c(row.scenario = scenario, row.replicates = as.character(replicates), ndRef = ndRef,
    fireTreatment = fire, formatVersion = "2")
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
  expect_identical(tierOf(vals, area1()),
                   assignTier(mRows(vals, 2024L))$tier)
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
  expect_error(tierOf(1, registry("thresholds")), "one framework / unit / metric")
  na <- area1()
  na$upperInclusive[1] <- NA
  expect_error(tierOf(1, na), "upperInclusive")
})

# ---- collectMetrics ----

test_that("collectMetrics: complete, failed, stale and unexpected replicates", {
  root <- riskSet(withr::local_tempdir())
  # r5: stale (another ndRef); r9: not an expected replicate.
  writeRep(root, bath(c(1, 2, 3), 5L), manifestOf(replicate = 5L, ndRef = "old"), k = 5L)
  writeRep(root, bath(c(1, 2, 3), 9L), manifestOf(replicate = 9L), k = 9L)
  out <- collectMetrics(root, "s1", expectedOf(), replicates = 1:5)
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
})

test_that("collectMetrics: replicate IDs default to row.replicates; a function gives the manifest per replicate", {
  root <- riskSet(withr::local_tempdir())
  out <- collectMetrics(root, "s1", expectedOf())
  expect_identical(out$status$replicate, 1:4)
  perRep <- function(k) c(expectedOf(), replicate = as.character(k))
  out <- collectMetrics(root, "s1", perRep, replicates = 1:4)
  expect_identical(out$status$status, c("complete", "complete", "complete", "failed"))
  wrong <- function(k) c(expectedOf(), replicate = "1")
  out <- collectMetrics(root, "s1", wrong, replicates = 1:3)
  expect_identical(out$status$status, c("complete", "stale", "stale", "unexpected"))
  # A name/value table is accepted too.
  tab <- data.table::data.table(name = names(expectedOf()), value = unname(expectedOf()))
  expect_identical(collectMetrics(root, "s1", tab)$status$status,
                   c("complete", "complete", "complete", "failed"))
})

test_that("collectMetrics: a missing manifest or metrics file fails the replicate; a check hook can fail it", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, 2, 3), 1L), NULL, k = 1L)
  writeRep(root, NULL, manifestOf(replicate = 2L), k = 2L)
  writeRep(root, bath(c(1, 2, 3), 3L), manifestOf(replicate = 3L), k = 3L)
  out <- collectMetrics(root, "s1", expectedOf(), replicates = 1:4)
  expect_identical(out$status$status, c("failed", "failed", "complete", "failed"))
  expect_match(out$status$reason[1], "manifest")
  expect_match(out$status$reason[2], "frameworkMetrics")
  expect_match(out$status$reason[4], "not run")
  hook <- function(dir, replicate) if (replicate == 3L) "inputs changed" else TRUE
  out <- collectMetrics(root, "s1", expectedOf(replicates = 4L), check = hook)
  expect_identical(out$status$status[3], "failed")
  expect_match(out$status$reason[3], "inputs changed")
})

test_that("collectMetrics: contribution rows are sparse but unique on the full key", {
  root <- withr::local_tempdir()
  m <- rbind(bath(c(300, 400, 500), 1L),
             mRows(c(100, 150, 50), 2030L, type = c("settlement", "mineActive", "roadAll"),
                   metric = "typeContributionKm2"))
  writeRep(root, m, manifestOf(replicate = 1L), k = 1L)
  out <- collectMetrics(root, "s1", expectedOf(), replicates = 1L)
  expect_identical(out$status$status, "complete")
  expect_identical(sum(out$metrics$metric == "typeContributionKm2"), 3L)
  dup <- rbind(m, mRows(1, 2030L, type = "settlement", metric = "typeContributionKm2"))
  writeRep(root, dup, manifestOf(replicate = 1L), k = 1L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1L),
               "duplicate contribution.*settlement")
})

test_that("collectMetrics: the required grid is complete, with one row each", {
  root <- withr::local_tempdir()
  # Area 2 lacks its 2035 total: the grid is year x unit x framework/variant x metric.
  m <- rbind(bath(c(1, 2, 3), 1L), bath(c(1, 2), 1L, years = c(2024L, 2030L), unit = "Area 2"))
  writeRep(root, m, manifestOf(replicate = 1L), k = 1L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1L),
               "missing required.*2035.*Area 2")
  # Across replicates too: r2 lacks 2035.
  writeRep(root, bath(c(1, 2, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  writeRep(root, bath(c(1, 2), 2L, years = c(2024L, 2030L)), manifestOf(replicate = 2L), k = 2L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1:2),
               "missing required.*replicate 2.*2035")
  # A duplicate required row.
  writeRep(root, rbind(bath(c(1, 2, 3), 2L), bath(4, 2L, years = 2030L)),
           manifestOf(replicate = 2L), k = 2L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1:2),
               "duplicate required.*2030")
  # An NT1 percent replicate needs all three percent metrics.
  n <- nt1Rows(20)
  writeRep(root, n[n$metric != "fireDisturbedPct"], manifestOf("n1", 1L, 1L), scenario = "n1")
  expect_error(collectMetrics(root, "n1", expectedOf("n1", 1L)),
               "missing required.*fireDisturbedPct")
})

test_that("collectMetrics: stops on non-finite values and on rows of another scenario or replicate", {
  root <- withr::local_tempdir()
  writeRep(root, bath(c(1, NA, 3), 1L), manifestOf(replicate = 1L), k = 1L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1L), "non-finite")
  writeRep(root, bath(c(1, 2, 3), 2L), manifestOf(replicate = 1L), k = 1L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1L), "replicate 2.*r1")
  writeRep(root, bath(c(1, 2, 3), 1L, scenario = "other"), manifestOf(replicate = 1L), k = 1L)
  expect_error(collectMetrics(root, "s1", expectedOf(), replicates = 1L), "scenario other")
})

test_that("collectMetrics: fire = none gives no fire or total percent rows", {
  root <- withr::local_tempdir()
  writeRep(root, nt1Rows(c(20, 40), years = c(2024L, 2030L)),
           manifestOf("n1", 1L, 2L, fire = "none"), scenario = "n1")
  # Without the fire rows too: their omission is allowed.
  n <- nt1Rows(c(20, 40), 2L, years = c(2024L, 2030L))
  writeRep(root, n[n$metric == "humanDisturbedPct"], manifestOf("n1", 2L, 2L, fire = "none"),
           scenario = "n1", k = 2L)
  out <- collectMetrics(root, "n1", expectedOf("n1", 2L, fire = "none"))
  expect_identical(out$status$status, c("complete", "complete"))
  expect_identical(unique(out$metrics$metric), "humanDisturbedPct")
  cr <- tierCrossings(out$metrics, registry("thresholds"))
  expect_false("totalDisturbedPct" %in% cr$metric)
  expect_identical(nrow(tierOccupancy(out$metrics, registry("thresholds"))), 0L)
})

# ---- annualTiers / tierCrossings ----

test_that("tierCrossings: first year at or above each tier, from the risk set", {
  out <- collectMetrics(riskSet(withr::local_tempdir()), "s1", expectedOf())
  cr <- tierCrossings(out$metrics, registry("thresholds"))
  expect_identical(names(cr), c("scenario", "replicate", "framework", "variant", "unit",
                                "metric", "tier", "tierOrder", "baselineYear", "baselineTier",
                                "baselineAtOrAbove", "firstYear"))
  hr <- cr[cr$tier == "High Risk"]
  expect_identical(hr$replicate, 1:3)
  expect_identical(hr$baselineTier, c("High Risk", "Cautionary", "Cautionary"))
  expect_identical(hr$baselineAtOrAbove, c(TRUE, FALSE, FALSE))
  expect_identical(hr$firstYear, c(NA, 2030L, NA))
  # Only tiers above the lowest are thresholds.
  expect_false("Desirable" %in% cr$tier)
})

test_that("tierCrossings: boundaries as assignTier() draws them", {
  th <- registry("thresholds")
  at <- tierCrossings(bath(c(8000, 12000, 12000)), th)
  expect_identical(at$firstYear[at$tier == "High Risk"], NA_integer_)
  over <- tierCrossings(bath(c(8000, 12000.01, 12000)), th)
  expect_identical(over$firstYear[over$tier == "High Risk"], 2030L)
  meets <- tierCrossings(nt1Rows(c(20, 35), years = c(2024L, 2030L)), th)
  expect_identical(meets$metric, "totalDisturbedPct")
  expect_identical(meets$firstYear, NA_integer_)
  below <- tierCrossings(nt1Rows(c(20, 35.01), years = c(2024L, 2030L)), th)
  expect_identical(below$tier, "Below")
  expect_identical(below$firstYear, 2030L)
})

test_that("tierCrossings: a reversal keeps the first year; a jump crosses every tier", {
  th <- registry("thresholds")
  rev <- tierCrossings(bath(c(5000, 7000, 5000), years = 2024:2026), th)
  expect_identical(rev$firstYear[rev$tier == "Cautionary"], 2025L)
  expect_identical(rev$firstYear[rev$tier == "High Risk"], NA_integer_)
  jump <- tierCrossings(bath(c(5000, 13000, 13000)), th)
  expect_identical(jump$tier, c("Cautionary", "High Risk"))
  expect_identical(jump$firstYear, c(2030L, 2030L))
})

test_that("tierCrossings: two metrics on one unit stay separate", {
  m <- mRows(c(5, 20, 12, 35), rep(c(2024L, 2030L), each = 2), unit = "Sahtu",
             framework = "gnwtBoreal2019",
             metric = c("humanDisturbedPct", "totalDisturbedPct"), units = "pct")
  cr <- tierCrossings(m, registry("thresholds"))
  expect_setequal(unique(cr$metric), c("humanDisturbedPct", "totalDisturbedPct"))
  h <- cr[cr$metric == "humanDisturbedPct"]
  expect_identical(h$tier, c("Tier 2", "Tier 3"))
  expect_identical(h$firstYear, c(2030L, NA))
  t <- cr[cr$metric == "totalDisturbedPct"]
  expect_identical(t$tier, "At or over limit")
  expect_identical(t$firstYear, 2030L)
})

test_that("annualTiers: ladders come from the registry, checked against the run's own tiers", {
  m <- bath(c(8000, 12500, 12600))
  a <- annualTiers(m, registry("thresholds"))
  expect_identical(a$tier, c("Cautionary", "High Risk", "High Risk"))
  expect_identical(a$tierOrder, c(2L, 3L, 3L))
  # Contribution rows and other variants are not tiered.
  m2 <- rbind(m, mRows(100, 2024L, type = "settlement", metric = "typeContributionKm2"),
              bath(1, years = 2024L, variant = "wider"))
  expect_identical(nrow(annualTiers(m2, registry("thresholds"))), 3L)
  # A tier written by the run that the ladder does not give: ladder drift.
  m$tier <- c("Cautionary", "Cautionary", "High Risk")
  expect_error(annualTiers(m, registry("thresholds")), "differs from the run's tier")
  # A tiered row with no ladder.
  m$tier <- c("Cautionary", "High Risk", "High Risk")
  th <- registry("thresholds")
  expect_error(annualTiers(m, th[th$unit != "Area 1"]), "no ladder.*Area 1")
})

# ---- crossingSummary ----

test_that("crossingSummary: the risk set excludes replicates at or above at baseline", {
  out <- collectMetrics(riskSet(withr::local_tempdir()), "s1", expectedOf())
  th <- registry("thresholds")
  cs <- crossingSummary(tierCrossings(out$metrics, th), c(2024L, 2030L, 2035L), out$status,
                        annualTiers(out$metrics, th))
  hr <- cs[cs$tier == "High Risk"]
  expect_identical(hr$year, c(2024L, 2030L, 2035L))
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
  out <- collectMetrics(root, "s1", expectedOf(), replicates = 1:2)
  th <- registry("thresholds")
  cs <- crossingSummary(tierCrossings(out$metrics, th), 2030L, out$status,
                        annualTiers(out$metrics, th))
  hr <- cs[cs$tier == "High Risk"]
  expect_identical(hr$nAtRisk, 0L)
  expect_identical(hr$shareEverCrossed, NA_real_)
  expect_equal(hr$shareAtOrAbove, 1)
})

test_that("crossingSummary: after a reversal the crossed share stays, the share at or above drops", {
  m <- bath(c(5000, 7000, 5000), years = 2024:2026)
  th <- registry("thresholds")
  status <- data.table::data.table(scenario = "s1", replicate = 1L, status = "complete",
                                   expected = TRUE, reason = "")
  cs <- crossingSummary(tierCrossings(m, th), 2024:2026, status, annualTiers(m, th))
  ca <- cs[cs$tier == "Cautionary"]
  expect_equal(ca$shareEverCrossed, c(0, 1, 1))
  expect_equal(ca$shareAtOrAbove, c(0, 1, 0))
  occ <- tierOccupancy(m, th)
  expect_equal(occ[tier == "Cautionary"]$share, c(0, 1, 0))
  expect_equal(occ[tier == "Desirable"]$share, c(1, 0, 1))
  expect_identical(occ[tier == "Cautionary"]$year, 2024:2026)
})

test_that("crossingSummary: forecastCoverage is optional, per unit; replicates must match the status", {
  m <- rbind(bath(c(5000, 7000, 5000), years = 2024:2026),
             bath(c(1, 2, 3), years = 2024:2026, unit = "Area 2"))
  th <- registry("thresholds")
  status <- data.table::data.table(scenario = "s1", replicate = 1L, status = "complete",
                                   expected = TRUE, reason = "")
  cov <- data.table::data.table(framework = "bathurstCLDF", unit = "Area 1", forecastCoverage = 0.8)
  cs <- crossingSummary(tierCrossings(m, th), 2025L, status, annualTiers(m, th),
                        forecastCoverage = cov)
  expect_equal(cs[unit == "Area 1"]$forecastCoverage, c(0.8, 0.8))
  expect_true(all(is.na(cs[unit == "Area 2"]$forecastCoverage)))
  # A year with no tiers, or a complete replicate with no crossings rows: stop.
  expect_error(crossingSummary(tierCrossings(m, th), 2040L, status, annualTiers(m, th)),
               "2040")
  two <- data.table::data.table(scenario = "s1", replicate = 1:2, status = "complete",
                                expected = TRUE, reason = "")
  expect_error(crossingSummary(tierCrossings(m, th), 2025L, two, annualTiers(m, th)),
               "complete replicates")
})

test_that("tierOccupancy: every tier of the ladder, per year, shares sum to 1", {
  out <- collectMetrics(riskSet(withr::local_tempdir()), "s1", expectedOf())
  occ <- tierOccupancy(out$metrics, registry("thresholds"))
  expect_identical(names(occ), c("scenario", "framework", "variant", "unit", "metric", "year",
                                 "tier", "tierOrder", "nComplete", "n", "share"))
  expect_identical(nrow(occ), 9L)
  s <- occ[, list(total = sum(share)), by = "year"]
  expect_equal(s$total, rep(1, 3))
  expect_equal(occ[year == 2030L & tier == "High Risk"]$share, 2 / 3)
})
