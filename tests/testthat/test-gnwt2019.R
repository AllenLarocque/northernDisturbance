# GNWT 2019 boreal caribou range planning framework (gnwtBoreal2019): registry
# rows transcribed from the published PDF (source gnwt2019Framework). In-memory
# fixtures; no network.

# Table 1, printed p. 18, typed here independently of the registry. `doc` is the
# document's region, `unit` the REGION value of GNWT layer 97.
table1 <- data.frame(
  doc = c("Inuvialuit", "Gwich'in", "Sahtu", "Wek'eezhii", "Southern NWT"),
  unit = c("Inuvialuit", "Gwichin", "Sahtu", "Wekeezhii", "Southern NWT"),
  limit = c(30, 30, 30, 40, 40),
  tier2Lower = c(27, 4, 10, 4.5, 7),
  tier2Upper = c(29, 8, 13, 11, 12),
  currentPct = c(1.3, 6.9, 6.9, 0.8, 16.1),
  currentTier = c("Tier 1", "Tier 2", "Tier 1", "Tier 1", "Tier 3"),
  stringsAsFactors = FALSE)

gnwtRows <- function(unit, metric, value, framework = "gnwtBoreal2019") {
  data.table::data.table(
    run = "t", scenario = "t", replicate = 1L, year = 2017L, framework = framework,
    variant = "plan", herd = NA_character_, unit = unit, type = NA_character_,
    metric = metric, value = value, units = "pct", tier = NA_character_,
    calibrated = NA)
}
# Layer 97 regions (Yukon included) for both frameworks, as frameworkUnits
# assigns them: a framework has a unit if a row's unitFilter is empty or names it.
nt1Units <- function(fu = registry("frameworkUnits")) {
  one <- function(framework, set, units) {
    # Index built outside `[`, where `framework` would be the column.
    keep <- fu$framework == framework & fu$unitSet == set
    r <- fu[keep]
    open <- any(is.na(r$unitFilter))
    named <- unlist(strsplit(r$unitFilter, "|", fixed = TRUE))
    u <- units[if (open) rep(TRUE, length(units)) else units %in% named]
    data.table::data.table(unitSet = rep(set, length(u)), unit = u,
                           framework = rep(framework, length(u)))
  }
  regions <- c(table1$unit, "Yukon")
  rbind(one("ecccBoreal", "nt1Range", "NT1"), one("ecccBoreal", "nt1Regions", regions),
        one("gnwtBoreal2019", "nt1Regions", regions))
}
tierOf <- function(unit, metric, value) {
  assignTier(gnwtRows(unit, metric, value), units = nt1Units())$tier
}

# ---- sources: checksum and accessed ----

test_that("sources has checksum and accessed, empty for the data layers", {
  expect_identical(registryColumns("sources")[c("checksum", "accessed")],
                   c(checksum = "character", accessed = "character"))
  s <- registry("sources")
  layers <- s[sourceKey != "gnwt2019Framework"]
  expect_gt(nrow(layers), 0L)
  expect_true(all(is.na(layers$checksum) & is.na(layers$accessed)))
})

test_that("validateRegistry: checksum is a 64-hex SHA-256 and accessed a real date, when set", {
  s <- registry("sources")
  put <- function(col, v) {
    b <- data.table::copy(s)
    data.table::set(b, i = 1L, j = col, value = v)
    b
  }
  ok <- paste(rep("0123456789abcdef", 4), collapse = "")
  expect_invisible(validateRegistry("sources", put("checksum", ok)))
  expect_invisible(validateRegistry("sources", put("checksum", toupper(ok))))
  for (v in c(substr(ok, 1, 63), paste0(ok, "0"), paste0(substr(ok, 1, 63), "g"), "abc",
              "", paste0(" ", substr(ok, 1, 63)), paste0(ok, "\n"))) {
    expect_error(validateRegistry("sources", put("checksum", v)), "checksum.*SHA-256.*cldfRAA",
                 info = v)
  }
  expect_invisible(validateRegistry("sources", put("accessed", "2026-12-16")))
  for (v in c("2026-13-01", "2026-02-30", "16/12/2026", "2026-12-16x", "2026", "")) {
    expect_error(validateRegistry("sources", put("accessed", v)), "accessed.*YYYY-MM-DD.*cldfRAA",
                 info = v)
  }
})

test_that("gnwt2019Framework is a document source: URL, checksum, access date, no adapter", {
  s <- registry("sources")[sourceKey == "gnwt2019Framework"]
  expect_identical(nrow(s), 1L)
  expect_match(s$url, "^https://www\\.gov\\.nt\\.ca/.*framework_2019.*\\.pdf$")
  expect_identical(s$checksum,
                   "3e516a7c2d068dd981e0d0f5147e945f850378c5be2f3aa18077d8d6301e736a")
  expect_identical(s$accessed, "2026-12-16")
  expect_true(is.na(s$adapter) && is.na(s$fireKind) && is.na(s$geometry))
})

# ---- framework rows ----

test_that("gnwtBoreal2019 method fields are those the document states", {
  m <- frameworkMethod("gnwtBoreal2019", "plan")
  expect_identical(m$metric, "percentDisturbed")
  expect_identical(m$bufferRule, "uniform:500")
  expect_identical(m$mergeRule, "unionFire")
  expect_identical(m$fireTreatment, "merged:41")
  # The document names no inventory this registry holds: empty, so unverified.
  expect_true(is.na(m$countsInventories))
  expect_false(m$methodVerified)
})

test_that("gnwtBoreal2019 has a zoi rule for every type: 500 m human, 0 fire", {
  r <- resolveZoiRules("gnwtBoreal2019", "plan")
  ty <- registry("disturbanceTypes")
  expect_setequal(r$type, ty$type)
  fire <- ty$metricGroup[match(r$type, ty$type)] == "fire"
  expect_true(all(r$zoiM[!fire] == 500) && all(r$zoiM[fire] == 0))
  expect_true(all(is.na(r$zoiMaxM)))
})

test_that("gnwtBoreal2019 tiers two metrics on the five NWT regions; Yukon is not its unit", {
  fu <- registry("frameworkUnits")[framework == "gnwtBoreal2019"]
  expect_setequal(fu$metric, c("humanDisturbedPct", "totalDisturbedPct"))
  expect_true(all(fu$unitSet == "nt1Regions" & fu$tiered))
  # An empty unitFilter on any row would make Yukon a unit of the framework.
  for (f in fu$unitFilter) {
    expect_setequal(strsplit(f, "|", fixed = TRUE)[[1]], table1$unit)
  }
  expect_false("Yukon" %in% nt1Units()[framework == "gnwtBoreal2019"]$unit)
  expect_false("Yukon" %in% registry("thresholds")[framework == "gnwtBoreal2019"]$unit)
})

test_that("every transcribed row cites a printed page of the document", {
  pick <- function(nm) registry(nm)[framework == "gnwtBoreal2019"]
  for (nm in c("frameworks", "zoiRules", "frameworkUnits", "thresholds")) {
    d <- pick(nm)
    expect_gt(nrow(d), 0L)
    expect_true(all(grepl("ISBN 978-0-7708-0266-0", d$source, fixed = TRUE)), info = nm)
    expect_true(all(grepl("p\\.[0-9]+", d$evidence)), info = nm)
  }
  expect_true(all(grepl("p.18, Table 1", pick("thresholds")$evidence, fixed = TRUE)))
})

# ---- thresholds ----

test_that("thresholds equal Table 1 for every region", {
  th <- registry("thresholds")[framework == "gnwtBoreal2019"]
  expect_identical(nrow(th), 25L) # five regions x (3 human tiers + 2 total)
  expect_setequal(th$unit, table1$unit)
  expect_true(all(th$units == "pct"))
  for (i in seq_len(nrow(table1))) {
    t1 <- table1[i, ]
    h <- th[unit == t1$unit & metric == "humanDisturbedPct"][order(tierOrder)]
    expect_identical(h$tier, c("Tier 1", "Tier 2", "Tier 3"), info = t1$unit)
    expect_identical(h$lower, c(0, t1$tier2Lower, t1$tier2Upper), info = t1$unit)
    expect_identical(h$upper, c(t1$tier2Lower, t1$tier2Upper, Inf), info = t1$unit)
    tot <- th[unit == t1$unit & metric == "totalDisturbedPct"][order(tierOrder)]
    expect_identical(tot$tier, c("Within limit", "At or over limit"), info = t1$unit)
    expect_identical(tot$lower, c(0, t1$limit), info = t1$unit)
    expect_identical(tot$upper, c(t1$limit, Inf), info = t1$unit)
  }
})

test_that("human tiers: each side of every bound and the exact bound", {
  for (i in seq_len(nrow(table1))) {
    u <- table1$unit[i]
    lo <- table1$tier2Lower[i]
    up <- table1$tier2Upper[i]
    # '< lo', 'lo - up', '> up': both bounds are in Tier 2.
    expect_identical(
      tierOf(u, "humanDisturbedPct", c(0, lo - 0.01, lo, lo + 0.01, up - 0.01, up, up + 0.01, 100)),
      c("Tier 1", "Tier 1", "Tier 2", "Tier 2", "Tier 2", "Tier 2", "Tier 3", "Tier 3"),
      info = u)
  }
})

test_that("total limit: equality and 0.01 either side", {
  for (i in seq_len(nrow(table1))) {
    u <- table1$unit[i]
    lim <- table1$limit[i]
    expect_identical(tierOf(u, "totalDisturbedPct", c(0, lim - 0.01, lim, lim + 0.01, 100)),
                     c("Within limit", "Within limit", "At or over limit", "At or over limit",
                       "At or over limit"), info = u)
  }
})

test_that("the document's own current values get the tiers it prints (Table 1)", {
  expect_identical(tierOf(table1$unit, "humanDisturbedPct", table1$currentPct),
                   table1$currentTier)
})

# ---- both frameworks in one run ----

# Six 10 x 10 km regions side by side (the sixth is Yukon), each with a human
# square of 1 x 1 km (buffered by 500 m) and a 2 x 2 km fire of yearOn `fireOn`.
crsFx <- "ESRI:102002"
rectFx <- function(x0, y0, x1, y1) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x1, y0, x1, y1, x0, y1, x0, y0)
}
regionsFx <- function() {
  x0 <- (seq_len(6) - 1) * 1e4
  u <- terra::vect(mapply(rectFx, x0, 0, x0 + 1e4, 1e4), crs = crsFx)
  u$unit <- c(table1$unit, "Yukon")
  u
}
featuresFx <- function(fireOn) {
  x0 <- (seq_len(6) - 1) * 1e4
  h <- terra::vect(mapply(rectFx, x0 + 1000, 1000, x0 + 2000, 2000), crs = crsFx)
  h$featureID <- paste0("h", 1:6)
  f <- terra::vect(mapply(rectFx, x0 + 6000, 6000, x0 + 8000, 8000), crs = crsFx)
  f$featureID <- paste0("f", 1:6)
  x <- addFeatures(newFeatures(), data.frame(
    featureID = h$featureID, type = "mineActive", status = "active", yearOn = 2000L,
    origin = "observed", source = "ecccHumanPolys"), h)
  addFeatures(x, data.frame(
    featureID = f$featureID, type = "fire", status = "active", yearOn = fireOn,
    origin = "observed", source = "ecccFireHistory"), f)
}
# The shipped row leaves countsInventories empty; a run must name them.
withInventories <- function() {
  registry("frameworks", overrides = data.frame(
    framework = "gnwtBoreal2019", variant = "plan",
    countsInventories = "ecccHuman2020|ecccFireAnnual"))
}
metricsFx <- function(framework, units, fireOn = 2000L, frameworks = withInventories()) {
  z <- buildInfluence(featuresFx(fireOn), framework = framework, variant = "plan", year = 2017L,
                      sources = fireTestSources(), frameworks = frameworks)
  unitMetrics(z, units, framework, "plan", 2017L, run = "t", frameworks = frameworks)
}

test_that("one run, two frameworks: ECCC tiers NT1 total only, GNWT both metrics on five regions", {
  reg <- regionsFx()
  nt1 <- terra::aggregate(reg)
  nt1$unit <- "NT1"
  m <- rbind(metricsFx("ecccBoreal", nt1), metricsFx("ecccBoreal", reg),
             metricsFx("gnwtBoreal2019", reg[reg$unit != "Yukon"]))
  out <- assignTier(m, frameworks = withInventories(), units = nt1Units())
  tiered <- out[!is.na(tier)]
  expect_setequal(
    unique(tiered[framework == "ecccBoreal", paste(unit, metric)]), "NT1 totalDisturbedPct")
  g <- tiered[framework == "gnwtBoreal2019"]
  expect_identical(nrow(g), 10L)
  expect_setequal(g$metric, c("humanDisturbedPct", "totalDisturbedPct"))
  expect_setequal(g$unit, table1$unit)
  expect_false("Yukon" %in% out[framework == "gnwtBoreal2019"]$unit)
  expect_identical(nrow(out[framework == "ecccBoreal" & unit == "Yukon"]), 3L)
  expect_true(all(is.na(out[framework == "gnwtBoreal2019" & metric == "fireDisturbedPct"]$tier)))
  # Human: a 1 km square and its 500 m buffer, 3 km2 + a disc of r 500 m, of 100 km2.
  expect_equal(g[unit == "Sahtu" & metric == "humanDisturbedPct"]$value, 3 + pi / 4,
               tolerance = 1e-3)
  expect_equal(g[unit == "Sahtu" & metric == "totalDisturbedPct"]$value, 7 + pi / 4,
               tolerance = 1e-3)
  expect_false(any(out$calibrated))
  # A Yukon row under the GNWT framework is not a unit of it: the call stops.
  expect_error(assignTier(gnwtRows("Yukon", "humanDisturbedPct", 4.5), units = nt1Units()),
               "not in units.*Yukon")
})

test_that("fire window: a fire F-40 counts for GNWT (1977-2017), F-41 does not", {
  sahtu <- regionsFx()[3]
  fire <- function(framework, on) {
    metricsFx(framework, sahtu, fireOn = on)[metric == "fireDisturbedPct"]$value
  }
  expect_equal(fire("gnwtBoreal2019", 2017L), 4, tolerance = 1e-6)
  expect_equal(fire("gnwtBoreal2019", 1977L), 4, tolerance = 1e-6)
  expect_identical(fire("gnwtBoreal2019", 1976L), 0)
  # The ECCC row keeps its 40 calendar years.
  expect_identical(fire("ecccBoreal", 1977L), 0)
})

test_that("as shipped, gnwtBoreal2019 stops until its inventories are decided", {
  expect_error(metricsFx("gnwtBoreal2019", regionsFx()[3], frameworks = registry("frameworks")),
               "gnwtBoreal2019.*countsInventories")
})
