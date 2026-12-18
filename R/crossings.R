# Metrics that need fire: with fireTreatment `none` a percent framework's
# total is its human part, so these rows are dropped, not reported.
fireMetrics <- c("fireDisturbedPct", "totalDisturbedPct")

# The required (type NA) metrics of a framework variant, by the variant's
# `metric` in the frameworks registry. A new metric family is a new entry.
requiredMetrics <- list(
  areaUnionKm2 = "totalDisturbanceKm2",
  percentDisturbed = c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct")
)

# Keys of the crossing and summary tables.
replicateKey <- c("scenario", "replicate", "framework", "variant", "unit", "metric")
summaryKey <- c("scenario", "framework", "variant", "unit", "metric")

#' Collect the frameworkMetrics of a scenario's replicates
#'
#' Reads every replicate of `scenario` saved under `dir` in the layout of a
#' scenario run: `<dir>/<scenario>/r<k>/` with `manifest.csv` (two columns,
#' `name` and `value`), `frameworkReport/frameworkMetrics.csv` and a `DONE`
#' file written when the replicate finished. Only complete replicates
#' contribute metrics.
#'
#' A replicate's status is, in this order of checks:
#' * `failed`: its folder is missing ("not run"), it has no `DONE`, its
#'   manifest is missing or malformed, it has no `frameworkMetrics.csv`, or
#'   `check` refused it;
#' * `stale`: its manifest differs from `expected` (the reason names the
#'   fields that differ);
#' * `complete`: otherwise;
#' * `unexpected`: a `r<k>` folder whose `k` is not in `replicates`; it is
#'   not read.
#'
#' `expected` is compared field by field: every field it names must be in the
#' manifest with the same value (`NA` compares as the text `"NA"`); fields it
#' does not name are not compared. Give the fields that must match the
#' current scenario row and pins (for example `row.*`, `ndRef`,
#' `formatVersion`), or a function of the replicate number that returns that
#' replicate's whole expected manifest. The files the manifest records
#' digests of (saved inputs, prepared inputs) are not checked here: pass the
#' caller's own completion check as `check`.
#'
#' The metrics of complete replicates are checked, and the call stops on a
#' defect:
#' * every row is of `scenario` and of the replicate of its folder, with a
#'   finite `value`;
#' * required rows (`type` `NA`) form the complete grid year x unit x
#'   framework/variant x metric, with exactly one row each. The years are
#'   those of any complete replicate; the framework variants and their units
#'   those of any complete replicate; the metrics come from the variant's
#'   `metric` in `frameworks`: `totalDisturbanceKm2` for `areaUnionKm2`, and
#'   `humanDisturbedPct`, `fireDisturbedPct` and `totalDisturbedPct` for
#'   `percentDisturbed`;
#' * with `fireTreatment` `none` in a replicate's manifest, its
#'   `fireDisturbedPct` and `totalDisturbedPct` rows are dropped (the total
#'   would be the human part alone) and not required;
#' * contribution rows (`typeContributionKm2`, `type` set) are sparse: any
#'   subset is valid, but each is unique on year x framework/variant x unit x
#'   metric x `type`. A row with a `type` is a contribution row and the other
#'   way round.
#'
#' @param dir The folder that holds the scenario folders (e.g. `outputs`).
#' @param scenario A single scenario name.
#' @param expected The expected manifest: a named character vector, a
#'   `data.frame` with columns `name` and `value`, or a function of the
#'   replicate number (an integer) returning one of those.
#' @param replicates The expected replicate numbers. `NULL` (the default)
#'   takes `1:n` from the `row.replicates` field of `expected` (of
#'   `expected(1L)` for a function).
#' @param frameworks A frameworks registry (see [registry()]), for each
#'   variant's metric. Use the registry of the `ndRef` the replicates ran
#'   with.
#' @param check `NULL`, or a function `(dir, replicate)` returning `TRUE`, or
#'   a single string saying why the replicate is not complete.
#' @return A list:
#'   * `metrics`: a `data.table` with the frameworkMetrics columns, the rows
#'     of the complete replicates;
#'   * `manifests`: a `data.table` (`scenario`, `replicate`, `name`, `value`),
#'     the manifests of the complete replicates;
#'   * `status`: a `data.table` (`scenario`, `replicate`, `expected`,
#'     `status`, `reason`), one row per expected replicate and per
#'     unexpected folder, by replicate.
#' @export
collectMetrics <- function(dir, scenario, expected, replicates = NULL,
                           frameworks = registry("frameworks"), check = NULL) {
  fail <- function(...) stop("collectMetrics: ", ..., call. = FALSE)
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    fail("dir must be an existing folder")
  }
  if (!is.character(scenario) || length(scenario) != 1L || is.na(scenario) || !nzchar(scenario)) {
    fail("scenario must be a single name")
  }
  if (!is.null(check) && !is.function(check)) fail("check must be NULL or a function")
  validateRegistry("frameworks", frameworks)
  expectedFor <- function(k) {
    asManifest(if (is.function(expected)) expected(k) else expected,
               function(...) fail("expected: ", ...))
  }
  if (is.null(replicates)) {
    n <- expectedFor(1L)["row.replicates"]
    n <- suppressWarnings(as.integer(n))
    if (is.na(n) || n < 1L) fail("give replicates, or a row.replicates field in expected")
    replicates <- seq_len(n)
  }
  if (!is.numeric(replicates) || !length(replicates) || anyNA(replicates) ||
      any(replicates < 1 | replicates != round(replicates)) || anyDuplicated(replicates)) {
    fail("replicates must be unique whole numbers, 1 or more")
  }
  replicates <- as.integer(replicates)
  top <- file.path(dir, scenario)
  folders <- if (dir.exists(top)) list.files(top, pattern = "^r[0-9]+$") else character()
  folders <- folders[dir.exists(file.path(top, folders))]
  found <- as.integer(sub("^r", "", folders))
  ids <- sort(union(replicates, found))

  status <- vector("list", length(ids))
  metrics <- list()
  manifests <- list()
  fireNone <- logical()
  for (i in seq_along(ids)) {
    k <- ids[i]
    d <- file.path(top, paste0("r", k))
    one <- function(s, reason = "") {
      data.table::data.table(scenario = scenario, replicate = k, expected = k %in% replicates,
                             status = s, reason = reason)
    }
    if (!k %in% replicates) {
      status[[i]] <- one("unexpected", "not an expected replicate; not read")
      next
    }
    if (!dir.exists(d)) { status[[i]] <- one("failed", "not run"); next }
    if (!file.exists(file.path(d, "DONE"))) { status[[i]] <- one("failed", "no DONE"); next }
    saved <- tryCatch(readManifestFile(file.path(d, "manifest.csv")), error = conditionMessage)
    if (is.character(saved) && is.null(names(saved))) {
      status[[i]] <- one("failed", saved)
      next
    }
    want <- expectedFor(k)
    present <- names(want) %in% names(saved)
    differs <- !present
    differs[present] <- saved[names(want)[present]] != want[present]
    if (any(differs)) {
      status[[i]] <- one("stale", paste0("manifest differs from the expected one: ",
                                         idList(names(want)[differs])))
      next
    }
    f <- file.path(d, "frameworkReport", "frameworkMetrics.csv")
    if (!file.exists(f)) {
      status[[i]] <- one("failed", "no frameworkReport/frameworkMetrics.csv")
      next
    }
    if (!is.null(check)) {
      ok <- check(d, k)
      if (!isTRUE(ok)) {
        status[[i]] <- one("failed", if (is.character(ok)) paste(ok, collapse = "; ") else "check refused it")
        next
      }
    }
    status[[i]] <- one("complete")
    m <- readMetricsFile(f, paste0("r", k), fail)
    lab <- paste0("r", k)
    if (any(m$scenario != scenario)) {
      fail(lab, " holds rows of scenario ", idList(setdiff(m$scenario, scenario)), ", not ", scenario)
    }
    if (any(m$replicate != k)) {
      fail("rows of replicate ", idList(setdiff(m$replicate, k)), " in ", lab)
    }
    if (any(!is.finite(m$value))) fail(lab, " has non-finite values (", sum(!is.finite(m$value)), " rows)")
    isContrib <- !is.na(m$type)
    bad <- isContrib != (m$metric == "typeContributionKm2")
    if (any(bad)) {
      fail(lab, ": a row with a type must be a typeContributionKm2 row and the other way round: ",
           idList(paste(m$metric[bad], m$type[bad], sep = " / ")))
    }
    none <- identical(unname(saved["fireTreatment"]), "none")
    if (none) m <- m[!(is.na(m$type) & m$metric %in% fireMetrics)]
    ck <- m[!is.na(m$type)]
    dup <- duplicated(ck[, c("year", "framework", "variant", "unit", "metric", "type")])
    if (any(dup)) {
      fail("duplicate contribution rows in ", lab, ": ",
           idList(paste(ck$year[dup], paste0(ck$framework[dup], "/", ck$variant[dup]),
                        ck$unit[dup], ck$type[dup])))
    }
    metrics[[lab]] <- m
    manifests[[lab]] <- data.table::data.table(scenario = scenario, replicate = k,
                                               name = names(saved), value = unname(saved))
    fireNone[lab] <- none
  }
  status <- data.table::rbindlist(status)
  if (!length(metrics)) {
    empty <- emptyMetrics()
    return(list(metrics = empty,
                manifests = data.table::data.table(scenario = character(), replicate = integer(),
                                                   name = character(), value = character()),
                status = status))
  }
  checkRequiredGrid(metrics, fireNone, frameworks, fail)
  list(metrics = data.table::rbindlist(metrics),
       manifests = data.table::rbindlist(manifests),
       status = status)
}

# A manifest given as a named character vector or a name/value table, as a
# named character vector with NA as "NA" (as tools/scenarios.R compares them).
asManifest <- function(x, fail) {
  if (is.data.frame(x)) {
    if (!all(c("name", "value") %in% names(x))) fail("a table needs columns name and value")
    x <- stats::setNames(as.character(x$value), as.character(x$name))
  }
  if (!is.character(x) && !is.logical(x) && !is.numeric(x)) {
    fail("must be a named character vector or a name/value table")
  }
  nm <- names(x)
  if (is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm)) {
    fail("needs unique, non-empty names")
  }
  x <- stats::setNames(as.character(x), nm)
  x[is.na(x)] <- "NA"
  x
}

# A replicate's manifest.csv as a named character vector, or a stop saying why
# it is malformed.
readManifestFile <- function(f) {
  if (!file.exists(f) || dir.exists(f)) stop("no manifest.csv", call. = FALSE)
  m <- tryCatch(utils::read.csv(f, colClasses = "character", na.strings = "NA",
                                strip.white = FALSE, encoding = "UTF-8", check.names = FALSE,
                                stringsAsFactors = FALSE),
                error = function(e) stop("manifest.csv malformed: ", conditionMessage(e), call. = FALSE),
                warning = function(w) stop("manifest.csv malformed: ", conditionMessage(w), call. = FALSE))
  if (!identical(names(m), c("name", "value"))) {
    stop("manifest.csv malformed: columns are not name, value", call. = FALSE)
  }
  if (anyNA(m$name) || any(!nzchar(m$name)) || anyDuplicated(m$name)) {
    stop("manifest.csv malformed: empty or duplicate names", call. = FALSE)
  }
  v <- m$value
  v[is.na(v)] <- "NA"
  stats::setNames(v, m$name)
}

emptyMetrics <- function() {
  data.table::data.table(run = character(), scenario = character(), replicate = integer(),
                         year = integer(), framework = character(), variant = character(),
                         herd = character(), unit = character(), type = character(),
                         metric = character(), value = numeric(), units = character(),
                         tier = character(), calibrated = logical())
}

# frameworkMetrics.csv with the frameworkMetrics column types.
readMetricsFile <- function(f, lab, fail) {
  m <- tryCatch(data.table::fread(f, colClasses = "character", na.strings = "NA"),
                error = function(e) fail(lab, ": frameworkMetrics.csv unreadable: ", conditionMessage(e)))
  if (!identical(names(m), metricsColumns)) {
    fail(lab, ": frameworkMetrics.csv columns must be, in order: ", paste(metricsColumns, collapse = ", "))
  }
  whole <- function(x, nm) {
    v <- suppressWarnings(as.numeric(x))
    if (anyNA(v) || any(v != round(v))) fail(lab, ": ", nm, " must be whole numbers")
    as.integer(v)
  }
  data.table::set(m, j = "replicate", value = whole(m$replicate, "replicate"))
  data.table::set(m, j = "year", value = whole(m$year, "year"))
  data.table::set(m, j = "value", value = suppressWarnings(as.numeric(m$value)))
  data.table::set(m, j = "calibrated", value = as.logical(m$calibrated))
  m
}

# Stops unless the required rows of every complete replicate form the full
# grid, one row each (see collectMetrics()).
checkRequiredGrid <- function(metrics, fireNone, frameworks, fail) {
  req <- lapply(metrics, function(m) m[is.na(m$type)])
  all <- data.table::rbindlist(req)
  years <- sort(unique(all$year))
  fv <- unique(all[, c("framework", "variant")])
  fwKey <- paste(frameworks$framework, frameworks$variant)
  family <- frameworks$metric[match(paste(fv$framework, fv$variant), fwKey)]
  if (anyNA(family)) {
    fail("framework/variant not in the frameworks registry: ",
         idList(paste(fv$framework, fv$variant, sep = " / ")[is.na(family)]))
  }
  unknown <- setdiff(family, names(requiredMetrics))
  if (length(unknown)) fail("no required metrics are defined for the framework metric ", idList(unknown))
  units <- unique(all[, c("framework", "variant", "unit")])
  for (lab in names(req)) {
    r <- req[[lab]]
    grid <- data.table::rbindlist(lapply(seq_len(nrow(fv)), function(i) {
      ms <- requiredMetrics[[family[i]]]
      if (fireNone[[lab]]) ms <- setdiff(ms, fireMetrics)
      u <- units$unit[units$framework == fv$framework[i] & units$variant == fv$variant[i]]
      data.table::CJ(year = years, framework = fv$framework[i], variant = fv$variant[i],
                     unit = u, metric = ms, sorted = FALSE)
    }))
    key <- function(d) paste(d$year, paste0(d$framework, "/", d$variant), d$unit, d$metric)
    have <- key(r)
    want <- key(grid)
    extra <- setdiff(have, want)
    if (length(extra)) fail("required rows of a metric not expected, in ", lab, ": ", idList(extra))
    missing <- setdiff(want, have)
    if (length(missing)) {
      fail("missing required rows: replicate ", sub("^r", "", lab), ": ", idList(missing))
    }
    dup <- unique(have[duplicated(have)])
    if (length(dup)) fail("duplicate required rows: replicate ", sub("^r", "", lab), ": ", idList(dup))
  }
  invisible(TRUE)
}

#' The tier of every tiered forecast value
#'
#' Tiers each required row (`type` `NA`) of `metrics` whose variant is in
#' `variants` and whose framework, unit and metric have a ladder in
#' `ladders`, with [tierOf()]: the same boundary evaluator as [assignTier()].
#' The ladders come from the thresholds registry (with the overrides the run
#' used), never from the metrics table: the `tier` already in `metrics` (as
#' [assignTier()] wrote it) is only checked. The call stops if a row has a
#' tier but no ladder, or a tier that differs from the ladder's (the ladders
#' are not the run's), or if a key has two rows in one year.
#'
#' @param metrics A frameworkMetrics table, usually `collectMetrics()$metrics`.
#' @param ladders A thresholds registry (see [registry()]), from the `ndRef`
#'   the replicates ran with, plus its overrides.
#' @param variants The variants to tier. Thresholds are written for the
#'   `plan` variant, as in [assignTier()].
#' @return A `data.table` with `scenario, replicate, framework, variant, unit,
#'   metric, year, value, tier, tierOrder` (integer), ordered by those keys
#'   and year.
#' @export
annualTiers <- function(metrics, ladders, variants = "plan") {
  fail <- function(...) stop("annualTiers: ", ..., call. = FALSE)
  stopifnot(is.data.frame(metrics))
  need <- c(replicateKey, "year", "type", "value", "tier")
  if (!all(need %in% names(metrics))) fail("metrics needs columns ", paste(need, collapse = ", "))
  validateRegistry("thresholds", ladders)
  ladders <- data.table::as.data.table(ladders)
  m <- data.table::as.data.table(metrics)
  m <- m[is.na(m$type) & m$variant %in% variants]
  out <- data.table::data.table(scenario = character(), replicate = integer(),
                                framework = character(), variant = character(), unit = character(),
                                metric = character(), year = integer(), value = numeric(),
                                tier = character(), tierOrder = integer())
  if (!nrow(m)) return(out)
  fum <- paste(m$framework, m$unit, m$metric, sep = " / ")
  thKey <- paste(ladders$framework, ladders$unit, ladders$metric, sep = " / ")
  has <- fum %in% thKey
  orphan <- !has & !is.na(m$tier)
  if (any(orphan)) fail("no ladder for tiered rows: ", idList(fum[orphan]))
  m <- m[has]
  fum <- fum[has]
  if (!nrow(m)) return(out)
  dup <- duplicated(m[, c(replicateKey, "year"), with = FALSE])
  if (any(dup)) fail("two rows for one key and year: ", idList(paste(fum[dup], m$year[dup])))
  tier <- character(nrow(m))
  ord <- integer(nrow(m))
  for (k in unique(fum)) {
    rows <- which(fum == k)
    th <- ladders[thKey == k]
    tier[rows] <- tierOf(m$value[rows], th)
    ord[rows] <- as.integer(th$tierOrder[match(tier[rows], th$tier)])
  }
  drift <- !is.na(m$tier) & m$tier != tier
  if (any(drift)) {
    fail("the ladder's tier differs from the run's tier (are these the thresholds the run used?): ",
         idList(paste0(fum[drift], " ", m$year[drift], ": ", tier[drift], " vs ", m$tier[drift])))
  }
  out <- data.table::data.table(scenario = m$scenario, replicate = as.integer(m$replicate),
                                framework = m$framework, variant = m$variant, unit = m$unit,
                                metric = m$metric, year = as.integer(m$year), value = m$value,
                                tier = tier, tierOrder = ord)
  data.table::setorderv(out, c(replicateKey, "year"))
  out
}

#' First crossing of each threshold, per replicate
#'
#' For each replicate and tiered key (framework, variant, unit, metric; see
#' [annualTiers()]) and each threshold, that is, each tier above the
#' ladder's lowest: whether the replicate is already at or above that tier at
#' its baseline (its first year), and otherwise the first year in which
#' [tierOf()] gives that tier or a higher one. A jump over a tier crosses it
#' too, in the same year. A later fall back does not undo a crossing (see
#' [tierOccupancy()] for the tier in each year).
#'
#' @inheritParams annualTiers
#' @return A `data.table` with `scenario, replicate, framework, variant, unit,
#'   metric, tier, tierOrder, baselineYear, baselineTier, baselineAtOrAbove,
#'   firstYear`; `firstYear` is `NA` for a replicate at or above the tier at
#'   baseline, or one that never reaches it.
#' @export
tierCrossings <- function(metrics, ladders, variants = "plan") {
  a <- annualTiers(metrics, ladders, variants)
  ladders <- data.table::as.data.table(ladders)
  out <- data.table::data.table(scenario = character(), replicate = integer(),
                                framework = character(), variant = character(), unit = character(),
                                metric = character(), tier = character(), tierOrder = integer(),
                                baselineYear = integer(), baselineTier = character(),
                                baselineAtOrAbove = logical(), firstYear = integer())
  if (!nrow(a)) return(out)
  groups <- split(a, by = replicateKey, keep.by = TRUE)
  rows <- lapply(groups, function(g) {
    th <- ladders[ladders$framework == g$framework[1] & ladders$unit == g$unit[1] &
                    ladders$metric == g$metric[1]]
    th <- th[order(th$tierOrder)][-1]
    b <- which.min(g$year)
    at <- g$tierOrder[b] >= th$tierOrder
    first <- vapply(seq_len(nrow(th)), function(i) {
      if (at[i]) return(NA_integer_)
      y <- g$year[g$tierOrder >= th$tierOrder[i]]
      if (length(y)) as.integer(min(y)) else NA_integer_
    }, integer(1))
    data.table::data.table(g[rep(1L, nrow(th)), replicateKey, with = FALSE],
                           tier = th$tier, tierOrder = as.integer(th$tierOrder),
                           baselineYear = g$year[b], baselineTier = g$tier[b],
                           baselineAtOrAbove = at, firstYear = first)
  })
  out <- data.table::rbindlist(c(list(out), rows))
  data.table::setorderv(out, c(replicateKey, "tierOrder"))
  out
}

#' Share of replicates that crossed each threshold, by year
#'
#' Summarises [tierCrossings()] over the complete replicates of each scenario,
#' per threshold (framework, variant, unit, metric, tier) and year in `years`:
#' * `nComplete`: the complete replicates (`status`);
#' * `nBaselineAtOrAbove`: those at or above the tier at baseline;
#' * `nAtRisk = nComplete - nBaselineAtOrAbove`;
#' * `nEverCrossed` and `shareEverCrossed`: those of the risk set that crossed
#'   in or before the year, and their share of `nAtRisk` (`NA`, never 0, when
#'   `nAtRisk` is 0). A crossing stays crossed;
#' * `nAtOrAbove` and `shareAtOrAbove`: those at or above the tier in that
#'   year (from `annual`), as a share of all complete replicates; it can fall;
#' * `forecastCoverage`: the unit's value in `forecastCoverage`, or `NA`.
#'
#' These are shares of replicates under the scenario's stated assumptions,
#' not probabilities: replicates differ in where development is placed, not
#' in its rates or in fire.
#'
#' The call stops unless, for every threshold, the replicates of `crossings`
#' and of `annual` are exactly the complete replicates of its scenario in
#' `status`, and each has a tier in every year of `years` (report years).
#'
#' @param crossings From [tierCrossings()].
#' @param years The years to summarise: report years of the metrics.
#' @param status `collectMetrics()$status` (columns `scenario`, `replicate`,
#'   `status`), of every scenario in `crossings`.
#' @param annual From [annualTiers()], of the same metrics and ladders.
#' @param forecastCoverage `NULL` (the default: `NA` for every unit), or a
#'   `data.frame` with columns `framework`, `unit` and `forecastCoverage`, one
#'   row per framework and unit. Provisional: the coverage table this is meant
#'   to read does not exist yet.
#' @return A `data.table` with `scenario, framework, variant, unit, metric,
#'   tier, tierOrder, year, nComplete, nBaselineAtOrAbove, nAtRisk,
#'   nEverCrossed, shareEverCrossed, nAtOrAbove, shareAtOrAbove,
#'   forecastCoverage`.
#' @export
crossingSummary <- function(crossings, years, status, annual, forecastCoverage = NULL) {
  fail <- function(...) stop("crossingSummary: ", ..., call. = FALSE)
  stopifnot(is.data.frame(crossings), is.data.frame(status), is.data.frame(annual))
  if (!is.numeric(years) || !length(years) || anyNA(years) || any(years != round(years))) {
    fail("years must be whole numbers")
  }
  years <- sort(unique(as.integer(years)))
  if (!all(c("scenario", "replicate", "status") %in% names(status))) {
    fail("status needs columns scenario, replicate and status")
  }
  cr <- data.table::as.data.table(crossings)
  an <- data.table::as.data.table(annual)
  st <- data.table::as.data.table(status)
  cov <- NULL
  if (!is.null(forecastCoverage)) {
    cov <- data.table::as.data.table(forecastCoverage)
    if (!all(c("framework", "unit", "forecastCoverage") %in% names(cov))) {
      fail("forecastCoverage needs columns framework, unit and forecastCoverage")
    }
    if (anyDuplicated(cov[, c("framework", "unit")])) {
      fail("forecastCoverage has more than one row for a framework and unit")
    }
  }
  thKey <- c(summaryKey, "tier", "tierOrder")
  groups <- unique(cr[, thKey, with = FALSE])
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    g <- groups[i]
    lab <- paste(unlist(g[, summaryKey, with = FALSE]), collapse = " / ")
    comp <- st$replicate[st$scenario == g$scenario & st$status == "complete"]
    sel <- cr$scenario == g$scenario & cr$framework == g$framework & cr$variant == g$variant &
      cr$unit == g$unit & cr$metric == g$metric & cr$tier == g$tier
    c1 <- cr[sel]
    if (!setequal(c1$replicate, comp) || anyDuplicated(c1$replicate)) {
      fail("the replicates of ", lab, " (", idList(sort(c1$replicate)),
           ") are not the complete replicates in status (", idList(sort(comp)), ")")
    }
    a1 <- an[an$scenario == g$scenario & an$framework == g$framework & an$variant == g$variant &
               an$unit == g$unit & an$metric == g$metric]
    n <- length(comp)
    nBase <- sum(c1$baselineAtOrAbove)
    nRisk <- n - nBase
    data.table::rbindlist(lapply(years, function(y) {
      ay <- a1[a1$year == y]
      if (!setequal(ay$replicate, comp) || anyDuplicated(ay$replicate)) {
        fail("year ", y, " has no tier for every complete replicate of ", lab,
             " (it must be a report year)")
      }
      nEver <- sum(!c1$baselineAtOrAbove & !is.na(c1$firstYear) & c1$firstYear <= y)
      nAt <- sum(ay$tierOrder >= g$tierOrder)
      data.table::data.table(g, year = y, nComplete = as.integer(n),
                             nBaselineAtOrAbove = as.integer(nBase), nAtRisk = as.integer(nRisk),
                             nEverCrossed = as.integer(nEver),
                             shareEverCrossed = if (nRisk == 0L) NA_real_ else nEver / nRisk,
                             nAtOrAbove = as.integer(nAt), shareAtOrAbove = nAt / n)
    }))
  })
  out <- data.table::rbindlist(rows)
  if (!nrow(out)) {
    out <- data.table::data.table(scenario = character(), framework = character(),
                                  variant = character(), unit = character(), metric = character(),
                                  tier = character(), tierOrder = integer(), year = integer(),
                                  nComplete = integer(), nBaselineAtOrAbove = integer(),
                                  nAtRisk = integer(), nEverCrossed = integer(),
                                  shareEverCrossed = numeric(), nAtOrAbove = integer(),
                                  shareAtOrAbove = numeric())
  }
  fc <- if (is.null(cov)) rep(NA_real_, nrow(out)) else
    cov$forecastCoverage[match(paste(out$framework, out$unit, sep = "\r"),
                               paste(cov$framework, cov$unit, sep = "\r"))]
  data.table::set(out, j = "forecastCoverage", value = fc)
  data.table::setorderv(out, c(summaryKey, "tierOrder", "year"))
  out
}

#' Share of replicates in each tier, per year
#'
#' For each scenario and tiered key (see [annualTiers()]) and each year, the
#' number and share of replicates whose value is in each tier of the ladder
#' in that year. This is occupancy, which can fall when a value falls back;
#' [crossingSummary()] gives the share that ever crossed. The denominator
#' `nComplete` is the number of replicates in `metrics` with a value that
#' year: pass the metrics of complete replicates only
#' (`collectMetrics()$metrics`).
#'
#' @inheritParams annualTiers
#' @return A `data.table` with `scenario, framework, variant, unit, metric,
#'   year, tier, tierOrder, nComplete, n, share`, every tier of the ladder
#'   included (`n` 0 where no replicate is in it).
#' @export
tierOccupancy <- function(metrics, ladders, variants = "plan") {
  a <- annualTiers(metrics, ladders, variants)
  ladders <- data.table::as.data.table(ladders)
  out <- data.table::data.table(scenario = character(), framework = character(),
                                variant = character(), unit = character(), metric = character(),
                                year = integer(), tier = character(), tierOrder = integer(),
                                nComplete = integer(), n = integer(), share = numeric())
  if (!nrow(a)) return(out)
  groups <- split(a, by = c(summaryKey, "year"), keep.by = TRUE)
  rows <- lapply(groups, function(g) {
    th <- ladders[ladders$framework == g$framework[1] & ladders$unit == g$unit[1] &
                    ladders$metric == g$metric[1]]
    th <- th[order(th$tierOrder)]
    nC <- data.table::uniqueN(g$replicate)
    n <- vapply(th$tier, function(t) sum(g$tier == t), integer(1), USE.NAMES = FALSE)
    data.table::data.table(g[rep(1L, nrow(th)), c(summaryKey, "year"), with = FALSE],
                           tier = th$tier, tierOrder = as.integer(th$tierOrder),
                           nComplete = as.integer(nC), n = as.integer(n), share = n / nC)
  })
  out <- data.table::rbindlist(c(list(out), rows))
  data.table::setorderv(out, c(summaryKey, "year", "tierOrder"))
  out
}
