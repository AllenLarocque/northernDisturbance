# Metrics that need fire: with fireTreatment `none` a percent framework's
# total is its human part, so these rows are dropped, not reported.
fireMetrics <- c("fireDisturbedPct", "totalDisturbedPct")

# The required (type NA) metrics of a framework variant, by the variant's
# effective `metric` (frameworkMethod()). A new metric family is a new entry.
requiredMetrics <- list(
  areaUnionKm2 = "totalDisturbanceKm2",
  percentDisturbed = c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct")
)
# The contribution metrics (rows with a type) a metric family may have.
contributionMetrics <- list(
  areaUnionKm2 = "typeContributionKm2",
  percentDisturbed = character()
)

# Manifest fields the scenario runner always writes (tools/scenarios.R,
# scenarioManifest()): both the expected and the saved manifest must have them.
# The first three name the replicate; the row fields give the report years.
# A field present with the value NA (an empty reportInterval) is not missing.
mandatoryFields <- c("row.scenario", "replicate", "ndRef", "formatVersion", "runSeed",
                     "row.start", "row.end", "row.reportInterval")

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
#' **Status.** Each expected replicate gets one status, in this order of
#' checks, and the call goes on:
#' * `failed`: its folder is missing ("not run"), it has no `DONE`, its
#'   `manifest.csv` is missing or malformed (columns other than `name`,
#'   `value`; a record of another number of fields; an empty or duplicate
#'   name), it has no `frameworkMetrics.csv`, or `check` refused it;
#' * `stale`: its manifest differs from `expected(k)`: a name in one and not
#'   the other, or a value that differs (`NA` compares as the text `"NA"`, as
#'   in the scenario runner). The reason names the fields;
#' * `complete`: otherwise;
#' * `unexpected`: a `r<k>` folder whose `k` is not in `replicates`; it is not
#'   read.
#'
#' **Stops.** The call stops, with no result, on a defect of the inputs or of
#' a complete replicate's metrics:
#' * `expected` is not a function, or `expected(k)` lacks a field the
#'   scenario runner always writes (`row.scenario`, `replicate`, `ndRef`,
#'   `formatVersion`, `runSeed`, `row.start`, `row.end`,
#'   `row.reportInterval`; a field present as `NA` is not missing), or does
#'   not name the replicate (`row.scenario` is `scenario`, `replicate` is `k`,
#'   `ndRef` is set). A saved manifest without one of them is `stale`;
#' * `frameworkMetrics.csv` is unreadable, has other columns, or has a record
#'   the reader would discard or warn about;
#' * a row of another scenario or replicate, or a value that is not finite;
#' * the required rows (`type` `NA`) are not the report grid with exactly one
#'   row each: years x framework/variant x unit x metric (see below);
#' * a contribution row (a `type` set) outside that grid (year, framework
#'   variant, unit; a metric its framework does not have), or two of them on
#'   one year x framework/variant x unit x metric x `type`. Contributions are
#'   sparse: any subset of the grid is valid.
#'
#' **The report grid** comes from the expected manifest and the reporting
#' units, never from the rows under test:
#' * years: `years`, or else `row.start` to `row.end` every
#'   `row.reportInterval` years (only `row.start` when it is empty), as the
#'   frameworkReport module reports;
#' * framework variants: `row.frameworks` (`framework/variant` pairs,
#'   `|`-separated); the metrics of each come from its effective `metric`
#'   ([frameworkMethod()], so a child variant inherits it):
#'   `totalDisturbanceKm2` for `areaUnionKm2`; `humanDisturbedPct`,
#'   `fireDisturbedPct` and `totalDisturbedPct` for `percentDisturbed`. With
#'   `fireTreatment` `none` in a replicate's manifest, its fire and total
#'   percent rows are dropped (the total would be the human part alone) and
#'   not required;
#' * units: for each framework, the rows of `units` in the unit sets of the
#'   study area (`row.studyArea` in `studyAreas`) that `frameworkUnits` lists
#'   for it, whose `framework` field names it (northStudyArea leaves out the
#'   units a `unitFilter` excludes). As in the report writer, a framework
#'   needs one such unit; a unit set may give none.
#'
#' @param dir The folder that holds the scenario folders (e.g. `outputs`).
#' @param scenario A single scenario name.
#' @param expected A function of the replicate number (an integer) returning
#'   that replicate's whole current manifest: a named character vector, or a
#'   `data.frame` with columns `name` and `value`.
#' @param units The reporting units: a `data.frame` (or `SpatVector`) with
#'   columns `unitSet`, `unit` and `framework` (frameworks `|`-separated), as
#'   the northStudyArea module gives them.
#' @param years `NULL` (the default: from the manifest's schedule), or the
#'   report years.
#' @param replicates The expected replicate numbers. `NULL` (the default)
#'   takes `1:n` from the `row.replicates` field of `expected(1L)`.
#' @param frameworks,frameworkUnits,studyAreas,unitSets The registries (see
#'   [registry()]) of the `ndRef` the replicates ran with, with the run's
#'   overrides. `unitSets` `NULL` is the shipped one.
#' @param check `NULL`, or a function `(dir, replicate)` returning `TRUE`, or
#'   a single string saying why the replicate is not complete (for example the
#'   runner's check of saved and prepared inputs).
#' @return A list:
#'   * `metrics`: a `data.table` with the frameworkMetrics columns, the rows
#'     of the complete replicates;
#'   * `manifests`: a `data.table` (`scenario`, `replicate`, `name`, `value`),
#'     the manifests of the complete replicates;
#'   * `status`: a `data.table` (`scenario`, `replicate`, `expected`,
#'     `status`, `reason`), one row per expected replicate and per
#'     unexpected folder, by replicate;
#'   * `years`: the report years;
#'   * `units`: the units of the grid, one row per framework and unit
#'     (`unitSet`, `unit`, `framework`), as [assignTier()] and
#'     [annualTiers()] take them.
#' @export
collectMetrics <- function(dir, scenario, expected, units, years = NULL, replicates = NULL,
                           frameworks = registry("frameworks"),
                           frameworkUnits = registry("frameworkUnits"),
                           studyAreas = registry("studyAreas"), unitSets = NULL,
                           check = NULL) {
  fail <- function(...) stop("collectMetrics: ", ..., call. = FALSE)
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    fail("dir must be an existing folder")
  }
  if (!is.character(scenario) || length(scenario) != 1L || is.na(scenario) || !nzchar(scenario)) {
    fail("scenario must be a single name")
  }
  if (!is.function(expected)) {
    fail("expected must be a function of the replicate number returning its whole manifest")
  }
  if (!is.null(check) && !is.function(check)) fail("check must be NULL or a function")
  unitSets <- effectiveUnitSets(unitSets)
  validateRegistry("frameworks", frameworks)
  validateRegistry("frameworkUnits", frameworkUnits, unitSets = unitSets)
  validateRegistry("studyAreas", studyAreas, unitSets = unitSets)
  expectedFor <- function(k) {
    e <- asManifest(expected(k), function(...) fail("expected(", k, "): ", ...))
    miss <- setdiff(mandatoryFields, names(e))
    if (length(miss)) fail("expected(", k, ") lacks ", idList(miss))
    if (e[["row.scenario"]] != scenario) {
      fail("expected(", k, ") has row.scenario ", e[["row.scenario"]], ", not ", scenario)
    }
    if (e[["replicate"]] != as.character(k)) {
      fail("expected(", k, ") has replicate ", e[["replicate"]], ", not ", k)
    }
    if (e[["ndRef"]] %in% c("NA", "")) fail("expected(", k, ") has no ndRef")
    e
  }
  if (is.null(replicates)) {
    n <- suppressWarnings(as.integer(expectedFor(1L)["row.replicates"]))
    if (is.na(n) || n < 1L) fail("give replicates, or a row.replicates field in expected")
    replicates <- seq_len(n)
  }
  if (!is.numeric(replicates) || !length(replicates) || anyNA(replicates) ||
      any(replicates < 1 | replicates != round(replicates)) || anyDuplicated(replicates)) {
    fail("replicates must be unique whole numbers, 1 or more")
  }
  replicates <- as.integer(replicates)
  # The grid: from the current scenario row (the first expected replicate's;
  # a complete replicate's manifest equals its expected one).
  e1 <- expectedFor(replicates[1])
  if (is.null(years)) years <- scheduleYears(e1, fail)
  if (!is.numeric(years) || !length(years) || anyNA(years) || any(years != round(years))) {
    fail("years must be whole numbers")
  }
  years <- sort(unique(as.integer(years)))
  scope <- reportScope(e1, units, frameworks, frameworkUnits, studyAreas, unitSets, fail)

  top <- file.path(dir, scenario)
  folders <- if (dir.exists(top)) list.files(top, pattern = "^r[0-9]+$") else character()
  folders <- folders[dir.exists(file.path(top, folders))]
  ids <- sort(union(replicates, as.integer(sub("^r", "", folders))))

  status <- vector("list", length(ids))
  metrics <- list()
  manifests <- list()
  for (i in seq_along(ids)) {
    k <- ids[i]
    d <- file.path(top, paste0("r", k))
    lab <- paste0("r", k)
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
    saved <- tryCatch(readManifestFile(file.path(d, "manifest.csv")),
                      error = function(e) structure(conditionMessage(e), class = "bad"))
    if (inherits(saved, "bad")) { status[[i]] <- one("failed", unclass(saved)); next }
    want <- expectedFor(k)
    keys <- union(names(saved), names(want))
    differs <- keys[!keys %in% names(saved) | !keys %in% names(want) |
                      saved[keys] != want[keys]]
    if (length(differs)) {
      status[[i]] <- one("stale", paste0("manifest differs from the expected one: ", idList(differs)))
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
    m <- readMetricsFile(f, lab, fail)
    if (any(m$scenario != scenario)) {
      fail(lab, " holds rows of scenario ", idList(setdiff(m$scenario, scenario)), ", not ", scenario)
    }
    if (any(m$replicate != k)) fail("rows of replicate ", idList(setdiff(m$replicate, k)), " in ", lab)
    if (any(!is.finite(m$value))) fail(lab, " has non-finite values (", sum(!is.finite(m$value)), " rows)")
    if (identical(unname(saved["fireTreatment"]), "none")) {
      m <- m[!(is.na(m$type) & m$metric %in% fireMetrics)]
    }
    checkGrid(m, lab, years, scope, none = identical(unname(saved["fireTreatment"]), "none"), fail)
    metrics[[lab]] <- m
    manifests[[lab]] <- data.table::data.table(scenario = scenario, replicate = k,
                                               name = names(saved), value = unname(saved))
  }
  status <- data.table::rbindlist(status)
  gridUnits <- unique(scope[, c("unitSet", "unit", "framework")])
  list(metrics = if (length(metrics)) data.table::rbindlist(metrics) else emptyMetrics(),
       manifests = if (length(manifests)) data.table::rbindlist(manifests) else
         data.table::data.table(scenario = character(), replicate = integer(),
                                name = character(), value = character()),
       status = status, years = years, units = gridUnits)
}

# The report years of a scenario row: start to end every reportInterval, or
# start alone when reportInterval is empty (the frameworkReport schedule).
scheduleYears <- function(e, fail) {
  get <- function(n) {
    v <- if (n %in% names(e)) e[[n]] else "NA"
    if (v %in% c("NA", "")) NA_real_ else suppressWarnings(as.numeric(v))
  }
  start <- get("row.start")
  end <- get("row.end")
  int <- get("row.reportInterval")
  if (is.na(start) || is.na(end) || start != round(start) || end < start) {
    fail("expected needs whole row.start and row.end (end >= start), or give years")
  }
  if (is.na(int)) return(start)
  if (int < 1 || int != round(int)) fail("row.reportInterval must be a whole number, 1 or more")
  seq(start, end, by = int)
}

# The units of the report grid: one row per framework variant, unit set and
# unit, with the variant's metric family.
reportScope <- function(e, units, frameworks, frameworkUnits, studyAreas, unitSets, fail) {
  for (n in c("row.frameworks", "row.studyArea")) {
    if (!n %in% names(e) || e[[n]] %in% c("NA", "")) fail("expected needs ", n)
  }
  if (inherits(units, "SpatVector")) units <- terra::values(units)
  if (!is.data.frame(units) || !all(c("unitSet", "unit", "framework") %in% names(units))) {
    fail("units needs columns unitSet, unit and framework")
  }
  units <- expandUnits(units)
  pairs <- strsplit(e[["row.frameworks"]], "|", fixed = TRUE)[[1]]
  if (!all(grepl("^[^/|]+/[^/|]+$", pairs)) || anyDuplicated(pairs)) {
    fail("row.frameworks must be distinct framework/variant pairs separated by |")
  }
  area <- studyAreas$unitSets[studyAreas$studyArea == e[["row.studyArea"]]]
  if (length(area) != 1L) fail("study area ", e[["row.studyArea"]], " is not in studyAreas")
  areaSets <- strsplit(area, "|", fixed = TRUE)[[1]]
  data.table::rbindlist(lapply(pairs, function(p) {
    fw <- sub("/.*$", "", p)
    variant <- sub("^.*/", "", p)
    family <- tryCatch(frameworkMethod(fw, variant, frameworks)$metric,
                       error = function(err) fail("framework/variant ", p, ": ", conditionMessage(err)))
    if (!family %in% names(requiredMetrics)) {
      fail("no required metrics are defined for the framework metric ", family, " (", p, ")")
    }
    sets <- intersect(areaSets, frameworkUnits$unitSet[frameworkUnits$framework == fw])
    if (!length(sets)) fail("no unit set of ", e[["row.studyArea"]], " is in frameworkUnits for ", fw)
    # As the report writer: the framework needs a unit across its unit sets; a
    # set whose units a unitFilter left out of the framework adds none.
    u <- unique(units[units$framework == fw & units$unitSet %in% sets, c("unitSet", "unit")])
    if (!nrow(u)) {
      fail("no reporting units for ", fw, " in units (its unit sets in ", e[["row.studyArea"]], ": ",
           idList(sets), ")")
    }
    data.table::data.table(framework = fw, variant = variant, family = family,
                           unitSet = u$unitSet, unit = u$unit)
  }))
}

# Units with a "|"-separated framework field as one row per framework and
# unit (blanks around entries ignored), as assignTier() joins them.
expandUnits <- function(units) {
  fw <- as.character(units$framework)
  fw[is.na(fw)] <- ""
  fw <- lapply(strsplit(fw, "|", fixed = TRUE), trimws)
  n <- lengths(fw)
  data.table::data.table(unitSet = rep(as.character(units$unitSet), n),
                         unit = rep(as.character(units$unit), n), framework = unlist(fw))
}

# Stops unless the rows of one replicate (`lab`) are the report grid: the
# required rows exactly, the contribution rows within it and unique.
checkGrid <- function(m, lab, years, scope, none, fail) {
  isContrib <- !is.na(m$type)
  # paste() of zero-length columns with a constant gives one string: guard it.
  key <- function(d) {
    if (!nrow(d)) return(character())
    paste(d$year, paste0(d$framework, "/", d$variant), d$unit, d$metric)
  }
  req <- m[!isContrib]
  grid <- data.table::rbindlist(lapply(seq_len(nrow(scope)), function(i) {
    ms <- requiredMetrics[[scope$family[i]]]
    if (none) ms <- setdiff(ms, fireMetrics)
    data.table::CJ(year = years, framework = scope$framework[i], variant = scope$variant[i],
                   unit = scope$unit[i], metric = ms, sorted = FALSE)
  }))
  have <- key(req)
  want <- key(grid)
  extra <- setdiff(have, want)
  if (length(extra)) fail("required rows not in the report grid, in ", lab, ": ", idList(extra))
  missing <- setdiff(want, have)
  if (length(missing)) {
    fail("missing required rows: replicate ", sub("^r", "", lab), ": ", idList(missing))
  }
  dup <- unique(have[duplicated(have)])
  if (length(dup)) fail("duplicate required rows: replicate ", sub("^r", "", lab), ": ", idList(dup))
  ck <- m[isContrib]
  if (!nrow(ck)) return(invisible(TRUE))
  cgrid <- data.table::rbindlist(lapply(seq_len(nrow(scope)), function(i) {
    ms <- contributionMetrics[[scope$family[i]]]
    if (!length(ms)) return(NULL)
    data.table::CJ(year = years, framework = scope$framework[i], variant = scope$variant[i],
                   unit = scope$unit[i], metric = ms, sorted = FALSE)
  }))
  out <- !key(ck) %in% (if (is.null(cgrid) || !nrow(cgrid)) character() else key(cgrid))
  if (any(out)) {
    fail("contribution rows outside the report grid, in ", lab, ": ",
         idList(paste(key(ck)[out], ck$type[out])))
  }
  dup <- duplicated(ck[, c("year", "framework", "variant", "unit", "metric", "type")])
  if (any(dup)) {
    fail("duplicate contribution rows in ", lab, ": ", idList(paste(key(ck)[dup], ck$type[dup])))
  }
  invisible(TRUE)
}

# A manifest given as a named character vector or a name/value table, as a
# named character vector with NA as "NA" (as the scenario runner compares them).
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

# A replicate's manifest.csv as a named character vector (NA as "NA"), or a
# stop saying why it is malformed. Records, not lines, are counted: a quoted
# field may hold a newline. Every record must have two fields, as the scenario
# runner's check requires (read.csv() would take a third as row names).
readManifestFile <- function(f) {
  bad <- function(...) stop("manifest.csv malformed: ", ..., call. = FALSE)
  if (!file.exists(f) || dir.exists(f)) stop("no manifest.csv", call. = FALSE)
  m <- tryCatch(utils::read.csv(f, colClasses = "character", na.strings = "NA",
                                strip.white = FALSE, encoding = "UTF-8", check.names = FALSE,
                                stringsAsFactors = FALSE),
                error = function(e) bad(conditionMessage(e)),
                warning = function(w) bad(conditionMessage(w)))
  if (!identical(names(m), c("name", "value"))) bad("columns are not name, value")
  nf <- tryCatch(utils::count.fields(f, sep = ",", quote = "\"", blank.lines.skip = TRUE,
                                     comment.char = ""),
                 warning = function(w) NA, error = function(e) NA)
  records <- nf[!is.na(nf)]
  if (!length(records) || any(records != 2L) || length(records) != nrow(m) + 1L) {
    bad(length(records) - 1L, " records of 2 fields expected as ", nrow(m), " read")
  }
  if (anyNA(m$name) || any(!nzchar(m$name)) || anyDuplicated(m$name)) {
    bad("empty or duplicate names")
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

# frameworkMetrics.csv with the frameworkMetrics column types. Any warning of
# the reader (a record it discards or cuts) stops the call. Warnings are
# collected, not turned into errors inside fread(): an error raised there
# leaves fread() unclean for the next call.
readMetricsFile <- function(f, lab, fail) {
  warned <- character()
  m <- tryCatch(withCallingHandlers(
    data.table::fread(f, colClasses = "character", na.strings = "NA", header = TRUE),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) fail(lab, ": frameworkMetrics.csv unreadable: ", conditionMessage(e)))
  if (length(warned)) fail(lab, ": frameworkMetrics.csv: ", warned[1])
  if (!identical(names(m), metricsColumns)) {
    fail(lab, ": frameworkMetrics.csv columns must be, in order: ", paste(metricsColumns, collapse = ", "))
  }
  whole <- function(x, nm) {
    v <- suppressWarnings(as.numeric(x))
    if (anyNA(v) || any(v != round(v))) fail(lab, ": frameworkMetrics.csv ", nm, " must be whole numbers")
    as.integer(v)
  }
  data.table::set(m, j = "replicate", value = whole(m$replicate, "replicate"))
  data.table::set(m, j = "year", value = whole(m$year, "year"))
  data.table::set(m, j = "value", value = suppressWarnings(as.numeric(m$value)))
  data.table::set(m, j = "calibrated", value = as.logical(m$calibrated))
  m
}

# The metrics and units of a tier call: from a collectMetrics() result, or a
# metrics table with units given. Units are never optional: with no units,
# assignTier() cannot tell a unit's unit set and may apply another set's rule.
tierInput <- function(x, units, fail) {
  if (is.list(x) && !is.data.frame(x)) {
    if (!all(c("metrics", "units") %in% names(x))) {
      fail("x must be a collectMetrics() result or a frameworkMetrics table")
    }
    if (!is.null(units)) fail("units come with a collectMetrics() result; do not give them too")
    return(list(metrics = x$metrics, units = unique(expandUnits(x$units))))
  }
  if (!is.data.frame(x)) fail("x must be a collectMetrics() result or a frameworkMetrics table")
  if (is.null(units)) fail("units are required with a metrics table (the report's units)")
  if (inherits(units, "SpatVector")) units <- terra::values(units)
  if (!is.data.frame(units) || !all(c("unitSet", "unit", "framework") %in% names(units))) {
    fail("units needs columns unitSet, unit and framework")
  }
  list(metrics = x, units = unique(expandUnits(units)))
}

#' The tier of every tiered forecast value
#'
#' Tiers the metrics of `x` with [assignTier()] over the report's units, so
#' with its eligibility (the plan
#' variant's required rows, on a unit set and unit that `frameworkUnits`
#' marks `tiered`) and its boundaries (the helpers [tierOf()] uses too), with
#' `ladders` as the thresholds. The ladders come from the thresholds registry
#' (with the overrides the run used), never from the metrics table: the
#' `tier` already in `metrics` is only checked, and the call stops where it
#' is set and differs (the ladders are not the run's). Rows left untiered get
#' no row here.
#'
#' @param x A [collectMetrics()] result (its `metrics` and `units`), or a
#'   frameworkMetrics table with `units` given.
#' @param ladders A thresholds registry (see [registry()]), from the `ndRef`
#'   the replicates ran with, plus its overrides.
#' @param frameworks,frameworkUnits,unitSets As for [assignTier()].
#' @param units The reporting units, as for [assignTier()] (columns
#'   `unitSet`, `unit`, `framework`, frameworks `|`-separated): required with a
#'   metrics table, not allowed with a [collectMetrics()] result, which
#'   carries them. They decide which unit set a unit is in, and so its
#'   eligibility.
#' @return A `data.table` with `scenario, replicate, framework, variant, unit,
#'   metric, year, value, tier, tierOrder` (the ladder's own, numeric),
#'   ordered by those keys and year.
#' @export
annualTiers <- function(x, ladders, units, frameworks = registry("frameworks"),
                        frameworkUnits = registry("frameworkUnits"), unitSets = NULL) {
  fail <- function(...) stop("annualTiers: ", ..., call. = FALSE)
  input <- tierInput(x, if (missing(units)) NULL else units, fail)
  metrics <- input$metrics
  units <- input$units
  ladders <- data.table::as.data.table(ladders)
  tiered <- assignTier(metrics, thresholds = ladders, frameworks = frameworks,
                       frameworkUnits = frameworkUnits, units = units, unitSets = unitSets)
  saved <- data.table::as.data.table(metrics)$tier
  drift <- !is.na(saved) & (is.na(tiered$tier) | saved != tiered$tier)
  if (any(drift)) {
    fail("the ladder's tier differs from the run's tier (are these the thresholds the run used?): ",
         idList(paste0(tiered$framework[drift], " / ", tiered$unit[drift], " / ",
                       tiered$metric[drift], " ", tiered$year[drift], ": ",
                       tiered$tier[drift], " vs ", saved[drift])))
  }
  m <- tiered[!is.na(tiered$tier)]
  thKey <- paste(ladders$framework, ladders$unit, ladders$metric, ladders$tier, sep = "\r")
  ord <- ladders$tierOrder[match(paste(m$framework, m$unit, m$metric, m$tier, sep = "\r"), thKey)]
  out <- data.table::data.table(scenario = as.character(m$scenario), replicate = as.integer(m$replicate),
                                framework = m$framework, variant = m$variant, unit = m$unit,
                                metric = m$metric, year = as.integer(m$year),
                                value = as.numeric(m$value), tier = m$tier,
                                tierOrder = as.numeric(ord))
  dup <- duplicated(out[, c(replicateKey, "year"), with = FALSE])
  if (any(dup)) {
    fail("two rows for one key and year: ",
         idList(paste(out$framework[dup], out$unit[dup], out$metric[dup], out$year[dup])))
  }
  data.table::setorderv(out, c(replicateKey, "year"))
  out
}

#' First crossing of each threshold, per replicate
#'
#' For each replicate and tiered key (framework, variant, unit, metric; see
#' [annualTiers()]) and each threshold, that is, each tier above the
#' ladder's lowest: whether the replicate is already at or above that tier at
#' its baseline (its first year), and otherwise the first year in which its
#' tier is that tier or a higher one. A jump over a tier crosses it too, in
#' the same year. A later fall back does not undo a crossing. Tiers are
#' compared by the ladder's `tierOrder`, as it is.
#'
#' The annual history the crossings come from is returned with them, so that
#' [crossingSummary()] reads both from one trajectory.
#'
#' @inheritParams annualTiers
#' @return A list:
#'   * `crossings`: a `data.table` with `scenario, replicate, framework,
#'     variant, unit, metric, tier, tierOrder, baselineYear, baselineTier,
#'     baselineAtOrAbove, firstYear`; `firstYear` is `NA` for a replicate at
#'     or above the tier at baseline, or one that never reaches it;
#'   * `annual`: the [annualTiers()] table.
#' @export
tierCrossings <- function(x, ladders, units, frameworks = registry("frameworks"),
                          frameworkUnits = registry("frameworkUnits"), unitSets = NULL) {
  fail <- function(...) stop("tierCrossings: ", ..., call. = FALSE)
  input <- tierInput(x, if (missing(units)) NULL else units, fail)
  a <- annualTiers(input$metrics, ladders, input$units, frameworks, frameworkUnits, unitSets)
  ladders <- data.table::as.data.table(ladders)
  out <- data.table::data.table(scenario = character(), replicate = integer(),
                                framework = character(), variant = character(), unit = character(),
                                metric = character(), tier = character(), tierOrder = numeric(),
                                baselineYear = integer(), baselineTier = character(),
                                baselineAtOrAbove = logical(), firstYear = integer())
  if (nrow(a)) {
    rows <- lapply(split(a, by = replicateKey, keep.by = TRUE), function(g) {
      keep <- ladders$framework == g$framework[1] & ladders$unit == g$unit[1] &
        ladders$metric == g$metric[1]
      th <- ladders[keep]
      th <- th[order(th$tierOrder)][-1]
      crossingsOf(g, th$tier, th$tierOrder)
    })
    out <- data.table::rbindlist(c(list(out), rows))
    data.table::setorderv(out, c(replicateKey, "tierOrder"))
  }
  list(crossings = out, annual = a)
}

# The crossing rows of one replicate's annual history `g` (one key) for the
# thresholds `tiers` with orders `ord`.
crossingsOf <- function(g, tiers, ord) {
  b <- which.min(g$year)
  at <- g$tierOrder[b] >= ord
  first <- vapply(seq_along(ord), function(i) {
    if (at[i]) return(NA_integer_)
    y <- g$year[g$tierOrder >= ord[i]]
    if (length(y)) as.integer(min(y)) else NA_integer_
  }, integer(1))
  data.table::data.table(g[rep(1L, length(ord)), replicateKey, with = FALSE],
                         tier = tiers, tierOrder = as.numeric(ord),
                         baselineYear = g$year[b], baselineTier = g$tier[b],
                         baselineAtOrAbove = at, firstYear = first)
}

#' Share of replicates that crossed each threshold, by year
#'
#' Summarises a [tierCrossings()] result over the complete replicates of each
#' scenario, per threshold (framework, variant, unit, metric, tier) and year
#' in `years`:
#' * `nComplete`: the complete replicates (`status`);
#' * `nBaselineAtOrAbove`: those at or above the tier at baseline;
#' * `nAtRisk = nComplete - nBaselineAtOrAbove`;
#' * `nEverCrossed` and `shareEverCrossed`: those of the risk set that crossed
#'   in or before the year, and their share of `nAtRisk` (`NA`, never 0, when
#'   `nAtRisk` is 0). A crossing stays crossed;
#' * `nAtOrAbove` and `shareAtOrAbove`: those at or above the tier in that
#'   year (from the annual history), as a share of all complete replicates; it
#'   can fall;
#' * `forecastCoverage`: the unit's value in `forecastCoverage`, or `NA`.
#'
#' These are shares of replicates under the scenario's stated assumptions,
#' not probabilities: replicates differ in where development is placed, not
#' in its rates or in fire.
#'
#' The call stops unless the crossings agree with their annual history (the
#' baseline tier and every first year), `status` has one row per scenario and
#' replicate, the replicates of every threshold are exactly the complete
#' replicates of its scenario, and each has a tier in every year of `years`
#' (report years).
#'
#' @param crossings A [tierCrossings()] result: a list with `crossings` and
#'   `annual`.
#' @param years The years to summarise: report years of the metrics.
#' @param status `collectMetrics()$status` (columns `scenario`, `replicate`,
#'   `status`), of every scenario in `crossings`.
#' @param forecastCoverage `NULL` (the default: `NA` for every unit), or a
#'   `data.frame` with columns `framework`, `unit` and `forecastCoverage`, one
#'   row per framework and unit. Provisional: the coverage table this is meant
#'   to read does not exist yet.
#' @return A `data.table` with `scenario, framework, variant, unit, metric,
#'   tier, tierOrder, year, nComplete, nBaselineAtOrAbove, nAtRisk,
#'   nEverCrossed, shareEverCrossed, nAtOrAbove, shareAtOrAbove,
#'   forecastCoverage`.
#' @export
crossingSummary <- function(crossings, years, status, forecastCoverage = NULL) {
  fail <- function(...) stop("crossingSummary: ", ..., call. = FALSE)
  if (!is.list(crossings) || is.data.frame(crossings) ||
      !identical(names(crossings), c("crossings", "annual"))) {
    fail("crossings must be a tierCrossings() result (a list of crossings and annual)")
  }
  cr <- data.table::as.data.table(crossings$crossings)
  an <- data.table::as.data.table(crossings$annual)
  if (!is.data.frame(status) || !all(c("scenario", "replicate", "status") %in% names(status))) {
    fail("status needs columns scenario, replicate and status")
  }
  st <- data.table::as.data.table(status)
  if (anyDuplicated(st[, c("scenario", "replicate")])) {
    fail("duplicate scenario / replicate rows in status")
  }
  if (!is.numeric(years) || !length(years) || anyNA(years) || any(years != round(years))) {
    fail("years must be whole numbers")
  }
  years <- sort(unique(as.integer(years)))
  # One trajectory: the crossings must be those of the annual history.
  if (nrow(cr)) {
    again <- data.table::rbindlist(lapply(split(cr, by = replicateKey, keep.by = TRUE), function(c1) {
      g <- an[an$scenario == c1$scenario[1] & an$replicate == c1$replicate[1] &
                an$framework == c1$framework[1] & an$variant == c1$variant[1] &
                an$unit == c1$unit[1] & an$metric == c1$metric[1]]
      if (!nrow(g)) fail("crossings and annual history do not agree: no history for ",
                         paste(unlist(c1[1, replicateKey, with = FALSE]), collapse = " / "))
      crossingsOf(g, c1$tier, c1$tierOrder)
    }))
    data.table::setorderv(again, c(replicateKey, "tierOrder"))
    mine <- data.table::copy(cr)
    data.table::setorderv(mine, c(replicateKey, "tierOrder"))
    if (!isTRUE(all.equal(as.data.frame(mine), as.data.frame(again), check.attributes = FALSE))) {
      fail("crossings and annual history do not agree; pass one tierCrossings() result")
    }
  }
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
                                  tier = character(), tierOrder = numeric(), year = integer(),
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
tierOccupancy <- function(x, ladders, units, frameworks = registry("frameworks"),
                          frameworkUnits = registry("frameworkUnits"), unitSets = NULL) {
  fail <- function(...) stop("tierOccupancy: ", ..., call. = FALSE)
  input <- tierInput(x, if (missing(units)) NULL else units, fail)
  a <- annualTiers(input$metrics, ladders, input$units, frameworks, frameworkUnits, unitSets)
  ladders <- data.table::as.data.table(ladders)
  out <- data.table::data.table(scenario = character(), framework = character(),
                                variant = character(), unit = character(), metric = character(),
                                year = integer(), tier = character(), tierOrder = numeric(),
                                nComplete = integer(), n = integer(), share = numeric())
  if (!nrow(a)) return(out)
  rows <- lapply(split(a, by = c(summaryKey, "year"), keep.by = TRUE), function(g) {
    keep <- ladders$framework == g$framework[1] & ladders$unit == g$unit[1] &
      ladders$metric == g$metric[1]
    th <- ladders[keep]
    th <- th[order(th$tierOrder)]
    nC <- data.table::uniqueN(g$replicate)
    n <- vapply(th$tier, function(t) sum(g$tier == t), integer(1), USE.NAMES = FALSE)
    data.table::data.table(g[rep(1L, nrow(th)), c(summaryKey, "year"), with = FALSE],
                           tier = th$tier, tierOrder = as.numeric(th$tierOrder),
                           nComplete = as.integer(nC), n = as.integer(n), share = n / nC)
  })
  out <- data.table::rbindlist(c(list(out), rows))
  data.table::setorderv(out, c(summaryKey, "year", "tierOrder"))
  out
}
