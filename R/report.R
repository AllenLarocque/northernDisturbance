# Columns of a frameworkMetrics table, in order.
metricsColumns <- c("run", "scenario", "replicate", "year", "framework", "variant",
                    "herd", "unit", "type", "metric", "value", "units", "tier",
                    "calibrated")

#' Disturbance per reporting unit
#'
#' Clips the zones of influence of one framework variant (from
#' [buildInfluence()]) to each reporting unit with [terra::intersect()] and
#' measures their planar area in km² (`ESRI:102002`, `expanse(transform =
#' FALSE)`).
#'
#' Rows, per unit in the order of `units`:
#' * one total row: metric `totalDisturbanceKm2`, `type` `NA`. A unit with no
#'   zones (or an empty `zones` input) gets a total of 0, never a missing row;
#' * then one row per type with area in the unit, in the row order of `zones`
#'   (buildInfluence orders them by precedence): metric
#'   `typeContributionKm2`. A type with no area in a unit has no row there: a
#'   missing type contributes 0, as in [buildInfluence()], which drops fully
#'   erased types. Since types are disjoint, the contributions of a unit sum
#'   to its total (the total is that sum).
#'
#' `zones` must hold one row per type, with disjoint types, as
#' [buildInfluence()] returns them; the call stops on a duplicate type or on
#' zones that overlap (the sum of the types' areas exceeds the area of their
#' union), since the total would then count overlap twice.
#'
#' For a framework variant whose `metric` in the frameworks registry is
#' `percentDisturbed` (ECCC boreal), zones of different types may overlap
#' (fire is kept whole, see [buildInfluence()]) and each unit gets three
#' total rows (`type` `NA`, `units` `"pct"`), in this order:
#' `humanDisturbedPct` (union of the zones of types whose class is not
#' `natural`), `fireDisturbedPct` (union of the zones of `natural` types) and
#' `totalDisturbedPct` (union of all zones), each as a percentage of the
#' planar area of the unit polygon in `ESRI:102002`. A unit with no zones
#' gets 0, never a missing row. There are no per-type rows.
#'
#' `tier` and `calibrated` are `NA`; [assignTier()] fills them.
#'
#' @param zones A polygon `SpatVector` in `ESRI:102002` with a `type` column,
#'   usually from [buildInfluence()]. It may have 0 rows.
#' @param units A polygon `SpatVector` in `ESRI:102002` with a `unit` column:
#'   one row per unit, unique non-missing names (the northStudyArea module's
#'   reporting units).
#' @param framework,variant The framework variant the zones were built for.
#' @param year A single whole year, 1 to 9999.
#' @param run,scenario Single run and scenario names; `scenario` defaults to
#'   `run`.
#' @param replicate A single whole replicate number, 1 or more.
#' @param herd A single herd name, or `NA`.
#' @param frameworks A frameworks registry, for the variant's `metric`. A
#'   framework variant not in it is treated as an area metric.
#' @param types A disturbanceTypes registry, for the class of each type
#'   (percent metrics only).
#' @param fire `NULL`, or the [prepareFire()] result the zones were built
#'   with (percent metrics only). The fire and total percentages then come from
#'   its tiles: the total is fire plus the other zones minus their overlap, which
#'   is the area of the union without dissolving the fire again. The call stops
#'   if it was prepared for another framework variant, or if the fire in `zones`
#'   is not exactly the one [buildInfluence()] gives with it.
#' @return A `data.table` with the frameworkMetrics columns `run, scenario,
#'   replicate, year, framework, variant, herd, unit, type, metric, value,
#'   units, tier, calibrated`; `units` is `"km2"` (`"pct"` for percent
#'   metrics).
#' @export
unitMetrics <- function(zones, units, framework, variant, year, run,
                        scenario = run, replicate = 1L, herd = NA,
                        frameworks = registry("frameworks"),
                        types = registry("disturbanceTypes"), fire = NULL) {
  fail <- function(...) stop("unitMetrics: ", ..., call. = FALSE)
  one <- function(x, nm, na = FALSE) {
    if (length(x) != 1L || (!na && is.na(x))) fail(nm, " must be a single value")
  }
  one(framework, "framework"); one(variant, "variant"); one(run, "run")
  one(scenario, "scenario"); one(herd, "herd", na = TRUE)
  # Bounded so as.integer() never gives NA (Inf and huge values included).
  whole <- function(x, nm, lo, hi) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x != round(x) ||
        x < lo || x > hi) {
      fail(nm, " must be a single whole number from ", lo, " to ", hi)
    }
  }
  whole(year, "year", 1, 9999)
  whole(replicate, "replicate", 1, .Machine$integer.max)
  for (nm in c("zones", "units")) {
    v <- get(nm)
    if (!inherits(v, "SpatVector")) fail(nm, " must be a SpatVector")
    if (!terra::same.crs(v, featureCRS)) {
      fail(nm, " are not in ", featureCRS, "; project them first")
    }
    if (nrow(v) > 0L && terra::geomtype(v) != "polygons") fail(nm, " must be polygons")
  }
  if (!"unit" %in% names(units)) fail("units need a unit column")
  if (!"type" %in% names(zones)) fail("zones need a type column")
  if (!nrow(units)) fail("units has no rows")
  un <- as.character(units$unit)
  if (any(is.na(un) | un == "")) fail("missing unit names in units")
  if (anyDuplicated(un)) {
    fail("duplicate unit names: ", idList(unique(un[duplicated(un)])),
         "; dissolve units by name first")
  }
  zt <- as.character(zones$type)
  if (any(is.na(zt))) fail("zones with a missing type")
  if (anyDuplicated(zt)) {
    fail("duplicate types in zones: ", idList(unique(zt[duplicated(zt)])),
         "; dissolve zones by type first (see buildInfluence())")
  }

  fw <- frameworkMethod(framework, variant, frameworks)
  if (!is.null(fire)) {
    isPreparedFire(fire, "unitMetrics")
    if (!identical(fw$metric, "percentDisturbed")) {
      fail("fire is for frameworks with the metric percentDisturbed, not ", framework)
    }
    checkFireContext(fire, list(framework = as.character(framework),
                                variant = as.character(variant)), "unitMetrics")
  }
  if (identical(fw$metric, "percentDisturbed")) {
    checkMetricGroups(types, zt, fail)
    vals <- percentDisturbed(zones, units, un, zt, types, fire, fail)
    return(data.table::data.table(
      run = as.character(run), scenario = as.character(scenario),
      replicate = as.integer(replicate), year = as.integer(year),
      framework = as.character(framework), variant = as.character(variant),
      herd = as.character(herd), unit = rep(un, each = 3L), type = NA_character_,
      metric = rep(c("humanDisturbedPct", "fireDisturbedPct", "totalDisturbedPct"),
                   length(un)),
      value = as.double(vals), units = "pct", tier = NA_character_,
      calibrated = NA))
  }

  area <- data.table::data.table(unit = character(0), type = character(0),
                                 km2 = numeric(0))
  if (nrow(zones) > 0L) {
    za <- terra::expanse(zones, unit = "m", transform = FALSE)
    ua <- terra::expanse(terra::aggregate(zones[, 0]), unit = "m", transform = FALSE)
    if (sum(za) - ua > 1e-6 * ua + 1e-3) {
      fail("zones of different types overlap (sum of type areas ", sum(za),
           " m2 > union ", ua, " m2); types must be disjoint, as from buildInfluence()")
    }
    u <- units[, "unit"]
    u$unit <- un
    z <- zones[, "type"]
    z$type <- zt
    p <- terra::intersect(z, u)
    if (nrow(p) > 0L) {
      area <- data.table::data.table(unit = p$unit, type = p$type,
                                     km2 = terra::expanse(p, unit = "m",
                                                          transform = FALSE) / 1e6)
      area <- area[area$km2 > 0]
      area <- area[, lapply(.SD, sum), by = c("unit", "type"), .SDcols = "km2"]
    }
  }

  rows <- lapply(un, function(nm) {
    a <- area[area$unit == nm]
    a <- a[order(match(a$type, zt))]
    data.table::data.table(unit = nm, type = c(NA_character_, a$type),
                           metric = c("totalDisturbanceKm2",
                                      rep("typeContributionKm2", nrow(a))),
                           value = c(sum(a$km2), a$km2))
  })
  out <- data.table::rbindlist(rows)
  out <- data.table::data.table(
    run = as.character(run), scenario = as.character(scenario),
    replicate = as.integer(replicate), year = as.integer(year),
    framework = as.character(framework), variant = as.character(variant),
    herd = as.character(herd), unit = out$unit, type = out$type,
    metric = out$metric, value = as.double(out$value), units = "km2",
    tier = NA_character_, calibrated = NA)
  out
}

#' Assign plan tiers to framework metrics
#'
#' Fills `tier` for the plan total rows (`variant` `"plan"`, `type` `NA`) that
#' are eligible (every other variant, a sensitivity variant included, keeps
#' `NA`; see [hypotheticalTier()]), from the thresholds of their framework, unit and metric: the
#' tier with `lower <= value < upper`, or `lower <= value <= upper` when its
#' `upperInclusive` is `TRUE`; the next tier's `lower` is then exclusive. This
#' encodes the plan's wording as data: the Bathurst Range Plan (2019, Tables 3
#' and 4) gives Desirable as "< L", Cautionary as "L - U" and High Risk as
#' "> U", so both L and U are Cautionary.
#'
#' A row is eligible only if the `frameworkUnits` registry marks its
#' (framework, unit set, metric) `tiered` (and, when `unitFilter` is set, names
#' its unit). Every other row gets `tier` `NA`, whatever ladders the thresholds
#' registry holds and whatever its value (an `NA` value is allowed there): a
#' ladder never makes a row eligible. An eligible row with no ladder stops the
#' call, naming the framework, unit set, unit and metric.
#'
#' The unit set of a row comes from `units`, a table (or `SpatVector`) with
#' columns `unitSet`, `unit` and `framework`, usually the reporting units. A
#' unit named in `units` must be unique within its framework. The call stops on
#' a plan total row whose framework/unit is not in `units`. With `units = NULL`
#' (the earlier behaviour) the unit set is not known: a row is eligible if
#' any unit set of its framework and metric is tiered.
#'
#' The thresholds of each eligible framework, unit and metric must form one
#' ladder: ordered by `tierOrder`, each tier's `lower` equals the previous
#' tier's `upper` (no gap or overlap), `lower < upper`, and the last `upper` is
#' `Inf`. Their `units` must match the rows' `units`. The call stops if an
#' eligible row has an `NA` or non-finite value, or a value below the lowest
#' tier. Thresholds of units not in `dt` are not checked.
#'
#' `calibrated` is set on every row: `TRUE` only for the `plan` variant of a
#' framework whose own row has `methodVerified` `TRUE`, in a `reference` run
#' (`role`). A forecast is never calibrated. `methodVerified` is not
#' inherited along the variant chain (an `NA` gives `FALSE`). The call stops
#' on a framework/variant pair not in the registry.
#'
#' @param dt A frameworkMetrics `data.frame`, usually from [unitMetrics()].
#' @param thresholds A thresholds registry (see [registry()]).
#' @param frameworks A frameworks registry.
#' @param frameworkUnits A frameworkUnits registry.
#' @param units `NULL`, or the reporting units (see above).
#' @param role `"forecast"` (the default, also for `NULL`) or `"reference"`:
#'   the role of the run the rows come from. Only a reference run can be
#'   `calibrated`.
#' @param unitSets A unitSets registry, or `NULL` (the default) for the shipped
#'   one. The one effective table is validated first, then used to check both
#'   `frameworkUnits` and the `unitSet` values of `units`.
#' @return A copy of `dt` as a `data.table` with `tier` and `calibrated`
#'   filled.
#' @export
assignTier <- function(dt, thresholds = registry("thresholds"),
                       frameworks = registry("frameworks"),
                       frameworkUnits = registry("frameworkUnits"),
                       units = NULL, role = "forecast",
                       unitSets = NULL) {
  fail <- function(...) stop("assignTier: ", ..., call. = FALSE)
  stopifnot(is.data.frame(dt))
  if (!identical(names(dt), metricsColumns)) {
    fail("dt columns must be, in order: ", paste(metricsColumns, collapse = ", "))
  }
  if (is.null(role)) role <- "forecast"
  if (length(role) != 1L || !is.character(role) || !role %in% c("forecast", "reference")) {
    fail("role must be forecast or reference, not ", paste(format(role), collapse = ", "))
  }
  unitSets <- effectiveUnitSets(unitSets)
  validateRegistry("thresholds", thresholds)
  validateRegistry("frameworks", frameworks)
  validateRegistry("frameworkUnits", frameworkUnits, unitSets = unitSets)
  if (!is.null(units)) {
    if (inherits(units, "SpatVector")) units <- terra::values(units)
    units <- data.table::as.data.table(units)
    if (!all(c("unitSet", "unit", "framework") %in% names(units))) {
      fail("units needs columns unitSet, unit and framework")
    }
    blank <- is.na(units$unitSet) | units$unitSet == ""
    if (any(blank)) {
      fail("units has a missing unitSet (units ", idList(units$unit[blank]), ")")
    }
    undefined <- setdiff(units$unitSet, unitSets$unitSet)
    if (length(undefined)) {
      fail("units names an undefined unit set (not in unitSets): ", idList(undefined))
    }
    dup <- duplicated(units[, c("framework", "unit")])
    if (any(dup)) {
      fail("unit values must be unique across a framework's unit sets: ",
           idList(unique(paste(units$framework[dup], units$unit[dup], sep = " / "))))
    }
  }
  out <- data.table::copy(data.table::as.data.table(dt))

  key <- paste(out$framework, out$variant, sep = " / ")
  fwKey <- paste(frameworks$framework, frameworks$variant, sep = " / ")
  m <- match(key, fwKey)
  if (anyNA(m)) {
    fail("framework/variant not in the frameworks registry: ", idList(unique(key[is.na(m)])))
  }
  cal <- frameworks$methodVerified[m]
  data.table::set(out, j = "calibrated",
                  value = !is.na(cal) & cal & out$variant == "plan" & role == "reference")

  tier <- rep(NA_character_, nrow(out))
  cand <- which(out$variant == "plan" & is.na(out$type))
  # Eligibility: frameworkUnits for the row's (framework, unit set, metric).
  setOf <- rep(NA_character_, nrow(out))
  eligible <- logical(nrow(out))
  if (length(cand)) {
    if (!is.null(units)) {
      # Joined on the two columns, never on a pasted key.
      um <- units[data.table::data.table(framework = out$framework[cand],
                                         unit = out$unit[cand]),
                  on = c("framework", "unit"), which = TRUE, mult = "first"]
      if (anyNA(um)) {
        fail("plan total rows with a framework / unit not in units: ",
             idList(unique(paste(out$framework[cand], out$unit[cand],
                                 sep = " / ")[is.na(um)])))
      }
      setOf[cand] <- units$unitSet[um]
    }
    isTiered <- function(i) {
      fu <- frameworkUnits[frameworkUnits$framework == out$framework[i] &
                             frameworkUnits$metric == out$metric[i] &
                             (is.na(setOf[i]) | frameworkUnits$unitSet == setOf[i]), ]
      if (!nrow(fu)) return(FALSE)
      filt <- strsplit(fu$unitFilter, "|", fixed = TRUE)
      any(fu$tiered & (is.na(fu$unitFilter) |
                         vapply(filt, function(f) out$unit[i] %in% f, logical(1))))
    }
    eligible[cand] <- vapply(cand, isTiered, logical(1))
  }
  plan <- which(eligible)
  if (length(plan)) {
    v <- out$value[plan]
    if (anyNA(v)) {
      fail("plan total rows with an NA value (units ", idList(unique(out$unit[plan][is.na(v)])), ")")
    }
    if (any(!is.finite(v))) {
      fail("plan total rows with a non-finite value (units ",
           idList(unique(out$unit[plan][!is.finite(v)])), ")")
    }
    fu <- paste(out$framework[plan], out$unit[plan], out$metric[plan], sep = " / ")
    thKey <- paste(thresholds$framework, thresholds$unit, thresholds$metric,
                   sep = " / ")
    missing <- setdiff(fu, thKey)
    if (length(missing)) {
      shown <- vapply(missing, function(k) {
        i <- plan[fu == k][1]
        if (is.na(setOf[i])) k else
          paste0(out$framework[i], " / ", out$unit[i], " (unit set ", setOf[i],
                 ") / ", out$metric[i])
      }, "")
      fail("no thresholds for framework / unit / metric: ", idList(shown),
           "; add them to the thresholds registry, or mark the metric untiered in frameworkUnits")
    }
    for (k in unique(fu)) {
      th <- checkLadder(thresholds[thKey == k], k, fail)
      rows <- plan[fu == k]
      bad <- setdiff(unique(out$units[rows]), th$units)
      if (length(bad) || data.table::uniqueN(th$units) != 1L) {
        fail("threshold units (", idList(unique(th$units)), ") do not match metric units (",
             idList(unique(out$units[rows])), ") for ", k)
      }
      tier[rows] <- ladderTier(out$value[rows], th, k, fail)
    }
  }
  data.table::set(out, j = "tier", value = tier)
  out
}

#' The tier a variant row would have on its plan's ladder
#'
#' Variant rows are never tiered: [assignTier()] tiers only the `plan` variant.
#' For a sensitivity variant (such as `zoiHalf` or `zoiDouble`) it is still
#' useful to show where its value falls on the plan's thresholds. This gives,
#' for each row of a variant whose [variantChain()] reaches `plan`, the tier
#' [assignTier()] would give the same row under variant `plan`: the same
#' eligibility (`frameworkUnits`, `units`), ladder and boundaries. It is
#' hypothetical: the variant is not the plan's method, so the tier is not a
#' plan tier and is never written to `tier`.
#'
#' `NA` for the `plan` rows themselves (their tier is in `tier`), for rows of a
#' variant outside the plan's chain, and for rows that are not eligible
#' (contribution rows and untiered metrics or units).
#'
#' @inheritParams assignTier
#' @return A character vector, one tier name or `NA` per row of `dt`.
#' @export
hypotheticalTier <- function(dt, thresholds = registry("thresholds"),
                             frameworks = registry("frameworks"),
                             frameworkUnits = registry("frameworkUnits"),
                             units = NULL, unitSets = NULL) {
  stopifnot(is.data.frame(dt))
  if (!identical(names(dt), metricsColumns)) {
    stop("hypotheticalTier: dt columns must be, in order: ",
         paste(metricsColumns, collapse = ", "), call. = FALSE)
  }
  out <- rep(NA_character_, nrow(dt))
  if (!nrow(dt)) return(out)
  validateRegistry("frameworks", frameworks)
  # Joined on the two key columns, never on a pasted key.
  key <- data.table::data.table(framework = as.character(dt$framework),
                                variant = as.character(dt$variant))
  pairs <- unique(key)
  pairs <- pairs[pairs$variant != "plan"]
  underPlan <- vapply(seq_len(nrow(pairs)), function(i) {
    "plan" %in% variantChain(pairs$framework[i], pairs$variant[i], frameworks)
  }, logical(1))
  pairs <- pairs[underPlan]
  rows <- which(!is.na(pairs[key, on = c("framework", "variant"), which = TRUE,
                             mult = "first"]))
  if (!length(rows)) return(out)
  asPlan <- data.table::copy(data.table::as.data.table(dt)[rows])
  data.table::set(asPlan, j = "variant", value = "plan")
  out[rows] <- assignTier(asPlan, thresholds = thresholds, frameworks = frameworks,
                          frameworkUnits = frameworkUnits, units = units,
                          unitSets = unitSets)$tier
  out
}

#' GNWT's own CLDF disturbance per Range Assessment Area
#'
#' The reference for checking our Bathurst CLDF numbers against GNWT's:
#' the union of the total-disturbance polygons of GNWT layer 117 (footprint
#' with its zone of influence, `cldfTotal`), clipped to each Range
#' Assessment Area of layer 114 (`cldfRAA`), in km², with GNWT's own tier
#' for each area.
#'
#' Layer 117 may overlap itself, so it is dissolved to a single union first:
#' overlapping polygons count once. The union is clipped to each area with
#' [terra::intersect()] and measured as planar area (`expanse(transform =
#' FALSE)`) in `ESRI:102002`, exactly as [unitMetrics()] clips and measures
#' zones, so the clipping convention cancels out when the two are compared.
#' Invalid polygons in either layer are repaired with [terra::makeValid()],
#' as in [buildInfluence()], with a message.
#'
#' `referenceTier` is the area's `tierField` value mapped onto the tier names
#' of `framework` in the thresholds registry, ignoring case and extra
#' whitespace, non-breaking spaces included (so `"HIGH  RISK"` gives `"High Risk"`). The call stops on a
#' value that matches no tier, or a missing one, naming it and the area.
#'
#' @param total117 A polygon `SpatVector` in `ESRI:102002`: GNWT layer 117
#'   (`cldfTotal`). It may have 0 rows.
#' @param raa114 A polygon `SpatVector` in `ESRI:102002`: GNWT layer 114
#'   (`cldfRAA`), one row per area with unique, non-missing names.
#' @param unitField The column of `raa114` with the area names.
#' @param tierField The column of `raa114` with GNWT's tier.
#' @param thresholds A thresholds registry (see [registry()]); its `tier`
#'   column gives the allowed tier names.
#' @param framework The framework whose tier names are used.
#' @return A `data.table` with one row per area of `raa114`, in its row
#'   order: `unit` (character), `referenceKm2` (double; 0 where layer 117
#'   has no area), `referenceTier` (character).
#' @export
cldfReferenceMetrics <- function(total117, raa114, unitField = "RAA",
                                 tierField = "CEMF_STAT",
                                 thresholds = registry("thresholds"),
                                 framework = "bathurstCLDF") {
  caller <- "cldfReferenceMetrics"
  fail <- function(...) stop(caller, ": ", ..., call. = FALSE)
  for (nm in c("total117", "raa114")) {
    v <- get(nm)
    if (!inherits(v, "SpatVector")) fail(nm, " must be a SpatVector")
    if (!terra::same.crs(v, featureCRS)) {
      fail(nm, " are not in ", featureCRS, "; project them first")
    }
    if (nrow(v) > 0L && terra::geomtype(v) != "polygons") fail(nm, " must be polygons")
  }
  for (f in c(unitField, tierField)) {
    if (!f %in% names(raa114)) fail("raa114 needs a ", f, " column")
  }
  if (!nrow(raa114)) fail("raa114 has no rows")
  un <- as.character(raa114[[unitField, drop = TRUE]])
  if (any(is.na(un) | un == "")) fail("missing unit names in raa114 (", unitField, ")")
  if (anyDuplicated(un)) {
    fail("duplicate unit names: ", idList(unique(un[duplicated(un)])),
         "; dissolve raa114 by ", unitField, " first")
  }

  # GNWT's tier, mapped onto the registry's tier names.
  validateRegistry("thresholds", thresholds)
  allowed <- unique(thresholds$tier[thresholds$framework == framework &
                                      thresholds$metric == "totalDisturbanceKm2"])
  if (!length(allowed)) fail("no thresholds for framework ", framework)
  # Non-breaking spaces (U+00A0) count as spaces; [[:space:]] misses them.
  norm <- function(x) {
    x <- gsub("[[:space:]\u00a0]+", " ", enc2utf8(x), perl = TRUE)
    tolower(trimws(x))
  }
  stat <- as.character(raa114[[tierField, drop = TRUE]])
  if (anyNA(stat)) {
    fail("missing ", tierField, " for units: ", idList(un[is.na(stat)]))
  }
  m <- match(norm(stat), norm(allowed))
  if (anyNA(m)) {
    fail(tierField, " values that match no tier of ", framework, " (",
         idList(allowed), "): ",
         paste0('"', stat[is.na(m)], '" (', un[is.na(m)], ")", collapse = ", "))
  }

  km2 <- stats::setNames(rep(0, length(un)), un)
  if (nrow(total117) > 0L) {
    t <- total117[, 0]
    t$featureID <- paste0("row ", seq_len(nrow(t)))
    t <- repairGeoms(t, "polygons", rep(NA_real_, nrow(t)), 1L, fail, caller)$g
    u <- raa114[, 0]
    u$featureID <- un
    u <- repairGeoms(u, "polygons", rep(NA_real_, nrow(u)), 1L, fail, caller)$g
    if (!setequal(u$featureID, un)) {
      fail("raa114 polygons lost in repair: ", idList(setdiff(un, u$featureID)))
    }
    u$unit <- u$featureID
    u <- u[, "unit"]
    if (nrow(t) > 0L) {
      z <- terra::aggregate(t[, 0])
      # Rows of empty geometry only aggregate to nothing: no area.
      p <- if (nrow(z) > 0L) {
        z$type <- "total117"
        terra::intersect(z, u)
      }
      if (!is.null(p) && nrow(p) > 0L) {
        a <- terra::expanse(p, unit = "m", transform = FALSE) / 1e6
        s <- tapply(a, p$unit, sum)
        km2[names(s)] <- as.double(s)
      }
    }
  }
  data.table::data.table(unit = un, referenceKm2 = unname(km2),
                         referenceTier = allowed[m])
}

# Percent of each unit covered by the human zones, the fire zones and all
# zones: a numeric vector, three values per unit (in the order of `un`). With
# `fire` (from prepareFire()) the fire is read from its tiles.
percentDisturbed <- function(zones, units, un, zt, types, fire = NULL, fail = stop) {
  u <- units[, "unit"]
  u$unit <- un
  uArea <- terra::expanse(u, unit = "m", transform = FALSE)
  natural <- types$metricGroup[match(zt, types$type)] %in% "fire"
  dissolved <- function(sel) if (any(sel)) terra::aggregate(zones[sel, 0]) else zones[0, 0]
  human <- dissolved(!natural)
  h <- areaInUnits(human, u)
  if (is.null(fire)) {
    m2 <- list(h, areaInUnits(dissolved(natural), u),
               areaInUnits(dissolved(rep(TRUE, length(zt))), u))
  } else {
    given <- data.frame(type = zt[natural], shape = shapeDigests(zones[natural, 0]))
    if (!setequal(paste(given$type, given$shape), paste(fire$zones$type, fire$zones$shape))) {
      fail("the fire of the zones is not the prepared fire; build the zones with the same ",
           "fire (see prepareFire())")
    }
    tiles <- terra::unwrap(fire$tiles)
    k <- match(shapeDigests(u), fire$unitAreas$shape)
    f <- if (anyNA(k)) areaInUnits(tiles, u) else fire$unitAreas$m2[k]
    both <- if (nrow(human) && nrow(tiles)) intersectPolygons(human, tiles) else human[0]
    m2 <- list(h, f, h + f - areaInUnits(both, u))
  }
  # Rows ordered unit by unit: human, fire, total.
  as.vector(do.call(rbind, lapply(m2, function(v) v / uArea * 100)))
}

# m2 of `z` (polygons whose rows do not overlap) in each row of `u`.
areaInUnits <- function(z, u) {
  out <- rep(0, nrow(u))
  if (!nrow(z)) return(out)
  u <- u[, 0]
  u$row <- seq_len(nrow(u))
  p <- intersectPolygons(z[, 0], u)
  if (nrow(p) > 0L) {
    s <- tapply(terra::expanse(p, unit = "m", transform = FALSE), p$row, sum)
    out[as.integer(names(s))] <- as.double(s)
  }
  out
}

# terra::intersect() without its warning when nothing overlaps: polygons that
# are apart or only touch have no area in common.
intersectPolygons <- function(a, b) {
  withCallingHandlers(terra::intersect(a, b), warning = function(w) {
    if (grepl("no intersection", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  })
}

#' ECCC's own percent disturbed per reporting unit
#'
#' The reference for checking our ECCC boreal numbers against ECCC's: the
#' percentages GNWT's NT1 region layer (layer 97, `ecccNT1Regions`) carries
#' per region, as a table shaped like the framework's metrics.
#'
#' @param units A `SpatVector` (or `data.frame`) with one row per unit, unique
#'   non-missing names in `unitField`, and the numeric fields `BHDpct` (human
#'   disturbance), `FFPpct` (fire) and `TDISTpct` (total).
#' @param unitField The column with the unit names.
#' @return A `data.table` with `unit`, `humanDisturbedPct`,
#'   `fireDisturbedPct` and `totalDisturbedPct`, in the row order of `units`.
#' @export
ecccReferenceMetrics <- function(units, unitField = "REGION") {
  fail <- function(...) stop("ecccReferenceMetrics: ", ..., call. = FALSE)
  d <- if (inherits(units, "SpatVector")) terra::values(units) else units
  need <- c(unitField, "BHDpct", "FFPpct", "TDISTpct")
  miss <- setdiff(need, names(d))
  if (length(miss)) fail("units need the fields: ", paste(miss, collapse = ", "))
  if (!nrow(d)) fail("units has no rows")
  un <- as.character(d[[unitField]])
  if (any(is.na(un) | un == "")) fail("missing unit names in ", unitField)
  if (anyDuplicated(un)) {
    fail("duplicate unit names: ", idList(unique(un[duplicated(un)])))
  }
  num <- function(f) {
    x <- d[[f]]
    if (!is.numeric(x)) fail(f, " must be numeric")
    as.double(x)
  }
  data.table::data.table(unit = un, humanDisturbedPct = num("BHDpct"),
                         fireDisturbedPct = num("FFPpct"),
                         totalDisturbedPct = num("TDISTpct"))
}
