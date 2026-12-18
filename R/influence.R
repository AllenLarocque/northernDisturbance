#' Features on the landscape in a year
#'
#' A presence filter: keeps the features that are `present` in `year` by the
#' rule of [statusAt()] (`yearOn` `NA` or not after `year`, no observed
#' `yearOff` at or before it, and no `removed` transition at or before it),
#' with their geometry and transitions. Status is not looked at: that is the
#' framework's `countsStatus` rule, applied by [buildInfluence()] to the
#' status from [statusAt()]. [buildInfluence()] takes the whole object, so it
#' needs no prefilter.
#'
#' @param x A `disturbanceFeatures` object.
#' @param year A single whole year from 1 to 9999.
#' @return `x` with the features present in `year`.
#' @export
featuresAtYear <- function(x, year) {
  x <- upgradeFeatures(x)
  year <- checkYear(year, "featuresAtYear")
  queryFeatures(x, featureID = x$attr$featureID[presenceAt(x$attr, x$transitions, year)])
}

#' Zones of influence by type, with precedence
#'
#' Builds the disturbance zones of one framework variant: each counting
#' feature's footprint buffered by its zone of influence, dissolved by type,
#' with overlaps between types given to the type of highest precedence. The
#' zones of different types are disjoint, so their areas sum to the area of
#' the union of all zones.
#'
#' Steps:
#' 1. Status: [statusAt()] gives each feature's presence, status and type in
#'    `year`; fire features (`metricGroup` `fire` in `types`) are evaluated
#'    at the fire year `F` (`fireYear` if set, else `year`). Features not
#'    present drop out, and the effective type replaces the baseline type in
#'    every later step.
#' 2. Rules: [variantZoiRules()] for `framework`/`variant` and `seed`
#'    ([resolveZoiRules()], one [sampleZoi()] draw, then every width times the
#'    variant's `zoiScale`). Every type in `x` needs a rule; the call
#'    stops otherwise, naming the types (features are never dropped silently).
#'    Features whose status is not in their rule's `countsStatus` are
#'    dropped: they contribute nothing. A rule whose `countsStatus` is `none`
#'    says the type never counts in the variant: its features are dropped
#'    whatever their status, width or override, with a message giving the
#'    number per type, and the rule needs no priority. A child variant inherits
#'    `none` unless it lists its own row (see [resolveZoiRules()]).
#' 3. Zone width per feature: the override `zoiM` if the feature's override
#'    row applies and its `zoiM` is not `NA`; otherwise the rule's
#'    `zoiUsedM`; `NA` counts as 0. A width of 0 gives the footprint only;
#'    there is no default buffer. Overrides follow the variant chain as rules
#'    do: a row applies when its `framework` is `framework` and its `variant`
#'    is in [variantChain()] of `variant`; per feature, the row of the most
#'    specific variant wins as a whole (an `NA` in it falls back to the rule,
#'    not to a parent variant's override). An override applies only while the
#'    feature's effective type is its baseline type: after a type transition
#'    the new type's rule applies (with a message counting such overrides).
#'    The child rule wins: an override inherited from a variant above the one
#'    whose zoiRules row applies to the type is dropped, with a message
#'    counting them by type. So a variant that lists no rule of its own for a
#'    type (a pure scaling variant) keeps the plan's overrides, and one that
#'    lists its own row replaces them for that type. The chosen width (override
#'    or rule) is then multiplied by the variant's `zoiScale` (the rule's
#'    already is), before the footprint half-width is added: a 3000 m override
#'    under a `zoiScale` of 0.5 buffers a line by 1500 m plus its half-width.
#' 4. Footprint: a polygon as it is (invalid geometries, such as a
#'    self-intersecting "bowtie", are first repaired with
#'    [terra::makeValid()], which keeps the polygon parts, with a message
#'    naming the repaired features. An invalid polygon of zero area
#'    collapses to a line or point: if its zone width is above 0, that line
#'    or point is buffered by the zone width (the footprint adds no area, the
#'    zone counts); if the width is 0 or `NA`, or nothing is left, it is
#'    dropped, contributing no area. Both cases give a message naming the
#'    features. Any other failed repair stops); a line buffered by `widthM / 2`, or by
#'    the type's `defaultWidthM / 2` when `widthM` is `NA`; a point buffered
#'    by `defaultWidthM / 2`. A line or point with no positive width stops.
#'    Lines and points are buffered once, by footprint half-width plus zone
#'    width, which equals buffering the footprint by the zone (round caps and
#'    joins).
#' 5. Zones are dissolved by type, then taken in ascending priority: each
#'    type keeps its zone minus the zones of all types before it.
#'
#' Priority is per type: the rule's `priority`. An override `priority` of
#' `NA` means "use the rule". A non-`NA` override priority that differs from
#' its type's rule stops the call, since the type-level precedence cannot
#' honour a per-feature priority. A type with a zone (any counting feature
#' with a width above 0) but no rule priority stops, as in the adapters'
#' priority check. Types without a zone and without a priority go after all
#' ranked types. Ties (equal priority, as in several types ranked by analogy)
#' are broken by type name (C-locale order), so the result is reproducible.
#'
#' A type whose zone lies wholly inside zones of higher precedence has no
#' area left and no row: a missing type contributes 0.
#'
#' The method fields (`fireTreatment`, `bufferRule`, `mergeRule`) are those of
#' [frameworkMethod()], inherited along the variant chain. Fire is the types
#' whose `metricGroup` in `types` is `fire` (not their `class`). A counting
#' type absent from `types` stops the call. Percent-disturbed frameworks (ECCC
#' boreal) change three steps:
#' * `fireTreatment` `merged:<N>`: only fire features with `yearOn` in
#'   `F - N + 1 ... F` count, where `F` is `fireYear` if set, else `year` (N
#'   years inclusive: with N 40 and `F` 2019, 1980 is in and 1979 is out). A
#'   fire feature with no `yearOn` stops the call, since it cannot be placed
#'   in the window. `sources` is then required when `x` has fire or
#'   `selectedSources` is given: [checkFireInputs()] runs before any
#'   subsetting. An explicit (or inherited) `separate` drops fire features
#'   before the rules are matched, with a message. A treatment left `NA` by the
#'   variant and all its ancestors applies no window and keeps fire (see
#'   [parseFireTreatment()]).
#' * `bufferRule` `uniform:<M>`: lines and points are buffered from their
#'   centreline by the zone width alone, with no footprint width, so `widthM`
#'   and `defaultWidthM` are not needed. The zoiRules of the counting types
#'   must be fixed widths: a ranged rule (`zoiMaxM` other than `zoiM`) stops
#'   the call, even where a feature override gives the expected distance. The
#'   effective zone width (rule or
#'   override, scaled) of every counting human feature must equal M times the
#'   variant's `zoiScale` (1000 m for `uniform:500` under a scale of 2), and of
#'   every fire feature 0, or the call stops.
#' * `mergeRule` `unionFire`: precedence is applied among fire types and among
#'   the other types separately, so fire zones keep their full area and may
#'   overlap human zones; [unitMetrics()] takes the union.
#'
#' Buffers are planar in `ESRI:102002` and approximate each quarter circle
#' with `quadsegs` segments. The default of 30 keeps the area of a round
#' buffer within about 0.05% of the true circle (10, terra's default, is
#' about 0.4% low). GNWT's reference zones were made in ArcGIS, which stores
#' true curves, so a higher `quadsegs` is closer to them.
#'
#' @param x A `disturbanceFeatures` object, whole: not filtered by year or
#'   status (presence and status are derived here with [statusAt()], and
#'   [checkFireInputs()] needs every fire feature). It is not validated again:
#'   validate it once, at load and after each merge ([validateFeatures()]).
#'   Every geometry set must be in `ESRI:102002`.
#' @param rules A zoiRules registry (see [registry()]).
#' @param overrides A feature override table, or `NULL`. Rows for other
#'   frameworks, for variants outside the variant chain, or for features not
#'   in `x` are ignored. The caller checks the table with
#'   [validateOverrides()] against the features; here only the rows that
#'   apply are checked.
#' @param framework,variant The framework variant to build.
#' @param seed A single integer seed for [sampleZoi()].
#' @param types A disturbanceTypes registry, for `defaultWidthM`,
#'   `metricGroup` and the status rules of [statusAt()].
#' @param frameworks A frameworks registry, for the variant chain.
#' @param quadsegs Segments per quarter circle in [terra::buffer()], a whole
#'   number >= 1.
#' @param year The reporting year, a single whole year from 1 to 9999
#'   (required): status and presence are derived for it.
#' @param fireYear The year fire is evaluated at, or `NA` (the default) for
#'   `year`: fire presence and status are read at it, and the window is
#'   `[fireYear - N + 1, fireYear]` for `merged:<N>`.
#' @param sources The effective sources registry. [checkFireInputs()] runs
#'   first, before any status or year subsetting, and stops on fire the
#'   selected sources do not cover. Required under `merged:<N>` when `x` has
#'   fire or `selectedSources` is given; otherwise `NULL` is fine. When given,
#'   [checkInventories()] runs before it: only the inventories and origins the
#'   framework counts are used, and an observed feature from an unknown source,
#'   or two alternative inventories, stop the call. The fire sources checked are
#'   `selectedSources`, else those of `x` before this filtering. With `NULL`,
#'   features that carry a `source` stop the call (their inventory is unknown, so
#'   alternatives could be summed); features with no source need no registry.
#' @param selectedSources The source keys the run selected (see
#'   [checkFireInputs()]); `NULL` takes the sources of the features in `x`.
#' @param allowProvisionalFire Passed to [checkFireInputs()]; set it only on
#'   the project lead's approval.
#' @param fire `NULL`, or the fire of this framework variant and fire year from
#'   [prepareFire()]: its zones are used as they are, and only the other
#'   features are buffered and dissolved. The zones cover the same ground; the
#'   shape of a fire type is then made of tiles (see [prepareFire()]). The call
#'   stops if the framework variant, fire year or window is not the one the
#'   fire was prepared for, or if the fires that count here (IDs, types,
#'   widths, priorities, exact shapes) are not those that were prepared.
#' @return A polygon `SpatVector` in `ESRI:102002`, one row per type with
#'   area left, ordered by precedence, with columns `type`, `priority` (the
#'   rule's), `zoiUsedM` (the rule's sampled width, even where per-feature
#'   overrides differ) and `area_m2` (planar area). With no counting features
#'   it has 0 rows and the same columns. `zoiUsedM` is scaled by the variant's
#'   `zoiScale`.
#' @export
buildInfluence <- function(x, rules = registry("zoiRules"), overrides = NULL,
                           framework, variant, seed = 1L,
                           types = registry("disturbanceTypes"),
                           frameworks = registry("frameworks"), quadsegs = 30L,
                           year = NULL, fireYear = NA, sources = NULL,
                           selectedSources = NULL, allowProvisionalFire = FALSE,
                           fire = NULL) {
  s <- countedFeatures(x, rules, overrides, framework, variant, seed, types, frameworks,
                       quadsegs, year, fireYear, sources, selectedSources,
                       allowProvisionalFire)
  if (is.null(fire)) return(dissolveCounted(s))
  checkPreparedFire(fire, s)
  human <- dissolveCounted(s, !s$isFire)
  if (!nrow(fire$zones)) return(human)
  out <- fireRows(terra::unwrap(fire$tiles))
  # Priority and width are this variant's own.
  m <- match(out$type, s$rules$type)
  out$priority <- as.double(s$rules$priority[m])
  out$zoiUsedM <- as.double(s$rules$zoiUsedM[m])
  out$area_m2 <- terra::expanse(out, unit = "m", transform = FALSE)
  if (nrow(human)) out <- rbind(human, out)
  out[order(is.na(out$priority), out$priority, out$type, method = "radix")]
}

# The features that count for a framework variant in a year: every check and
# rule of buildInfluence() up to the geometry. Returns a list: x (the features
# of the counted inventories), a (the attributes of the counting features, with
# their effective type; 0 rows if none), and per row of a: set (its geometry
# set), dist (its buffer distance) and isFire; rules (the sampled rules),
# unionFire (TRUE if fire takes precedence apart from the rest), quadsegs, and
# context (what the fire depends on: framework, variant, fire year, window).
countedFeatures <- function(x, rules, overrides, framework, variant, seed, types, frameworks,
                            quadsegs, year, fireYear, sources, selectedSources,
                            allowProvisionalFire) {
  x <- upgradeFeatures(x)
  fail <- function(...) stop("buildInfluence: ", ..., call. = FALSE)
  if (!is.numeric(quadsegs) || length(quadsegs) != 1L || is.na(quadsegs) ||
      quadsegs < 1 || quadsegs != round(quadsegs)) {
    fail("quadsegs must be a single whole number >= 1")
  }
  for (set in geomSets) {
    if (!terra::same.crs(x[[set]], featureCRS)) {
      fail(set, " are not in ", featureCRS, "; project them first")
    }
  }
  # x is not validated again here (validate once: at load and after merges).
  if (is.null(year)) {
    fail("year (the report year) is needed: status and presence are derived for a ",
         "year (see statusAt())")
  }
  year <- checkYear(year, "buildInfluence")
  if (!(length(fireYear) == 1L && is.na(fireYear))) {
    fireYear <- checkYear(fireYear, "buildInfluence", "fireYear")
  }
  fw <- frameworkMethod(framework, variant, frameworks)
  ft <- tryCatch(parseFireTreatment(fw$fireTreatment), error = function(e) {
    fail("framework ", framework, " variant ", variant, ": ", conditionMessage(e))
  })
  if (!all(c("type", "metricGroup", "defaultWidthM", "inUse") %in% names(types))) {
    fail("types needs columns type, metricGroup, defaultWidthM and inUse (a disturbanceTypes ",
         "registry)")
  }
  if (!is.data.frame(types)) fail("types must be a disturbanceTypes registry")
  # The registry rules of the transitions run here too, whatever validation
  # the caller did: fire membership is fixed by the baseline type (fire checks
  # and the fire year depend on it), and an active transition on a type not in
  # use would read inactive without a word.
  checkTransitionTypes(x$transitions, x$attr, types, function(rule, ids = character(0)) {
    fail("transitions: ", rule, if (length(ids)) paste0(" (featureIDs ", idList(ids), ")"))
  })
  # The fire year: the window ends at fireYear when set, else at year.
  fireEnd <- if (length(fireYear) == 1L && is.na(fireYear)) year else fireYear
  # Before any status or year subsetting. A fire window needs the registry
  # that says what the selected sources cover: fire features, or a source
  # selection, without it would give a plausible but unchecked fire area.
  if (identical(ft$treatment, "merged") && is.null(sources) &&
      (any(types$metricGroup[match(x$attr$type, types$type)] %in% "fire") ||
       !is.null(selectedSources))) {
    fail("sources (the effective sources registry) is needed for fireTreatment ",
         fw$fireTreatment, " when the features include fire or sources are selected; ",
         "it says what the selected fire sources cover")
  }
  if (is.null(sources) && any(!is.na(x$attr$source))) {
    # Without the registry the inventory of a feature is unknown, so which
    # alternative counts cannot be told, and two alternatives would be summed.
    fail("sources (the effective sources registry) is needed when features carry a ",
         "source (", idList(unique(x$attr$source[!is.na(x$attr$source)])),
         "): it says which inventory each belongs to, so that alternatives are not counted together")
  }
  if (!is.null(sources)) {
    # The fire sources the run selects: as given, else those of the input
    # features, taken before inventory filtering so a source the framework
    # does not count is still checked for coverage.
    if (is.null(selectedSources)) {
      selectedSources <- unique(x$attr$source[!is.na(x$attr$source)])
    }
    # Counted inventories and origins first: features a framework does not
    # count must not feed the area, and alternatives are refused.
    x <- checkInventories(x, framework, variant, frameworks = frameworks,
                          sources = sources)
    checkFireInputs(x, year = year, fireYear = fireYear, sources = sources,
                    selectedSources = selectedSources, types = types,
                    fireTreatment = fw$fireTreatment,
                    allowProvisionalFire = allowProvisionalFire)
  }
  # Sampled once per seed on the unscaled range, then scaled by the variant's
  # zoiScale (see variantZoiRules()).
  r <- variantZoiRules(framework, variant, seed, rules, frameworks)
  zoiScale <- r$zoiScale[1L]
  if (!nrow(r)) zoiScale <- fw$zoiScale
  groupOf <- function(type) types$metricGroup[match(type, types$type)]
  # A type closed by definition (inUse FALSE) reads inactive or recovered, so a
  # rule that counts neither can never count it (`none` says so on purpose). Checked on every rule of the
  # variant, before any feature is looked at, so a forecast stops at its first
  # call and not in the year a feature first takes that type.
  closedTypes <- types$type[!types$inUse %in% TRUE]
  never <- r$type %in% closedTypes & !is.na(r$countsStatus) & !neverCounts(r$countsStatus) &
    vapply(strsplit(r$countsStatus, "|", fixed = TRUE),
           function(v) !any(c("inactive", "recovered") %in% v), logical(1))
  if (any(never)) {
    fail("zoiRules for types not in use by definition (inUse FALSE) count neither inactive ",
         "nor recovered, so they can never count: ", idList(r$type[never]), " (framework ",
         framework, ", variant ", variant, ", rules from variant ",
         idList(unique(r$variant[never])), "); add inactive or recovered to countsStatus")
  }

  # Status in the year: fire features at the fire year, the others at year.
  # One statusAt() call per year, never a per-feature loop.
  a <- data.table::copy(x$attr)
  st <- statusAt(x, year, types)
  baseType <- a$type
  baseFire <- groupOf(baseType) %in% "fire"
  if (any(baseFire) && fireEnd != year) {
    sf <- statusAt(x, fireEnd, types)
    for (col in c("present", "status", "type")) {
      v <- st[[col]]
      v[baseFire] <- sf[[col]][baseFire]
      data.table::set(st, j = col, value = v)
    }
  }
  data.table::set(a, j = "status", value = st$status)
  data.table::set(a, j = "type", value = st$type)
  a <- a[st$present]
  baseType <- baseType[st$present]

  # Explicit separate: fire is not part of this variant's method; drop it first.
  # An unresolved (NA) treatment applies no window and keeps fire.
  if (identical(ft$treatment, "separate")) {
    isFire <- groupOf(a$type) %in% "fire"
    if (any(isFire)) {
      message("buildInfluence: ", sum(isFire), " fire features dropped: fireTreatment ",
              "is separate for ", framework, " / ", variant, " (featureIDs ",
              idList(a$featureID[isFire]), ")")
      a <- a[!isFire]
      baseType <- baseType[!isFire]
    }
  }

  noRule <- setdiff(a$type, r$type)
  if (length(noRule)) {
    fail("no zoiRules row for types: ", idList(noRule), " (framework ", framework,
         ", variant ", variant, "); add rules, or remove these features first")
  }
  ri <- match(a$type, r$type)
  noStatus <- unique(a$type[is.na(r$countsStatus[ri])])
  if (length(noStatus)) {
    fail("zoiRules rows with no countsStatus for types: ", idList(noStatus))
  }
  # Types that never count: said in a message, never dropped silently.
  uncounted <- neverCounts(r$countsStatus[ri])
  if (any(uncounted)) {
    n <- table(a$type[uncounted])
    message("buildInfluence: ", sum(uncounted), " features not counted by ", framework,
            " / ", variant, " (zoiRules countsStatus none), by type: ",
            paste0(names(n), " (", n, ")", collapse = ", "))
    a <- a[!uncounted]
    baseType <- baseType[!uncounted]
  }
  # countsStatus as a join on (type, status), not a per-feature loop.
  cs <- strsplit(r$countsStatus, "|", fixed = TRUE)

  pairs <- paste(rep(r$type, lengths(cs)), unlist(cs), sep = "\r")
  counts <- paste(a$type, a$status, sep = "\r") %in% pairs
  a <- a[counts]
  baseType <- baseType[counts]
  checkMetricGroups(types, a$type, fail)
  window <- ft$windowYears
  if (!is.na(window)) {
    if (is.null(fireEnd) || length(fireEnd) != 1L || !is.numeric(fireEnd) || is.na(fireEnd) ||
        fireEnd != round(fireEnd)) {
      fail("year or fireYear (a single whole year) is needed for fireTreatment ",
           fw$fireTreatment)
    }
    natural <- groupOf(a$type) %in% "fire"
    noYear <- natural & is.na(a$yearOn)
    if (any(noYear)) {
      fail("fire features with no yearOn cannot be placed in the ",
           window, "-year window (featureIDs ", idList(a$featureID[noYear]), ")")
    }
    inWindow <- !natural | (a$yearOn > fireEnd - window & a$yearOn <= fireEnd)
    a <- a[inWindow]
    baseType <- baseType[inWindow]
  }
  counted <- function(set = character(0), dist = numeric(0)) {
    list(x = x, a = a, set = set, dist = dist, isFire = groupOf(a$type) %in% "fire",
         rules = r, unionFire = identical(fw$mergeRule, "unionFire"), quadsegs = quadsegs,
         context = list(framework = as.character(framework), variant = as.character(variant),
                        fireYear = as.integer(fireEnd), windowYears = ft$windowYears))
  }
  if (!nrow(a)) return(counted())
  ri <- match(a$type, r$type)

  uniform <- isTRUE(grepl("^uniform:", fw$bufferRule))
  if (uniform) {
    # Fixed widths only: checked on the rules, before any override can stand in
    # for the draw. Any range (zoiMaxM other than zoiM) stops, with no tolerance.
    rng <- !is.na(r$zoiMaxM[ri]) & r$zoiMaxM[ri] != r$zoiM[ri]
    if (any(rng)) {
      fail("bufferRule ", fw$bufferRule, " needs fixed zone widths, but the zoiRules of types ",
           idList(unique(a$type[rng])), " (framework ", framework, ", variant ", variant,
           ") are ranged (zoiMaxM differs from zoiM); give them zoiMaxM empty or equal to zoiM")
    }
  }

  # Overrides for exactly this framework and variant, for features in x.
  chain <- variantChain(framework, variant, frameworks)
  ovr <- matchOverrides(overrides, x, a$featureID, framework, chain, fail)
  # The child rule wins: an override inherited from a variant above the one
  # whose zoiRules row applies to the feature's type is dropped.
  inherited <- !is.na(ovr$variant) &
    match(ovr$variant, chain) > match(r$variant[ri], chain) &
    (!is.na(ovr$zoiM) | !is.na(ovr$priority))
  if (any(inherited)) {
    n <- table(a$type[inherited])
    message("buildInfluence: ", sum(inherited), " inherited feature override(s) dropped: ",
            "a variant below the override's in the chain of ", variant, " has its own ",
            "zoiRules row for their type, so the child rule wins, by type: ", paste0(names(n), " (", n, ")", collapse = ", "),
            " (featureIDs ", idList(a$featureID[inherited]), ")")
    ovr$zoiM[inherited] <- NA_real_
    ovr$priority[inherited] <- NA_real_
  }
  # A feature override is for the feature as loaded: after a type transition
  # the new type's rule applies.
  moved <- (!is.na(ovr$zoiM) | !is.na(ovr$priority)) & a$type != baseType
  if (any(moved)) {
    message("buildInfluence: ", sum(moved), " feature override(s) not applied: the ",
            "feature's type changed by a transition, so its new type's rule applies ",
            "(featureIDs ", idList(a$featureID[moved]), ")")
    ovr$zoiM[moved] <- NA_real_
    ovr$priority[moved] <- NA_real_
  }
  # The rule's width is already scaled; an override is scaled here, after it
  # is chosen and before the footprint half-width is added.
  zoi <- ifelse(is.na(ovr$zoiM), r$zoiUsedM[ri], ovr$zoiM * zoiScale)
  zoi[is.na(zoi)] <- 0
  rulePriority <- as.double(r$priority[ri])
  if (uniform) {
    # Every counting human feature's effective distance (rule or override) is
    # M times the variant's zoiScale; fire's is 0.
    m <- as.double(sub("^uniform:", "", fw$bufferRule)) * zoiScale
    want <- ifelse(groupOf(a$type) %in% "fire", 0, m)
    off <- abs(zoi - want) > 1e-9
    if (any(off)) {
      fail("bufferRule ", fw$bufferRule,
           if (zoiScale != 1) paste0(" with zoiScale ", zoiScale),
           ": zone widths must be ", m, " m for human ",
           "features and 0 for fire, but features ", idList(a$featureID[off]),
           " (types ", idList(unique(a$type[off])), ") have ",
           idList(zoi[off]), " m (rule or override); make zoiM equal M, or drop the override")
    }
  }
  bad <- !is.na(ovr$priority) & (is.na(rulePriority) | ovr$priority != rulePriority)
  if (any(bad)) {
    fail("override priority differs from its type's rule priority (featureIDs ",
         idList(paste0(a$featureID[bad], " [", a$type[bad], ": ", ovr$priority[bad],
                       " vs rule ", rulePriority[bad], "]")),
         "); precedence is per type, so set the priority in the type's zoiRules row")
  }
  bad <- zoi > 0 & is.na(rulePriority)
  if (any(bad)) {
    fail("types with a zone of influence but no priority: ", idList(unique(a$type[bad])),
         "; give their zoiRules rows a priority")
  }

  # Buffer distance per feature: footprint half-width (lines, points) + zone.
  half <- rep(0, nrow(a))
  gt <- stats::setNames(rep(NA_character_, nrow(a)), a$featureID)
  for (set in geomSets) gt[x[[set]]$featureID[x[[set]]$featureID %in% a$featureID]] <- set
  gt <- unname(gt)
  defW <- types$defaultWidthM[match(a$type, types$type)]
  lin <- gt == "lines"
  half[lin] <- ifelse(is.na(a$widthM[lin]), defW[lin], a$widthM[lin]) / 2
  half[gt == "points"] <- defW[gt == "points"] / 2
  if (uniform) {
    # Uniform buffer: from the centreline by the zone width alone.
    half[gt != "polygons"] <- 0
    bad <- gt != "polygons" & zoi <= 0
    msg <- "lines or points with no zone width under bufferRule uniform for types: "
  } else {
    bad <- gt != "polygons" & (is.na(half) | half <= 0)
    msg <- NULL
  }
  if (any(bad) && uniform) {
    fail(msg, idList(unique(a$type[bad])), " (featureIDs ", idList(a$featureID[bad]),
         "); give their zoiRules rows a zoiM above 0")
  }
  if (any(bad)) {
    fail("lines or points with no width (widthM and the type's defaultWidthM are ",
         "NA or 0) for types: ", idList(unique(a$type[bad])), " (featureIDs ",
         idList(a$featureID[bad]), "); give widthM or a defaultWidthM")
  }
  counted(gt, half + zoi)
}

# The zones of the counted features `s` (from countedFeatures()) where `keep`:
# repaired, buffered, dissolved by type and made disjoint by precedence. The
# value of buildInfluence().
dissolveCounted <- function(s, keep = rep(TRUE, nrow(s$a))) {
  fail <- function(...) stop("buildInfluence: ", ..., call. = FALSE)
  x <- s$x
  a <- s$a[keep]
  gt <- s$set[keep]
  dist <- s$dist[keep]
  r <- s$rules
  quadsegs <- s$quadsegs
  fireTypes <- unique(s$a$type[s$isFire])

  zones <- list()
  for (set in geomSets) {
    ids <- a$featureID[gt == set]
    if (!length(ids)) next
    g <- featureGeoms(queryFeatures(x, featureID = ids))
    g$type <- a$type[match(g$featureID, a$featureID)] # the effective type
    rep <- repairGeoms(g, set, dist[match(g$featureID, a$featureID)], quadsegs, fail)
    g <- rep$g
    parts <- list()
    if (!is.null(rep$zones)) parts$z <- rep$zones[, "type"]
    d <- dist[match(g$featureID, a$featureID)]
    g <- g[, "type"]
    pos <- d > 0
    if (any(pos)) parts$b <- terra::buffer(g[pos], width = d[pos], quadsegs = quadsegs)
    if (any(!pos)) parts$p <- g[!pos]
    zones <- c(zones, unname(parts))
  }
  zones <- Filter(function(z) nrow(z) > 0L, zones)
  if (!length(zones)) return(emptyInfluence())
  zones <- do.call(rbind, zones)
  zones <- terra::aggregate(zones, by = "type", dissolve = TRUE, count = FALSE)
  zones <- zones[, "type"]

  tp <- r$priority[match(zones$type, r$type)]
  ord <- order(is.na(tp), tp, zones$type, method = "radix") # C-locale names
  zones <- zones[ord]
  out <- list()
  # unionFire: natural types and the others take precedence separately.
  grp <- rep(1L, nrow(zones))
  if (s$unionFire) grp <- 1L + (zones$type %in% fireTypes)
  cover <- vector("list", 2L)
  for (i in seq_len(nrow(zones))) {
    z <- zones[i]
    cv <- cover[[grp[i]]]
    piece <- if (is.null(cv)) z else terra::erase(z, cv)
    if (nrow(piece) > 0L) out[[length(out) + 1L]] <- piece
    cover[[grp[i]]] <- if (is.null(cv)) z[, 0] else terra::aggregate(rbind(cv, z[, 0]))
  }
  if (!length(out)) return(emptyInfluence())
  out <- do.call(rbind, out)
  out <- out[, "type"]
  rr <- match(out$type, r$type)
  out$priority <- as.double(r$priority[rr])
  out$zoiUsedM <- as.double(r$zoiUsedM[rr])
  out$area_m2 <- terra::expanse(out, unit = "m", transform = FALSE)
  out <- out[out$area_m2 > 0]
  if (!nrow(out)) return(emptyInfluence())
  out
}

# Repairs invalid geometries with terra::makeValid() (for polygons it keeps
# the polygon parts), with a message naming them. An invalid polygon of zero
# area collapses to a line or point: with a zone width d > 0 that collapsed
# geometry is buffered by d (its footprint adds no area, its zone counts);
# with d 0 or NA, or nothing left, it is dropped. Both with a message. Any
# other failed repair stops. Returns list(g = the geometries to buffer as
# usual, zones = finished zones of collapsed polygons, or NULL). `g` needs a
# featureID column (the IDs named in messages); `caller` prefixes messages.
repairGeoms <- function(g, set, d, quadsegs, fail, caller = "buildInfluence") {
  invalid <- !terra::is.valid(g)
  if (!any(invalid)) return(list(g = g, zones = NULL))
  bad <- invalid
  one <- sub("s$", "", set)
  fixed <- list()
  zones <- list()
  if (set == "polygons") {
    # Repaired one at a time: makeValid() of a group silently drops a
    # zero-area polygon, so the rows would no longer line up.
    zero <- bad & terra::expanse(g, unit = "m", transform = FALSE) == 0
    drop <- character(0)
    collapsed <- character(0)
    for (i in which(zero)) {
      f <- tryCatch(terra::makeValid(g[i]), error = function(e) NULL)
      if (is.null(f) || nrow(f) != 1L || emptyGeoms(f)) {
        drop <- c(drop, g$featureID[i])
      } else if (terra::geomtype(f) == "polygons") {
        fixed[[length(fixed) + 1L]] <- f
      } else if (!is.na(d[i]) && d[i] > 0) {
        zones[[length(zones) + 1L]] <- terra::buffer(f, width = d[i], quadsegs = quadsegs)
        collapsed <- c(collapsed, paste0(g$featureID[i], " (", terra::geomtype(f), ")"))
      } else {
        drop <- c(drop, g$featureID[i])
      }
    }
    if (length(collapsed)) {
      message(caller, ": zero-area polygon buffered as line/point by its zone ",
              "width (", length(collapsed), " features; featureIDs ",
              idList(collapsed), ")")
    }
    if (length(drop)) {
      message(caller, ": zero-area polygon dropped: contributes no area ",
              "(", length(drop), " features; featureIDs ", idList(drop), ")")
    }
    bad <- bad & !zero
  }
  if (any(bad)) {
    ids <- g$featureID[bad]
    f <- terra::makeValid(g[bad])
    if (nrow(f) != sum(bad) || terra::geomtype(f) != set) {
      fail("could not repair invalid ", set, " (featureIDs ", idList(ids), ")")
    }
    empty <- emptyGeoms(f)
    if (any(empty)) {
      fail("invalid ", set, " are empty after repair (featureIDs ",
           idList(f$featureID[empty]), ")")
    }
    fixed <- c(fixed, list(f))
  }
  if (length(fixed)) {
    fixed <- do.call(rbind, fixed)
    message(caller, ": repaired ", nrow(fixed), " invalid ", one,
            " geometries with terra::makeValid() (featureIDs ",
            idList(fixed$featureID), ")")
  }
  list(g = do.call(rbind, c(list(g[!invalid]), if (length(fixed)) list(fixed))),
       zones = if (length(zones)) do.call(rbind, zones))
}

# Override zoiM, priority and variant per featureID (NA where none), from the rows of
# framework whose variant is in chain and whose features are in x; per
# featureID the row of the earliest (most specific) variant in chain wins.
matchOverrides <- function(overrides, x, featureID, framework, chain, fail) {
  none <- list(zoiM = rep(NA_real_, length(featureID)),
               priority = rep(NA_real_, length(featureID)),
               variant = rep(NA_character_, length(featureID)))
  if (is.null(overrides) || !nrow(overrides)) return(none)
  need <- c("featureID", "framework", "variant")
  if (!all(need %in% names(overrides))) {
    fail("overrides need columns featureID, framework, variant, zoiM, priority, ",
         "source, evidence")
  }
  keep <- overrides$framework %in% framework & overrides$variant %in% chain &
    overrides$featureID %in% x$attr$featureID
  o <- overrides[keep, , drop = FALSE]
  validateOverrides(o, x)
  o <- o[order(match(o$variant, chain)), , drop = FALSE]
  o <- o[!duplicated(o$featureID), , drop = FALSE]
  m <- match(featureID, o$featureID)
  list(zoiM = as.double(o$zoiM[m]), priority = as.double(o$priority[m]),
       variant = as.character(o$variant[m]))
}

# A 0-row result of buildInfluence().
emptyInfluence <- function() {
  v <- terra::vect(matrix(numeric(0), ncol = 2), type = "polygons", crs = featureCRS)
  terra::values(v) <- data.frame(type = character(0), priority = numeric(0),
                                 zoiUsedM = numeric(0), area_m2 = numeric(0))
  v
}
