#' Features on the landscape in a year
#'
#' @param x A `disturbanceFeatures` object.
#' @param year A single whole year.
#' @return `x` with the features whose `yearOn` is `NA` or not after `year`,
#'   and whose `yearOff` is `NA` or after `year`. Status is not looked at:
#'   that is the framework's `countsStatus` rule (see [buildInfluence()]).
#' @export
featuresAtYear <- function(x, year) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  if (!is.numeric(year) || length(year) != 1L || is.na(year) || year != round(year)) {
    stop("featuresAtYear: year must be a single whole year", call. = FALSE)
  }
  a <- x$attr
  keep <- (is.na(a$yearOn) | a$yearOn <= year) & (is.na(a$yearOff) | a$yearOff > year)
  queryFeatures(x, featureID = a$featureID[keep])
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
#' 1. Rules: [resolveZoiRules()] for `framework`/`variant`, then
#'    [sampleZoi()] with `seed`. Every type in `x` needs a rule; the call
#'    stops otherwise, naming the types (features are never dropped silently).
#' 2. Features whose `status` is not in their rule's `countsStatus` are
#'    dropped: they contribute nothing.
#' 3. Zone width per feature: the override `zoiM` if the feature has an
#'    override row for exactly this `framework` and `variant` and its `zoiM`
#'    is not `NA`; otherwise the rule's `zoiUsedM`; `NA` counts as 0. A width
#'    of 0 gives the footprint only; there is no default buffer.
#' 4. Footprint: a polygon as it is; a line buffered by `widthM / 2`, or by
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
#' Buffers are planar in `ESRI:102002` and approximate each quarter circle
#' with `quadsegs` segments. The default of 30 keeps the area of a round
#' buffer within about 0.05% of the true circle (10, terra's default, is
#' about 0.4% low). GNWT's reference zones were made in ArcGIS, which stores
#' true curves, so a higher `quadsegs` is closer to them.
#'
#' @param x A `disturbanceFeatures` object, usually from [featuresAtYear()].
#'   Every geometry set must be in `ESRI:102002`.
#' @param rules A zoiRules registry (see [registry()]).
#' @param overrides A feature override table (see [validateOverrides()]), or
#'   `NULL`. Rows for other frameworks or variants, or for features not in
#'   `x` (such as features filtered out by year), are ignored.
#' @param framework,variant The framework variant to build.
#' @param seed A single integer seed for [sampleZoi()].
#' @param types A disturbanceTypes registry, for `defaultWidthM`.
#' @param frameworks A frameworks registry, for the variant chain.
#' @param quadsegs Segments per quarter circle in [terra::buffer()].
#' @return A polygon `SpatVector` in `ESRI:102002`, one row per type with
#'   area left, ordered by precedence, with columns `type`, `priority` (the
#'   rule's), `zoiUsedM` (the rule's sampled width, even where per-feature
#'   overrides differ) and `area_m2` (planar area). With no counting features
#'   it has 0 rows and the same columns.
#' @export
buildInfluence <- function(x, rules = registry("zoiRules"), overrides = NULL,
                           framework, variant, seed = 1L,
                           types = registry("disturbanceTypes"),
                           frameworks = registry("frameworks"), quadsegs = 30L) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  fail <- function(...) stop("buildInfluence: ", ..., call. = FALSE)
  if (!is.numeric(quadsegs) || length(quadsegs) != 1L || is.na(quadsegs) ||
      quadsegs < 1) {
    fail("quadsegs must be a single number >= 1")
  }
  for (set in geomSets) {
    if (!terra::same.crs(x[[set]], featureCRS)) {
      fail(set, " are not in ", featureCRS, "; project them first")
    }
  }
  validateFeatures(x)
  r <- sampleZoi(resolveZoiRules(framework, variant, rules, frameworks), seed)
  a <- x$attr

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
  cs <- strsplit(r$countsStatus[ri], "|", fixed = TRUE)
  counts <- vapply(seq_len(nrow(a)), function(i) a$status[i] %in% cs[[i]], logical(1))
  a <- a[counts]
  if (!nrow(a)) return(emptyInfluence())
  ri <- match(a$type, r$type)

  # Overrides for exactly this framework and variant, for features in x.
  ovr <- matchOverrides(overrides, x, a$featureID, framework, variant, fail)
  zoi <- ifelse(is.na(ovr$zoiM), r$zoiUsedM[ri], ovr$zoiM)
  zoi[is.na(zoi)] <- 0
  rulePriority <- as.double(r$priority[ri])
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
  bad <- gt != "polygons" & (is.na(half) | half <= 0)
  if (any(bad)) {
    fail("lines or points with no width (widthM and the type's defaultWidthM are ",
         "NA or 0) for types: ", idList(unique(a$type[bad])), " (featureIDs ",
         idList(a$featureID[bad]), "); give widthM or a defaultWidthM")
  }
  dist <- half + zoi

  zones <- list()
  for (set in geomSets) {
    ids <- a$featureID[gt == set]
    if (!length(ids)) next
    g <- featureGeoms(queryFeatures(x, featureID = ids))
    d <- dist[match(g$featureID, a$featureID)]
    g <- g[, "type"]
    pos <- d > 0
    parts <- list()
    if (any(pos)) parts$b <- terra::buffer(g[pos], width = d[pos], quadsegs = quadsegs)
    if (any(!pos)) parts$p <- g[!pos]
    zones <- c(zones, unname(parts))
  }
  zones <- do.call(rbind, zones)
  zones <- terra::aggregate(zones, by = "type", dissolve = TRUE, count = FALSE)
  zones <- zones[, "type"]

  tp <- r$priority[match(zones$type, r$type)]
  ord <- order(is.na(tp), tp, zones$type, method = "radix") # C-locale names
  zones <- zones[ord]
  out <- list()
  cover <- NULL
  for (i in seq_len(nrow(zones))) {
    z <- zones[i]
    piece <- if (is.null(cover)) z else terra::erase(z, cover)
    if (nrow(piece) > 0L) out[[length(out) + 1L]] <- piece
    cover <- if (is.null(cover)) z[, 0] else terra::aggregate(rbind(cover, z[, 0]))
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

# Override zoiM and priority per featureID (NA where none), from the rows for
# exactly framework/variant whose features are in x.
matchOverrides <- function(overrides, x, featureID, framework, variant, fail) {
  none <- list(zoiM = rep(NA_real_, length(featureID)),
               priority = rep(NA_real_, length(featureID)))
  if (is.null(overrides) || !nrow(overrides)) return(none)
  need <- c("featureID", "framework", "variant")
  if (!all(need %in% names(overrides))) {
    fail("overrides need columns featureID, framework, variant, zoiM, priority, ",
         "source, evidence")
  }
  keep <- overrides$framework %in% framework & overrides$variant %in% variant &
    overrides$featureID %in% x$attr$featureID
  o <- overrides[keep, , drop = FALSE]
  validateOverrides(o, x)
  m <- match(featureID, o$featureID)
  list(zoiM = as.double(o$zoiM[m]), priority = as.double(o$priority[m]))
}

# A 0-row result of buildInfluence().
emptyInfluence <- function() {
  v <- terra::vect(matrix(numeric(0), ncol = 2), type = "polygons", crs = featureCRS)
  terra::values(v) <- data.frame(type = character(0), priority = numeric(0),
                                 zoiUsedM = numeric(0), area_m2 = numeric(0))
  v
}
