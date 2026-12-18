#' Check the fire inputs of a run
#'
#' Stops when the fire the run would count is not covered by its sources.
#' [buildInfluence()] calls it before any status or year subsetting, and the
#' `influenceZones` module calls it before building, so a gap in the fire
#' record is an error and never a silent zero.
#'
#' Nothing is checked unless `fireTreatment` is `merged:<N>`: under `separate`
#' fire is dropped (a run with a fire source does not stop), and an unspecified
#' treatment (`NA`) has no window to check. With `merged:<N>`, `F` is
#' `fireYear` if it is set, else `year`, and the checked sources are the
#' **selected** fire sources (`selectedSources` whose `fireKind` in `sources`
#' is set), whether or not they returned records: coverage comes from source
#' metadata, so a burn-free year passes and a missing source is not mistaken
#' for zero fire. Then:
#' * a `snapshot` source is one merged layer whose features all carry the
#'   vintage year, so no year can be added or trimmed later: `F` must equal its
#'   vintage (`coverageEnd`) and its `coverageStart` must equal the window start
#'   `F - N + 1`. A lower or a higher `F`, a snapshot that starts later (it
#'   misses years) or earlier (it holds fire older than the window), and a
#'   missing `coverageStart` or `coverageEnd` all stop the call;
#' * an `annual` source needs `[F - N + 1, F]` inside its
#'   `[coverageStart, coverageEnd]`, unless `allowProvisionalFire` is `TRUE`
#'   (set it only on the project lead's approval; the result says so, for the
#'   manifest and labels);
#' * selected fire sources from two inventories of one coverage group (see
#'   [checkInventories()]) stop the call; fire sources of different groups are
#'   each checked.
#' A selected fire source without the coverage it needs also stops the call.
#'
#' @param x A `disturbanceFeatures` object, before any subsetting.
#' @param year The reporting year (a single whole year).
#' @param fireYear The year fire is evaluated at, or `NA` for `year`.
#' @param sources A sources registry (see [registry()]).
#' @param selectedSources Character vector of the source keys the run
#'   selected. `NULL` takes the sources of the features in `x`.
#' @param types A disturbanceTypes registry (kept for the checks of fire
#'   types; fire features of `x` must belong to a selected fire source).
#' @param fireTreatment The variant's resolved `fireTreatment`: `separate`,
#'   `merged:<N>` or `NA` (see [parseFireTreatment()]).
#' @param allowProvisionalFire `TRUE` to let an annual source's coverage fall
#'   short of the window. It never relaxes the rules for a `snapshot` source.
#' @return Invisibly, a list of `checked` (`FALSE` when nothing needed
#'   checking), `fireYear` (`F`), `windowYears`, `sources` (the fire sources
#'   checked) and `provisional` (`TRUE` only when a gap was allowed).
#' @export
checkFireInputs <- function(x, year = NULL, fireYear = NA, sources = registry("sources"),
                            selectedSources = NULL, types = registry("disturbanceTypes"),
                            fireTreatment, allowProvisionalFire = FALSE) {
  fail <- function(...) stop("checkFireInputs: ", ..., call. = FALSE)
  stopifnot(inherits(x, "disturbanceFeatures"))
  ft <- parseFireTreatment(fireTreatment)
  none <- list(checked = FALSE, fireYear = NA_integer_, windowYears = ft$windowYears,
               sources = character(0), provisional = FALSE)
  if (!identical(ft$treatment, "merged")) return(invisible(none))
  if (!isTRUE(allowProvisionalFire) && !isFALSE(allowProvisionalFire)) {
    fail("allowProvisionalFire must be TRUE or FALSE")
  }
  wholeYear <- function(v) {
    length(v) == 1L && is.numeric(v) && !is.na(v) && v == round(v)
  }
  F <- if (length(fireYear) == 1L && is.na(fireYear)) year else fireYear
  if (!wholeYear(F)) {
    fail("fireYear or year (a single whole year) is needed for fireTreatment ", fireTreatment)
  }
  F <- as.integer(F)
  n <- ft$windowYears
  validateRegistry("sources", sources)
  if (is.null(selectedSources)) selectedSources <- unique(x$attr$source[!is.na(x$attr$source)])
  selectedSources <- unique(as.character(selectedSources))
  unknown <- setdiff(selectedSources, sources$sourceKey)
  if (length(unknown)) {
    fail("unknown selected source: ", idList(unknown), " (not in the sources registry)")
  }
  kind <- sources$fireKind[match(selectedSources, sources$sourceKey)]
  fireSources <- selectedSources[!is.na(kind)]
  kind <- kind[!is.na(kind)]
  # Fire inventories of one coverage group describe the same fire (see
  # checkInventories()); inventories of different groups may be combined.
  clash <- coverageConflicts(fireSources, sources)
  if (length(clash)) {
    fail("more than one fire inventory is selected for the same ground: ",
         paste(clash, collapse = "; "), "; they describe the same fire, so choose one")
  }
  # Fire features must come from the selected fire source.
  grp <- types$metricGroup[match(x$attr$type, types$type)]
  stray <- which(grp %in% "fire" & !x$attr$source %in% fireSources)
  if (length(stray)) {
    fail("fire features from a source that is not a selected fire source: ",
         idList(x$attr$featureID[stray]), " (sources ",
         idList(unique(x$attr$source[stray])), ")")
  }
  provisional <- FALSE
  for (i in seq_along(fireSources)) {
    key <- fireSources[i]
    start <- sources$coverageStart[sources$sourceKey == key]
    end <- sources$coverageEnd[sources$sourceKey == key]
    if (identical(kind[i], "snapshot")) {
      if (is.na(end)) {
        fail("source ", key, " has no coverageEnd (the snapshot vintage) in the sources ",
             "registry; fill it from the layer's metadata")
      }
      if (is.na(start)) {
        fail("source ", key, " has no coverageStart (the snapshot's first fire year) in the ",
             "sources registry; fill it from the layer's metadata")
      }
      if (F != end) {
        fail("source ", key, " is a snapshot with vintage ", end, " and cannot give fire at ",
             F, " (the fire year); use ", end, ", or an annual fire source")
      }
      from <- F - n + 1L
      if (start != from) {
        msg <- paste0("source ", key, " is a snapshot that covers ", start, " to ", end,
                      " but the fire window is ", from, " to ", F, " (merged:", n,
                      ", fire year ", F, ")")
        span <- function(a, b) if (a == b) a else paste(a, "to", b)
        if (start > from) fail(msg, "; it misses ", span(from, start - 1))
        fail(msg, "; it holds fire of ", span(start, from - 1), ", older than the window, ",
             "which cannot be trimmed; use an annual fire source")
      }
    } else {
      if (is.na(start) || is.na(end)) {
        fail("source ", key, " has no coverageStart/coverageEnd in the sources registry; ",
             "fill them from the layer's metadata")
      }
      if (F - n + 1L < start || F > end) {
        msg <- paste0("source ", key, " coverage is ", start, " to ", end, " but the fire window is ",
                      F - n + 1L, " to ", F, " (merged:", n, ", fire year ", F, ")")
        if (!isTRUE(allowProvisionalFire)) {
          fail(msg, "; choose a covered year, or allowProvisionalFire = TRUE with the ",
               "project lead's approval")
        }
        message("checkFireInputs: provisional fire: ", msg)
        provisional <- TRUE
      }
    }
  }
  invisible(list(checked = TRUE, fireYear = F, windowYears = n, sources = fireSources,
                 provisional = provisional))
}
