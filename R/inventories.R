# The feature origins a framework can count (the `origin` of a feature).
originLevels <- function() c("observed", "simulated", "scenario")

# Inventories that hold only what another one lacks, named by inventory: they
# count on top of that base inventory, never alone. The base's coverageEnd is
# the year after which their records start (see adaptILCAfterECCC()).
supplementInventories <- c(ilcAfterECCC = "ecccHuman2020")

#' Inventory and coverage group of each source
#'
#' Applies the defaults of the sources registry: an empty `inventory` is the
#' source key, an empty `coverageGroup` is the inventory. Several sources (a
#' lines and an areas layer) can make one inventory; inventories of one
#' coverage group are alternatives over the same ground, and inventories of
#' different groups may be combined (see [checkInventories()]).
#'
#' @param sources A sources registry (see [registry()]).
#' @return A `data.frame` with `sourceKey`, `inventory` and `coverageGroup`. Match
#'   a feature's `source` to `sourceKey` to see which inventory it comes from.
#' @export
sourceInventories <- function(sources) {
  inv <- ifelse(is.na(sources$inventory), sources$sourceKey, sources$inventory)
  grp <- ifelse(is.na(sources$coverageGroup), inv, sources$coverageGroup)
  data.frame(sourceKey = sources$sourceKey, inventory = inv, coverageGroup = grp,
             stringsAsFactors = FALSE)
}

# The coverage groups that hold more than one inventory among the given source
# keys: a character vector, one entry per conflicting group, naming the group,
# its inventories and the sources. Empty when there is no conflict.
coverageConflicts <- function(sourceKeys, sources) {
  si <- sourceInventories(sources)
  si <- si[match(unique(sourceKeys), si$sourceKey), , drop = FALSE]
  out <- character(0)
  for (g in unique(si$coverageGroup)) {
    inGroup <- si[si$coverageGroup == g, , drop = FALSE]
    if (length(unique(inGroup$inventory)) > 1L) {
      out <- c(out, paste0(
        "coverage group ", g, " holds inventories ",
        paste(unique(inGroup$inventory), collapse = " and "),
        " (sources ", paste(inGroup$sourceKey, collapse = ", "), ")"))
    }
  }
  out
}

#' Keep the features a framework counts, by inventory and origin
#'
#' Which inventories and origins a framework counts is data: the
#' `countsInventories` and `countsOrigins` fields of the frameworks registry
#' (`|`-separated, inherited along the variant chain by [frameworkMethod()]).
#' A feature is kept when its `origin` is in `countsOrigins`, or when it is
#' observed and its source belongs to an inventory in `countsInventories`
#' (see the sources registry's `inventory` column). Other features are left
#' out, with a message that counts them.
#'
#' Three things stop the call, never a silent exclusion or a double count:
#' * an observed feature whose `source` is empty or not in `sources`;
#' * kept observed features from two inventories of one coverage group (the
#'   alternatives over the same ground, such as the CLDF footprint and the ILC,
#'   or the two ECCC fire layers). Inventories of different groups combine;
#' * kept observed features of a supplement without its whole base.
#'   `ilcAfterECCC` holds only what is newer than `ecccHuman2020`, so without
#'   it a run would give a small but plausible disturbance. Each source of the
#'   base needs a kept feature. Hand the features over whole, not cropped to a
#'   study area: then a source with no feature is one that was not loaded.
#' Which alternative is loaded is chosen upstream, by the `sources` a scenario
#' or run selects; this function only refuses both. Several sources of one
#' inventory (the ILC lines and areas) are accepted.
#'
#' @param features A `disturbanceFeatures` object.
#' @param framework,variant The framework variant, resolved with
#'   [frameworkMethod()] against `frameworks`.
#' @param frameworks A frameworks registry (see [registry()]).
#' @param sources The effective sources registry.
#' @return `features` without the features the framework does not count.
#' @export
checkInventories <- function(features, framework, variant,
                             frameworks = registry("frameworks"),
                             sources = registry("sources")) {
  fail <- function(...) stop("checkInventories: ", ..., call. = FALSE)
  features <- upgradeFeatures(features)
  # Not validateRegistry(): that also checks fire coverage, which a framework
  # that drops fire (fireTreatment separate) never needs.
  need <- c("sourceKey", "inventory", "coverageGroup")
  if (!is.data.frame(sources) || !all(need %in% names(sources))) {
    fail("sources must be a sources registry with columns ", paste(need, collapse = ", "))
  }
  msg <- shippedInventoryProblem(sourceInventories(sources))
  if (!is.null(msg)) fail("sources: ", msg)
  fw <- frameworkMethod(framework, variant, frameworks)
  split <- function(v) strsplit(v, "|", fixed = TRUE)[[1L]]
  if (is.na(fw$countsInventories) || is.na(fw$countsOrigins)) {
    fail("framework ", framework, " variant ", variant, " (or its ancestors) has no ",
         "countsInventories and countsOrigins in the frameworks registry; they say ",
         "which features it counts")
  }
  invs <- split(fw$countsInventories)
  orgs <- split(fw$countsOrigins)
  a <- features$attr
  noOrigin <- is.na(a$origin) | !a$origin %in% originLevels()
  if (any(noOrigin)) {
    fail("features with no valid origin (", paste(originLevels(), collapse = ", "),
         "): ", idList(a$featureID[noOrigin]))
  }
  observed <- a$origin == "observed"
  si <- sourceInventories(sources)
  inventory <- si$inventory[match(a$source, si$sourceKey)]
  unknown <- observed & is.na(inventory)
  if (any(unknown)) {
    fail("observed features whose source is not in the sources registry: ",
         idList(a$featureID[unknown]), " (sources ",
         idList(unique(ifelse(is.na(a$source[unknown]), "NA", a$source[unknown]))), ")")
  }
  keep <- a$origin %in% orgs | (observed & inventory %in% invs)
  if (!all(keep)) {
    why <- ifelse(observed[!keep], paste0("inventory ", inventory[!keep]),
                  paste0("origin ", a$origin[!keep]))
    tab <- table(why)
    message("checkInventories: ", sum(!keep), " features not counted by ", framework,
            " / ", variant, ": ",
            paste0(names(tab), " (", as.integer(tab), ")", collapse = ", "))
  }
  clash <- coverageConflicts(unique(a$source[keep & observed]), sources)
  if (length(clash)) {
    fail("framework ", framework, " / ", variant, " counts alternatives over the same ",
         "ground: ", paste(clash, collapse = "; "),
         ". Choose one in the run's sources selection")
  }
  for (extra in intersect(names(supplementInventories), inventory[keep & observed])) {
    base <- supplementInventories[[extra]]
    absent <- setdiff(si$sourceKey[si$inventory == base], a$source[keep & observed])
    if (length(absent)) {
      fail("inventory ", extra, " only adds to inventory ", base, ", but there is no counted ",
           "feature of ", idList(absent), ". Features come uncropped, so the source was not ",
           "loaded, or ", framework, " / ", variant, " does not count it; add it to the run's ",
           "sources selection")
    }
  }
  if (all(keep)) return(features)
  queryFeatures(features, featureID = a$featureID[keep])
}
