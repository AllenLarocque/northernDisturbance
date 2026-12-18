#' The tier of a value on one threshold ladder
#'
#' The boundary rule of the package, exported. `tierOf()`, [assignTier()]
#' and so [annualTiers()] (which tiers through [assignTier()], and on which
#' [tierCrossings()], [crossingSummary()] and [tierOccupancy()] build) all call
#' the same two internal helpers: one checks the ladder, one places each value.
#' `tierOf()` adds only its own argument checks and messages. A value is in
#' the first tier, by `tierOrder`, whose `upper` admits it:
#' `value < upper`, or `value == upper` where that tier's `upperInclusive` is
#' `TRUE`. So the plan wording "Desirable < 6,000; Cautionary 6,000 - 12,000;
#' High Risk > 12,000" puts both 6,000 and 12,000 in Cautionary.
#'
#' The ladder must be the thresholds of one framework, unit and metric (rows
#' of the thresholds registry, see [registry()]): ordered by `tierOrder`, each
#' tier's `lower` equals the previous tier's `upper` (no gap or overlap),
#' `lower < upper`, `upperInclusive` is `TRUE` or `FALSE`, and the last `upper`
#' is `Inf`. The call stops on a ladder that is not, and on a value that is
#' `NA`, not finite, or below the lowest tier's `lower`.
#'
#' @param value A numeric vector.
#' @param ladder The thresholds of one framework, unit and metric: a
#'   `data.frame` with columns `tier`, `tierOrder`, `lower`, `upper` and
#'   `upperInclusive` (and, if present, a single `framework`, `unit` and
#'   `metric`).
#' @return A character vector of tier names, one per value.
#' @examples
#' th <- registry("thresholds")
#' tierOf(c(6000, 12000, 12000.01),
#'        th[th$framework == "bathurstCLDF" & th$unit == "Area 1"])
#' @export
tierOf <- function(value, ladder) {
  fail <- function(...) stop("tierOf: ", ..., call. = FALSE)
  if (!is.numeric(value)) fail("value must be numeric")
  if (!is.data.frame(ladder)) fail("ladder must be a data.frame")
  need <- c("tier", "tierOrder", "lower", "upper", "upperInclusive")
  if (!all(need %in% names(ladder))) {
    fail("ladder needs columns ", paste(need, collapse = ", "))
  }
  ids <- intersect(c("framework", "unit", "metric"), names(ladder))
  one <- vapply(ids, function(n) data.table::uniqueN(ladder[[n]]) <= 1L, logical(1))
  if (!all(one)) fail("ladder must hold the thresholds of one framework / unit / metric")
  k <- if (length(ids) && nrow(ladder)) {
    paste(vapply(ids, function(n) as.character(ladder[[n]][1]), ""), collapse = " / ")
  } else "the ladder"
  if (anyNA(value)) fail("values that are NA for ", k)
  if (any(!is.finite(value))) fail("values that are non-finite for ", k)
  ladderTier(value, checkLadder(ladder, k, fail), k, fail)
}

# The thresholds of one framework / unit / metric (`k`, for messages) as a
# checked ladder: ordered by tierOrder, contiguous, lower < upper, last upper
# Inf, upperInclusive TRUE or FALSE. Returns the ordered data.table.
checkLadder <- function(th, k, fail) {
  th <- data.table::as.data.table(th)
  if (!nrow(th)) fail("no thresholds for ", k)
  th <- th[order(th$tierOrder)]
  if (anyNA(th$tierOrder) || anyDuplicated(th$tierOrder)) fail("duplicate tierOrder for ", k)
  if (any(is.na(th$lower) | is.na(th$upper) | th$lower >= th$upper)) {
    fail("thresholds need lower < upper (", k, ")")
  }
  if (!is.logical(th$upperInclusive) || anyNA(th$upperInclusive)) {
    fail("upperInclusive must be TRUE or FALSE for ", k)
  }
  n <- nrow(th)
  if (n > 1L && any(th$lower[-1] != th$upper[-n])) {
    fail("thresholds have a gap or overlap between tiers for ", k)
  }
  if (!is.infinite(th$upper[n]) || th$upper[n] < 0) {
    fail("the last tier's upper must be Inf for ", k)
  }
  th
}

# Tier names of finite `val` on a checked ladder `th` (from checkLadder()):
# the first tier whose upper bound admits the value.
ladderTier <- function(val, th, k, fail) {
  if (any(val < th$lower[1])) {
    fail("values below the lowest tier for ", k, ": ", idList(val[val < th$lower[1]]))
  }
  i <- vapply(val, function(v) {
    which(v < th$upper | (th$upperInclusive & v == th$upper))[1]
  }, integer(1))
  if (anyNA(i)) fail("values with no tier for ", k, ": ", idList(val[is.na(i)]))
  th$tier[i]
}
