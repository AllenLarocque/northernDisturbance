#' Parse a recovery rule
#'
#' The grammar of the `recoveryRule` column of the disturbanceTypes registry:
#' empty or `NA` means no recovery (`none`); `fixedAge:<years>` means the
#' feature is fully recovered `<years>` after `yearOn` and not before;
#' `linear:<years>` means recovery grows evenly from 0 at `yearOn` to 1
#' `<years>` later. `<years>` is a whole number of at least 1. Anything else
#' stops, naming the rule.
#'
#' @param rule A single character string, or `NA`.
#' @return A list with `kind` (`"none"`, `"fixedAge"` or `"linear"`) and
#'   `years` (integer; `NA` for `none`).
#' @export
parseRecoveryRule <- function(rule) {
  if (length(rule) != 1L || !(is.character(rule) || is.na(rule))) {
    stop("parseRecoveryRule: rule must be a single string or NA", call. = FALSE)
  }
  if (is.na(rule) || rule == "") return(list(kind = "none", years = NA_integer_))
  m <- regmatches(rule, regexec("^(fixedAge|linear):([0-9]+)$", rule))[[1]]
  years <- if (length(m)) suppressWarnings(as.integer(m[3])) else NA_integer_
  if (is.na(years) || years < 1L) {
    stop("parseRecoveryRule: unknown recovery rule '", rule,
         "'; use empty, fixedAge:<years> or linear:<years> (years a whole number >= 1)",
         call. = FALSE)
  }
  list(kind = m[2], years = years)
}

#' Age features: recovery by type rule
#'
#' For the features on the landscape in `year` ([featuresAtYear()]) with
#' status `active` or `inactive`, a whole `yearOn`, and no `yearOff` already
#' set (an observed `yearOff` is never overwritten), sets `recovery` from the
#' type's `recoveryRule` (see [parseRecoveryRule()]): `none` leaves it `NA`;
#' `fixedAge:N` gives 0, then 1 once `year - yearOn >= N`; `linear:N` gives
#' `min(1, (year - yearOn) / N)`. A feature that reaches 1 is set to status
#' `recovered` with `yearOff = year` ([setStatus()]). All other features are
#' left as they are.
#'
#' @param x A `disturbanceFeatures` object.
#' @param year A single whole year.
#' @param types A disturbanceTypes registry (see [registry()]).
#' @return `x` with `recovery`, `status` and `yearOff` updated.
#' @export
ageFeatures <- function(x, year, types = registry("disturbanceTypes")) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  validateRegistry("disturbanceTypes", types)
  present <- featuresAtYear(x, year)$attr
  rows <- present[present$status %in% c("active", "inactive") &
                    !is.na(present$yearOn) & is.na(present$yearOff)]
  if (!nrow(rows)) return(x)
  unknown <- setdiff(unique(rows$type), types$type)
  if (length(unknown)) {
    stop("ageFeatures: type(s) not in the disturbanceTypes registry: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  rules <- lapply(types$recoveryRule, parseRecoveryRule)
  kind <- vapply(rules, `[[`, "", "kind")[match(rows$type, types$type)]
  years <- vapply(rules, `[[`, 0L, "years")[match(rows$type, types$type)]
  age <- as.numeric(year) - rows$yearOn
  rec <- rep(NA_real_, nrow(rows))
  fixed <- kind == "fixedAge"
  rec[fixed] <- as.numeric(age[fixed] >= years[fixed])
  lin <- kind == "linear"
  rec[lin] <- pmin(1, pmax(0, age[lin] / years[lin]))
  aged <- kind != "none"
  attr <- data.table::copy(x$attr)
  data.table::set(attr, i = match(rows$featureID[aged], attr$featureID), j = "recovery",
                  value = rec[aged])
  x$attr <- attr
  done <- rows$featureID[aged & rec >= 1]
  if (length(done)) x <- setStatus(x, done, "recovered", year)
  validateFeatures(x)
}
