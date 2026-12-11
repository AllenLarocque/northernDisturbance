# Longest recovery or operating life, in years, the grammars accept.
maxRuleYears <- 9999L

#' Parse a recovery rule
#'
#' The grammar of the `recoveryRule` column of the disturbanceTypes registry:
#' empty or `NA` means no recovery (`none`); otherwise
#' `<kind>:<years>@<anchor>`, where `<kind>` is `fixedAge` (fully recovered
#' `<years>` after the clock starts, and not before) or `linear` (recovery
#' grows evenly from 0 when the clock starts to 1 `<years>` later), `<years>`
#' is a whole number from 1 to 9999, and the anchor, which is **mandatory**,
#' says when the clock starts:
#' * `@yearOn`: at the feature's entry year (`entryYear` of [statusAt()]);
#' * `@closed`: at an observed or scheduled closure year (`closedYear` of
#'   [statusAt()]); a feature with no dated closure never starts its clock.
#'   A rule author who wants the clock at entry writes `@yearOn` and says so in
#'   `evidence`.
#' Anything else stops, naming the rule.
#'
#' @param rule A single character string, or `NA`.
#' @return A list with `kind` (`"none"`, `"fixedAge"` or `"linear"`), `years`
#'   (integer; `NA` for `none`) and `anchor` (`"yearOn"` or `"closed"`; `NA`
#'   for `none`).
#' @export
parseRecoveryRule <- function(rule) {
  if (length(rule) != 1L || !(is.character(rule) || is.na(rule))) {
    stop("parseRecoveryRule: rule must be a single string or NA", call. = FALSE)
  }
  if (is.na(rule) || rule == "") {
    return(list(kind = "none", years = NA_integer_, anchor = NA_character_))
  }
  m <- regmatches(rule, regexec("^(fixedAge|linear):([0-9]{1,4})@(yearOn|closed)$",
                                rule))[[1]]
  years <- if (length(m)) as.integer(m[3]) else NA_integer_
  if (is.na(years) || years < 1L || years > maxRuleYears) {
    stop("parseRecoveryRule: unknown recovery rule '", rule,
         "'; use empty, fixedAge:<years>@<anchor> or linear:<years>@<anchor> (years a ",
         "whole number from 1 to ", maxRuleYears, "; anchor yearOn or closed, mandatory)",
         call. = FALSE)
  }
  list(kind = m[2], years = years, anchor = m[4])
}

#' Parse an operating life
#'
#' The grammar of the `operatingLife` column of the disturbanceTypes registry:
#' empty or `NA` means none; `fixedLife:<N>` means a **simulated** feature of
#' the type closes (status `inactive`) `<N>` years after its entry year;
#' `fixedLife:<N>><newType>` also changes its type to `<newType>` then (for
#' example `fixedLife:20>mineClosed`). `<N>` is a whole number from 1 to 9999.
#' Only features of origin `simulated` expire: observed and scenario features
#' close only by dated transitions. The new type must be in the same fire group
#' (`metricGroup` `fire` or not) as the type. The expiry is derived by
#' [statusAt()], which also says how it combines with dated transitions.
#' Anything else stops, naming the value.
#'
#' @param rule A single character string, or `NA`.
#' @return A list with `years` (integer; `NA` for none) and `newType`
#'   (character; `NA` when the type does not change).
#' @export
parseOperatingLife <- function(rule) {
  if (length(rule) != 1L || !(is.character(rule) || is.na(rule))) {
    stop("parseOperatingLife: rule must be a single string or NA", call. = FALSE)
  }
  if (is.na(rule) || rule == "") return(list(years = NA_integer_, newType = NA_character_))
  m <- regmatches(rule, regexec("^fixedLife:([0-9]{1,4})(>([A-Za-z][A-Za-z0-9_.]*))?$",
                                rule))[[1]]
  years <- if (length(m)) as.integer(m[2]) else NA_integer_
  if (is.na(years) || years < 1L || years > maxRuleYears) {
    stop("parseOperatingLife: unknown operatingLife '", rule,
         "'; use empty, fixedLife:<N> or fixedLife:<N>><newType> (N a whole number from 1 ",
         "to ", maxRuleYears, ")", call. = FALSE)
  }
  list(years = years, newType = if (nzchar(m[4])) m[4] else NA_character_)
}
