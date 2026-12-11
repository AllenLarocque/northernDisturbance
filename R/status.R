#' Status of every feature in a year
#'
#' The one reader of feature status: what each feature was in `year`. Nothing
#' derived is stored, so a saved object gives the same answer as a live run,
#' whatever ageing or reporting events ran before. It reads the baseline
#' attributes, the dated `transitions` (see [setStatus()]) and the type rules
#' of `types` (`inUse`, `operatingLife`, `recoveryRule`).
#'
#' Rules, for year `Y`:
#' * **present**: `yearOn` is `NA` or at most `Y`, there is no observed removal
#'   (`yearOff` at most `Y`) and no `removed` transition at or before `Y`.
#' * **status and type**: the baseline `status` and `type`, then the dated
#'   events at or before `Y` in year order. Dated events are the explicit
#'   transitions and the **operating-life expiry**: for a feature of origin
#'   `simulated` whose baseline type has `operatingLife` `fixedLife:<N>`, an
#'   event at `entryYear + N` sets status `inactive` and, with `><newType>`,
#'   the type. An explicit transition in the expiry year or later is applied
#'   after it (so a reactivation then wins, and no further expiry is derived);
#'   an explicit transition before the expiry year cancels the expiry if it sets
#'   `inactive` or `removed` or changes the type, and leaves it in place
#'   otherwise. Then a feature whose type has `inUse` `FALSE` (closed by
#'   definition, such as `mineClosed`) reads `inactive` where it would be
#'   `active`.
#' * **entryYear**: `yearOn`; for a feature loaded `proposed` or `authorized`,
#'   the first year (at or before `Y`) a transition made it `active`.
#' * **closedYear**: an observed or scheduled closure year only: the year of
#'   the latest change from `active` to `inactive` at or before `Y` (an
#'   explicit transition, an operating-life expiry, or a type transition into an
#'   `inUse = FALSE` type). A later return to `active` clears it, and the clock
#'   restarts at the next closure. A feature with no such change (loaded
#'   `inactive`, or loaded as an `inUse = FALSE` type) has an unknown closure
#'   year: `NA`. `yearOn` is never used as a closure year.
#' * **recovery**: for a present `active` or `inactive` feature whose effective
#'   type has a recovery rule ([parseRecoveryRule()]), the clock starts at
#'   `entryYear` (`@yearOn`) or `closedYear` (`@closed`); `recoveredYear` is
#'   the clock start plus N, and the status is `recovered` from then on.
#'   `recovery` is the fraction (fixedAge: 0, then 1; linear: in proportion).
#'
#' Fire features are evaluated at the fire year by [buildInfluence()], which
#' calls this function once per group with the right year.
#'
#' `statusAt()` does not validate `x` (validate once, at load and after each
#' merge: [validateFeatures()]). It is vectorised: one pass over the attribute
#' table and a replay only for the features that have transitions or an
#' expiry.
#'
#' @param x A `disturbanceFeatures` object.
#' @param year A single whole year from 1 to 9999.
#' @param types A disturbanceTypes registry (see [registry()]). Every baseline
#'   and transition type of `x` must be in it.
#' @return A `data.table`, one row per feature in the order of `x$attr`, with
#'   `featureID`, `present` (logical), `status`, `type` (the effective type),
#'   `entryYear`, `closedYear` and `recoveredYear` (integer, `NA` when unknown
#'   or not applicable), `recovery` (numeric 0-1, `NA` without a running
#'   clock) and `clockStarted`: `TRUE` when the feature has a recovery rule and
#'   its clock start is known; `FALSE` when it has a rule, is present and
#'   `active` or `inactive`, and its clock start is unknown (an `@yearOn` rule
#'   with no entry year; an `@closed` rule on an inactive feature with no dated
#'   closure); `NA` otherwise (no rule; an `@closed` rule while still active;
#'   not present).
#' @export
statusAt <- function(x, year, types = registry("disturbanceTypes")) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  x <- upgradeFeatures(x)
  Y <- checkYear(year, "statusAt")
  tt <- typeRules(types, "statusAt")
  a <- x$attr
  tr <- x$transitions
  fid <- a$featureID
  n <- nrow(a)
  unknown <- setdiff(c(a$type, tr$type[!is.na(tr$type)]), tt$type)
  if (length(unknown)) {
    stop("statusAt: type(s) ", idList(unknown), " not in the disturbanceTypes registry; ",
         "add them to it", call. = FALSE)
  }
  present <- presenceAt(a, tr, Y)
  status <- a$status
  type <- a$type
  closedYear <- rep(NA_integer_, n)

  # Entry: yearOn, or the first activation of a feature loaded as planned.
  trY <- tr[tr$year <= Y]
  planned <- status %in% c("proposed", "authorized")
  entry <- a$yearOn
  entry[planned] <- NA_integer_
  if (any(planned) && nrow(trY)) {
    act <- trY[trY$status == "active"]
    act <- act[order(act$year)]
    act <- act[!duplicated(act$featureID)]
    m <- match(fid, act$featureID)
    hit <- planned & !is.na(m)
    entry[hit] <- act$year[m[hit]]
  }

  # Dated events up to Y: explicit transitions (ord 1) and operating-life
  # expiries (ord 0, so an explicit transition in the same year comes after).
  ev <- data.table::data.table(featureID = trY$featureID, year = trY$year,
                               status = trY$status, type = trY$type, ord = 1L)
  bt <- match(type, tt$type)
  life <- tt$lifeYears[bt]
  cand <- which(a$origin %in% "simulated" & !is.na(life) & !is.na(entry))
  if (length(cand)) {
    E <- entry[cand] + life[cand]
    cand <- cand[E <= Y]
    E <- E[E <= Y]
  }
  if (length(cand) && nrow(tr)) {
    cx <- tr[tr$featureID %in% fid[cand]]
    k <- match(cx$featureID, fid[cand])
    cancels <- cx$year < E[k] &
      (cx$status %in% c("inactive", "removed") |
         (!is.na(cx$type) & cx$type != type[cand][k]))
    keep <- !fid[cand] %in% cx$featureID[cancels]
    cand <- cand[keep]
    E <- E[keep]
  }
  if (length(cand)) {
    ev <- rbind(ev, data.table::data.table(
      featureID = fid[cand], year = as.integer(E), status = "inactive",
      type = tt$lifeType[bt[cand]], ord = 0L))
  }

  if (nrow(ev)) {
    # Replay the features with events: a baseline row (ord -1) then the events
    # in year order. Every baseline row has a type, so carrying the last
    # non-NA type forward never crosses features.
    data.table::set(ev, j = "fi", value = match(ev$featureID, fid))
    u <- unique(ev$fi)
    rp <- rbind(data.table::data.table(featureID = fid[u], year = 0L, status = status[u],
                                       type = type[u], ord = -1L, fi = u), ev)
    data.table::setorderv(rp, c("fi", "year", "ord"))
    r <- seq_len(nrow(rp))
    ti <- data.table::nafill(ifelse(is.na(rp$type), NA_integer_, r), type = "locf")
    eff <- rp$type[ti]
    adj <- rp$status
    adj[adj == "active" & !tt$inUse[match(eff, tt$type)]] <- "inactive"
    first <- !duplicated(rp$fi)
    prev <- c(NA_character_, adj[-length(adj)])
    prev[first] <- NA_character_
    closure <- prev %in% "active" & adj == "inactive"
    # Per feature (rows are contiguous): the last row, and the last active and
    # last closure rows (a running maximum of row numbers, ignored when it
    # belongs to an earlier feature).
    last <- which(!duplicated(rp$fi, fromLast = TRUE))
    gs <- which(first)
    la <- cummax(ifelse(adj == "active", r, 0L))[last]
    lc <- cummax(ifelse(closure, r, 0L))[last]
    la[la < gs] <- 0L
    lc[lc < gs] <- 0L
    f <- rp$fi[last]
    status[f] <- adj[last]
    type[f] <- eff[last]
    closedYear[f] <- ifelse(lc > la, rp$year[pmax(lc, 1L)], NA_integer_)
  }
  ti <- match(type, tt$type)
  status[status == "active" & !tt$inUse[ti]] <- "inactive"

  # Recovery from the effective type's rule.
  kind <- tt$recKind[ti]
  N <- tt$recYears[ti]
  anchor <- tt$recAnchor[ti]
  start <- rep(NA_integer_, n)
  start[anchor %in% "yearOn"] <- entry[anchor %in% "yearOn"]
  start[anchor %in% "closed"] <- closedYear[anchor %in% "closed"]
  applies <- present & kind != "none" & status %in% c("active", "inactive")
  known <- applies & !is.na(start)
  recoveredYear <- rep(NA_integer_, n)
  recoveredYear[known] <- start[known] + N[known]
  recovery <- rep(NA_real_, n)
  fx <- known & kind == "fixedAge"
  recovery[fx] <- as.numeric(Y >= recoveredYear[fx])
  ln <- known & kind == "linear"
  recovery[ln] <- pmin(1, pmax(0, (Y - start[ln]) / N[ln]))
  status[known & recoveredYear <= Y] <- "recovered"
  clockStarted <- rep(NA, n)
  clockStarted[known] <- TRUE
  clockStarted[applies & is.na(start) & !(anchor %in% "closed" & status == "active")] <- FALSE

  data.table::data.table(featureID = fid, present = present, status = status, type = type,
                         entryYear = as.integer(entry), closedYear = closedYear,
                         recovery = recovery, recoveredYear = recoveredYear,
                         clockStarted = clockStarted)
}

# TRUE for each attribute row on the landscape in year Y: yearOn NA or <= Y,
# no observed removal (yearOff <= Y) and no removed transition at or before Y.
presenceAt <- function(a, tr, Y) {
  keep <- (is.na(a$yearOn) | a$yearOn <= Y) & (is.na(a$yearOff) | a$yearOff > Y)
  if (nrow(tr)) {
    gone <- tr$featureID[tr$status == "removed" & tr$year <= Y]
    if (length(gone)) keep <- keep & !a$featureID %in% gone
  }
  keep
}

# The parsed type rules of a disturbanceTypes registry, one row per type:
# type, inUse, lifeYears, lifeType, recKind, recYears, recAnchor.
typeRules <- function(types, caller) {
  if (!is.data.frame(types) ||
      !all(c("type", "inUse", "operatingLife", "recoveryRule") %in% names(types))) {
    stop(caller, ": types must be a disturbanceTypes registry with columns type, inUse, ",
         "operatingLife and recoveryRule", call. = FALSE)
  }
  validateRegistry("disturbanceTypes", types)
  rec <- lapply(types$recoveryRule, parseRecoveryRule)
  life <- lapply(types$operatingLife, parseOperatingLife)
  data.table::data.table(
    type = types$type, inUse = types$inUse,
    lifeYears = vapply(life, `[[`, 0L, "years"),
    lifeType = vapply(life, `[[`, "", "newType"),
    recKind = vapply(rec, `[[`, "", "kind"),
    recYears = vapply(rec, `[[`, 0L, "years"),
    recAnchor = vapply(rec, `[[`, "", "anchor"))
}
