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
#'   otherwise. An explicit `active` with no type, in the expiry year or later,
#'   while the feature still has the type the expiry gave it, takes back the
#'   type it had before the expiry (the expiry is cancelled). Then a feature
#'   whose type has `inUse` `FALSE` (closed by definition, such as
#'   `mineClosed`) reads `inactive` where it would be `active`.
#' * **entryYear**: `yearOn`; for a feature loaded `proposed` or `authorized`,
#'   the first year (at or before `Y`) a transition made it effectively
#'   `active` (after the `inUse` rule). The operating-life expiry counts from
#'   it.
#' * **closedYear**: an observed or scheduled closure year only: the year of
#'   the latest change from `active` to `inactive` at or before `Y` (an
#'   explicit transition, an operating-life expiry, or a type transition into an
#'   `inUse = FALSE` type). A later return to `active` clears it, and the clock
#'   restarts at the next closure. A feature with no such change (loaded
#'   `inactive`, or loaded as an `inUse = FALSE` type) has an unknown closure
#'   year: `NA`. `yearOn` is never used as a closure year.
#' * **recovery**: for a present `active` or `inactive` feature whose effective
#'   type has a recovery rule ([parseRecoveryRule()]), the clock starts at
#'   `entryYear` (`@yearOn`) or `closedYear` (`@closed`), but never before the
#'   year the effective type began (a type transition). Under `@yearOn`, an
#'   explicit `active` transition once the feature reads recovered (in or after
#'   `recoveredYear`, such as a re-cut line) restarts the clock from that year.
#'   `recoveredYear` is the clock start plus N, and the status is `recovered`
#'   from then on; a `recoveredYear` after 9999 stops the call, naming the
#'   features. `recovery` is the fraction (fixedAge: 0, then 1; linear: in
#'   proportion); a feature that reads `recovered` without a running clock
#'   (loaded recovered) has 1.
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

  # Entry: yearOn, or, for a feature loaded as planned, the first year (at or
  # before Y) an explicit transition made it effectively active (after the
  # inUse adjustment). Expiries come after entry, so they cannot change it.
  trY <- tr[tr$year <= Y]
  planned <- status %in% c("proposed", "authorized")
  entry <- a$yearOn
  entry[planned] <- NA_integer_
  ev <- data.table::data.table(featureID = trY$featureID, year = trY$year,
                               status = trY$status, type = trY$type, ord = 1L)
  if (any(planned) && nrow(ev)) {
    pe <- ev[ev$featureID %in% fid[planned]]
    if (nrow(pe)) {
      rp <- replayEvents(pe, fid, status, type, tt)
      entry[rp$f] <- rp$firstActive
    }
  }

  # Operating-life expiries (ord 0, so an explicit transition in the same year
  # comes after).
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

  typeStart <- rep(NA_integer_, n)
  if (nrow(ev)) {
    rp <- replayEvents(ev, fid, status, type, tt)
    status[rp$f] <- rp$status
    type[rp$f] <- rp$type
    closedYear[rp$f] <- rp$closedYear
    typeStart[rp$f] <- rp$typeStart
  }
  ti <- match(type, tt$type)
  status[status == "active" & !tt$inUse[ti]] <- "inactive"

  # Recovery from the effective type's rule. The clock starts at the anchor
  # year (entry or closure), never before the effective type began.
  kind <- tt$recKind[ti]
  N <- tt$recYears[ti]
  anchor <- tt$recAnchor[ti]
  start <- rep(NA_integer_, n)
  start[anchor %in% "yearOn"] <- entry[anchor %in% "yearOn"]
  start[anchor %in% "closed"] <- closedYear[anchor %in% "closed"]
  later <- !is.na(start) & !is.na(typeStart) & typeStart > start
  start[later] <- typeStart[later]
  # An explicit activation once a @yearOn feature reads recovered (a re-cut)
  # restarts its clock from that year; repeated re-cuts each restart it.
  yo <- which(anchor %in% "yearOn" & !is.na(start))
  if (length(yo) && nrow(trY)) {
    act <- trY[trY$status == "active" & trY$featureID %in% fid[yo]]
    if (nrow(act)) {
      act <- act[order(act$year)]
      af <- match(act$featureID, fid)
      repeat {
        restart <- act$year >= start[af] + N[af] & act$year > start[af]
        if (!any(restart)) break
        hit <- act[restart]
        hit <- hit[!duplicated(hit$featureID)]
        start[match(hit$featureID, fid)] <- hit$year
      }
    }
  }
  applies <- present & kind != "none" & status %in% c("active", "inactive")
  known <- applies & !is.na(start)
  recoveredYear <- rep(NA_integer_, n)
  recoveredYear[known] <- start[known] + N[known]
  beyond <- known & recoveredYear > publicYearBounds[2]
  if (any(beyond)) {
    stop("statusAt: recovery year after ", publicYearBounds[2], " (clock start + N) for ",
         sum(beyond), " features: ", idList(fid[beyond]), "; years are bounded to ",
         publicYearBounds[1], "-", publicYearBounds[2], call. = FALSE)
  }
  recovery <- rep(NA_real_, n)
  fx <- known & kind == "fixedAge"
  recovery[fx] <- as.numeric(Y >= recoveredYear[fx])
  ln <- known & kind == "linear"
  recovery[ln] <- pmin(1, pmax(0, (Y - start[ln]) / N[ln]))
  status[known & recoveredYear <= Y] <- "recovered"
  # A feature loaded (or still) recovered without a running clock is fully
  # recovered.
  recovery[present & status == "recovered" & is.na(recovery)] <- 1
  clockStarted <- rep(NA, n)
  clockStarted[known] <- TRUE
  clockStarted[applies & is.na(start) & !(anchor %in% "closed" & status == "active")] <- FALSE

  data.table::data.table(featureID = fid, present = present, status = status, type = type,
                         entryYear = as.integer(entry), closedYear = closedYear,
                         recovery = recovery, recoveredYear = recoveredYear,
                         clockStarted = clockStarted)
}

# Replays the dated events `ev` (featureID, year, status, type, ord: -1
# baseline, 0 expiry, 1 explicit) over the baseline status and type of the
# features they name. Returns, per feature with events (f = row in attr):
# status (after the inUse adjustment), type, closedYear, typeStart (the year
# the effective type began, NA if it is the baseline type) and firstActive
# (the first event year at which it is effectively active, NA if none).
# A status-only explicit activation whose current type came from an expiry
# takes back the type before the expiry (the expiry is cancelled).
replayEvents <- function(ev, fid, status, type, tt) {
  ev <- data.table::copy(ev)
  data.table::set(ev, j = "fi", value = match(ev$featureID, fid))
  u <- unique(ev$fi)
  rp <- rbind(data.table::data.table(featureID = fid[u], year = 0L, status = status[u],
                                     type = type[u], ord = -1L, fi = u), ev)
  data.table::setorderv(rp, c("fi", "year", "ord"))
  r <- seq_len(nrow(rp))
  # Every baseline row has a type, so carrying the last non-NA type forward
  # never crosses features.
  locf <- function(tp) data.table::nafill(ifelse(is.na(tp), NA_integer_, r), type = "locf")
  ti <- locf(rp$type)
  revert <- rp$ord == 1L & is.na(rp$type) & rp$status == "active" & rp$ord[ti] == 0L
  # A revert in the expiry year itself: the type never changed, so neither the
  # expiry row nor the revert row starts a new type (no clock moves).
  sameYear <- which(revert)[rp$year[revert] == rp$year[ti[revert]]]
  noChange <- c(sameYear, ti[sameYear])
  if (any(revert)) {
    tp <- rp$type
    tp[revert] <- rp$type[ti[ti[revert] - 1L]]
    data.table::set(rp, j = "type", value = tp)
    ti <- locf(rp$type)
  }
  eff <- rp$type[ti]
  adj <- rp$status
  adj[adj == "active" & !tt$inUse[match(eff, tt$type)]] <- "inactive"
  first <- !duplicated(rp$fi)
  prev <- c(NA_character_, adj[-length(adj)])
  prev[first] <- NA_character_
  prevType <- c(NA_character_, eff[-length(eff)])
  closure <- prev %in% "active" & adj == "inactive"
  changed <- !first & eff != prevType
  changed[noChange] <- FALSE
  # Per feature (rows are contiguous): the last row, and the last or first row
  # of a kind (a running maximum or minimum of row numbers, ignored when it
  # belongs to another feature).
  last <- which(!duplicated(rp$fi, fromLast = TRUE))
  gs <- which(first)
  lastOf <- function(cond) {
    v <- cummax(ifelse(cond, r, 0L))[last]
    v[v < gs] <- 0L
    v
  }
  la <- lastOf(adj == "active")
  lc <- lastOf(closure)
  lt <- lastOf(changed)
  fa <- rev(cummin(rev(ifelse(!first & adj == "active", r, .Machine$integer.max))))[gs]
  fa[fa > last] <- 0L
  yr <- function(i) ifelse(i > 0L, rp$year[pmax(i, 1L)], NA_integer_)
  list(f = rp$fi[last], status = adj[last], type = eff[last],
       closedYear = ifelse(lc > la, yr(lc), NA_integer_),
       typeStart = yr(lt), firstActive = yr(fa))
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
