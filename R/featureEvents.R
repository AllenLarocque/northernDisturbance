#' Dated feature events as transitions
#'
#' Turns a table of dated events (closures, type replacements, corridor
#' activations) into rows for the transitions table of a
#' `disturbanceFeatures` object, checking the **whole table** first, so a bad
#' row fails at init and not in its own year. Apply the result with
#' [setStatus()] in the **order returned** (year, then `eventRow`), one call
#' per row with its `year`, `status`, `type` and `source`; [statusAt()] then
#' replays it. Appending in another order can fail (for example an activation
#' that needs the type an earlier-dated replacement gives). Even in that order,
#' [setStatus()] checks each call against the partial schedule, so it can refuse
#' a row of a schedule that is valid as a whole (an existing later transition
#' that needs a type a later-added event gives): [applyFeatureEvents()] appends
#' the whole validated schedule at once.
#'
#' `events` has exactly the columns `year`, `action`, `featureID`,
#' `expectType`, `newStatus`, `newType`, `note`, `source` and `evidence`
#' (any order). `featureID` is an exact ID or a prefix ending in `*`.
#' `expectType` is required: the feature's effective type at `year`
#' ([statusAt()]) must equal it, replaying the events in year order, so the
#' effect of earlier rows of the same table counts. Actions:
#' * `setStatus`: `newStatus` (any of [statusLevels()] except `recovered`,
#'   which is derived); `newType` must be empty (the type is carried forward).
#'   One transition per matched feature.
#' * `replaceType`: `newType` (a type of `types`); `newStatus` must be empty
#'   or `inactive`. One transition with status `inactive` and the new type.
#'
#' `*` is reserved in `featureID`: only a trailing `*` after a non-empty
#' prefix is accepted, so exact selection of a feature whose ID contains `*`
#' is not available, and a legal prefix such as `m*` (the prefix `m`) still
#' matches such IDs.
#'
#' `source` is required on every row (where the date comes from); `note` and
#' `evidence` are free text, not used here.
#'
#' Stopped, naming the rows: a missing column, empty or invalid values, an
#' unknown ID, a prefix matching no feature, a year after `end`, a year before
#' the entry (`yearOn`) of a matched feature, one feature matched by two rows in
#' one year (exact and prefix included), an `expectType` that does not hold,
#' and anything [setStatus()] refuses (checked once, on the complete schedule of
#' existing and event transitions, against `types`), and a status that cannot be
#' evaluated in any year of `[start, end]` for the features the events touch
#' (such as a recovery year past 9999): [statusAt()] is run for each of those
#' years at init. Events before `start` are accepted as baseline
#' history. Rows of one year for different features apply in file order.
#'
#' @param x A `disturbanceFeatures` object.
#' @param events A `data.frame` of events (see above), or `NULL` for none.
#' @param types The effective disturbanceTypes registry (see [registry()]).
#' @param start,end The first and last year of the run (single whole years).
#' @return A `data.table` with the columns of [transitionColumns()] and
#'   `eventRow` (the row of `events` each transition comes from), one row per
#'   matched feature, in application order: by year, then by `eventRow`
#'   (file order for different features in one year). Zero rows when there are no events.
#' @export
featureEventsToTransitions <- function(x, events, types, start, end) {
  stopifnot(inherits(x, "disturbanceFeatures"))
  fail <- function(...) stop("featureEvents: ", ..., call. = FALSE)
  x <- upgradeFeatures(x)
  start <- checkYear(start, "featureEvents", "start")
  end <- checkYear(end, "featureEvents", "end")
  if (end < start) fail("end (", end, ") is before start (", start, ")")
  if (!is.data.frame(types) || !all(c("type", "inUse", "metricGroup") %in% names(types))) {
    fail("types must be a disturbanceTypes registry (columns type, inUse, metricGroup)")
  }
  transitionNames <- names(transitionColumns())
  empty <- function() {
    out <- data.table::data.table(featureID = character(), year = integer(),
                                  status = character(), type = character(),
                                  source = character(), eventRow = integer())
    out
  }
  if (is.null(events)) return(empty())
  if (!is.data.frame(events)) fail("events must be a data.frame or NULL")
  need <- c("year", "action", "featureID", "expectType", "newStatus", "newType", "note",
            "source", "evidence")
  if (!setequal(names(events), need) || anyDuplicated(names(events))) {
    fail("columns must be exactly ", paste(need, collapse = ", "), "; got ",
         paste(names(events), collapse = ", "))
  }
  n <- nrow(events)
  if (!n) return(empty())
  ev <- data.table::as.data.table(events)[, need, with = FALSE]
  # CSV readers give empty strings or all-NA logical columns for empty fields.
  for (nm in setdiff(need, "year")) {
    v <- as.character(ev[[nm]])
    v[!is.na(v) & !nzchar(trimws(v))] <- NA_character_
    data.table::set(ev, j = nm, value = v)
  }
  rowsOf <- function(bad) paste(if (sum(bad) == 1L) "row" else "rows", idList(which(bad)))
  if (!is.numeric(events$year)) {
    fail("year must be numeric (whole calendar years), not ", class(events$year)[1])
  }
  yr <- as.numeric(events$year)
  bad <- is.na(yr) | !is.finite(yr) | yr != round(yr) |
    yr < publicYearBounds[1] | yr > publicYearBounds[2]
  if (any(bad)) fail(rowsOf(bad), ": year must be a whole year from ", publicYearBounds[1],
                     " to ", publicYearBounds[2])
  ev$year <- as.integer(yr)
  bad <- is.na(ev$action) | !ev$action %in% c("setStatus", "replaceType")
  if (any(bad)) fail(rowsOf(bad), ": action must be setStatus or replaceType")
  bad <- is.na(ev$featureID)
  if (any(bad)) fail(rowsOf(bad), ": featureID is empty")
  bad <- is.na(ev$expectType)
  if (any(bad)) fail(rowsOf(bad), ": expectType is required (the type the feature must ",
                     "have in that year)")
  bad <- !ev$expectType %in% types$type
  if (any(bad)) fail(rowsOf(bad), ": unknown type in expectType ",
                     idList(ev$expectType[bad]))
  bad <- is.na(ev$source)
  if (any(bad)) fail(rowsOf(bad), ": source is required (where the event comes from)")
  isSet <- ev$action == "setStatus"
  allowed <- setdiff(statusLevels(), "recovered")
  bad <- isSet & (is.na(ev$newStatus) | !ev$newStatus %in% allowed)
  if (any(bad)) {
    fail(rowsOf(bad), ": setStatus needs newStatus, one of ", paste(allowed, collapse = ", "),
         " (recovered is derived by statusAt())")
  }
  bad <- isSet & !is.na(ev$newType)
  if (any(bad)) fail(rowsOf(bad), ": setStatus carries the type forward; newType must be ",
                     "empty (use replaceType to change the type)")
  bad <- !isSet & is.na(ev$newType)
  if (any(bad)) fail(rowsOf(bad), ": replaceType needs newType")
  bad <- !isSet & !is.na(ev$newType) & !ev$newType %in% types$type
  if (any(bad)) fail(rowsOf(bad), ": unknown type in newType ", idList(ev$newType[bad]))
  bad <- !isSet & !is.na(ev$newStatus) & ev$newStatus != "inactive"
  if (any(bad)) fail(rowsOf(bad), ": replaceType makes the feature inactive; newStatus must ",
                     "be empty or inactive")
  bad <- ev$year > end
  if (any(bad)) fail(rowsOf(bad), ": year ", idList(ev$year[bad]),
                     " is after the end of the run (", end, ")")

  # Expand each row to its features: an exact ID, or a prefix ending in `*`.
  ids <- x$attr$featureID
  star <- grepl("*", ev$featureID, fixed = TRUE)
  bad <- star & !grepl("^[^*]+\\*$", ev$featureID)
  if (any(bad)) {
    fail(rowsOf(bad), ": featureID may only be an exact ID or a non-empty prefix ending in ",
         "one *: ", idList(ev$featureID[bad]))
  }
  hits <- lapply(seq_len(n), function(i) {
    if (star[i]) {
      p <- sub("\\*$", "", ev$featureID[i])
      ids[startsWith(ids, p)]
    } else {
      intersect(ev$featureID[i], ids)
    }
  })
  none <- lengths(hits) == 0L
  if (any(none & !star)) {
    fail(rowsOf(none & !star), ": unknown featureID ", idList(ev$featureID[none & !star]))
  }
  if (any(none & star)) {
    fail(rowsOf(none & star), ": the pattern matches no feature: ",
         idList(ev$featureID[none & star]))
  }
  long <- data.table::data.table(
    eventRow = rep(seq_len(n), lengths(hits)), featureID = unlist(hits, use.names = FALSE))
  long$year <- ev$year[long$eventRow]
  long$status <- ifelse(isSet, ev$newStatus, "inactive")[long$eventRow]
  long$type <- ifelse(isSet, NA_character_, ev$newType)[long$eventRow]
  long$source <- ev$source[long$eventRow]
  long$expectType <- ev$expectType[long$eventRow]

  # One feature, one row, one year.
  dup <- duplicated(long, by = c("featureID", "year")) |
    duplicated(long, by = c("featureID", "year"), fromLast = TRUE)
  if (any(dup)) {
    d <- long[dup]
    d <- d[order(d$featureID, d$year, d$eventRow)]
    first <- d[!duplicated(d, by = c("featureID", "year"))]
    msg <- vapply(seq_len(nrow(first)), function(i) {
      r <- d$eventRow[d$featureID == first$featureID[i] & d$year == first$year[i]]
      paste0("rows ", paste(r, collapse = " and "), " both match ", first$featureID[i],
             " in ", first$year[i])
    }, "")
    fail("one feature matched by two rows in one year: ", paste(utils::head(msg, 5L),
                                                                 collapse = "; "))
  }

  # Events before a feature's entry.
  yearOn <- x$attr$yearOn[match(long$featureID, ids)]
  bad <- !is.na(yearOn) & long$year < yearOn
  if (any(bad)) {
    fail(rowsOf(seq_len(n) %in% long$eventRow[bad]), ": a year before the feature's entry ",
         "(yearOn) for ", idList(long$featureID[bad]))
  }

  # Replay in year order (file order within a year). The effective type before
  # the year's own event must be the expected one. It is read with recovery
  # switched off, so a temporary state whose recovery cannot be computed does
  # not stop it (the final schedule is evaluated below). A row identical to a
  # transition already recorded is a retry: a no-op, with no precondition.
  work <- x
  typesNoRecovery <- data.table::copy(data.table::as.data.table(types))
  typesNoRecovery$recoveryRule <- NA_character_
  long <- long[order(long$year, long$eventRow, seq_len(nrow(long)))]
  for (Y in sort(unique(long$year))) {
    cur <- long[long$year == Y]
    isDone <- inTransitions(cur[, transitionNames, with = FALSE], work$transitions)
    chk <- cur[!isDone]
    if (nrow(chk)) {
      eff <- statusAt(work, Y, typesNoRecovery)
      got <- eff$type[match(chk$featureID, eff$featureID)]
      mis <- got != chk$expectType
      if (any(mis)) {
        m <- chk[mis]
        fail(paste0("row ", m$eventRow, ": expectType ", m$expectType, " but ", m$featureID,
                    " is ", got[mis], " in ", Y, collapse = "; "))
      }
      work$transitions <- rbind(work$transitions, chk[, transitionNames, with = FALSE])
    }
  }
  # The transition rules on the complete schedule (existing and events), once.
  rowsTxt <- paste(sort(unique(long$eventRow)), collapse = ", ")
  checkTransitions(work$transitions, work$attr, types = types, fail = function(...) {
    fail("events (rows ", rowsTxt, ") with the existing transitions: ", ...)
  })
  # Every year of the run must be computable for the touched features (a
  # recovery clock started by an event, an existing transition or a derived
  # expiry can run past the year bound).
  touched <- unique(long$featureID)
  sub <- structure(list(attr = work$attr[work$attr$featureID %in% touched],
                        transitions = work$transitions[work$transitions$featureID %in% touched]),
                   class = "disturbanceFeatures")
  for (Y in seq.int(start, end)) {
    tryCatch(statusAt(sub, Y, types), error = function(e) {
      fail("year ", Y, " cannot be evaluated after the events: ", conditionMessage(e))
    })
  }
  out <- long[, c(transitionNames, "eventRow"), with = FALSE]
  out[]
}

#' Apply dated events to a feature set
#'
#' Validates `events` with [featureEventsToTransitions()] and appends the
#' resulting transitions to `x` in one step. The rules were checked on the
#' complete schedule (existing and event transitions together), so, unlike
#' calling [setStatus()] row by row, a schedule that is valid as a whole is
#' never refused for a partial state. Transitions already recorded are not
#' repeated.
#'
#' @inheritParams featureEventsToTransitions
#' @return `x` with the event transitions appended.
#' @export
applyFeatureEvents <- function(x, events, types, start, end) {
  tr <- featureEventsToTransitions(x, events, types, start, end)
  x <- upgradeFeatures(x)
  nm <- names(transitionColumns())
  new <- tr[, nm, with = FALSE]
  new <- new[!inTransitions(new, x$transitions)]
  if (nrow(new)) x$transitions <- rbind(x$transitions, new)
  x
}

# TRUE for each row of `new` that equals a row of `have` in featureID, year,
# status, type and source, column by column; a missing value matches only a
# missing value (never the text "NA"). One matcher for staging and application.
inTransitions <- function(new, have) {
  nm <- names(transitionColumns())
  if (!nrow(new)) return(logical(0))
  if (!nrow(have)) return(rep(FALSE, nrow(new)))
  !is.na(have[, nm, with = FALSE][new[, nm, with = FALSE], on = nm, which = TRUE,
                                  mult = "first", nomatch = NA])
}
