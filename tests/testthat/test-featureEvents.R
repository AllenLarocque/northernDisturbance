# featureEventsToTransitions(): dated events validated whole at init.
# Small in-memory fixtures in ESRI:102002; no network.
feCrs <- "ESRI:102002"
feSq <- function(x0, s = 500) {
  sprintf("POLYGON ((%s 0, %s 0, %s %s, %s %s, %s 0))", x0, x0 + s, x0 + s, s, x0, s, x0)
}
# Features of the given IDs, types, statuses and entry years, 100 km apart.
feFeats <- function(id, type, status = "active", yearOn = NA_integer_, origin = "observed") {
  n <- length(id)
  attr <- data.frame(featureID = id, type = type, status = rep(status, length.out = n),
                     yearOn = rep(as.integer(yearOn), length.out = n),
                     yearOff = NA_integer_, origin = origin, source = NA_character_,
                     yearBasis = NA_character_, stringsAsFactors = FALSE)
  g <- terra::vect(vapply(seq_len(n), function(i) feSq((i - 1) * 1e5), ""), crs = feCrs)
  g$featureID <- id
  addFeatures(newFeatures(), attr, g)
}
feEvents <- function(...) {
  rows <- list(...)
  out <- data.frame(year = integer(), action = character(), featureID = character(),
                    expectType = character(), newStatus = character(), newType = character(),
                    note = character(), source = character(), evidence = character(),
                    stringsAsFactors = FALSE)
  for (r in rows) {
    d <- list(year = NA_integer_, action = "setStatus", featureID = NA_character_,
              expectType = NA_character_, newStatus = NA_character_, newType = NA_character_,
              note = NA_character_, source = "test fixture", evidence = NA_character_)
    d[names(r)] <- r
    out <- rbind(out, as.data.frame(d, stringsAsFactors = FALSE))
  }
  out
}
feTypes <- registry("disturbanceTypes")
feApply <- function(x, tr) {
  for (i in seq_len(nrow(tr))) {
    x <- setStatus(x, tr$featureID[i], tr$status[i], tr$year[i], type = tr$type[i],
                   source = tr$source[i], types = feTypes)
  }
  x
}

test_that("replaceType is one inactive transition carrying the new type", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  ev <- feEvents(list(year = 2030L, action = "replaceType", featureID = "m1",
                      expectType = "mineActive", newType = "mineClosed"))
  tr <- featureEventsToTransitions(x, ev, feTypes, start = 2020L, end = 2049L)
  expect_s3_class(tr, "data.table")
  expect_identical(names(tr), c(names(transitionColumns()), "eventRow"))
  expect_identical(nrow(tr), 1L)
  expect_identical(tr$status, "inactive")
  expect_identical(tr$type, "mineClosed")
  expect_identical(tr$year, 2030L)
  expect_identical(tr$source, "test fixture")
  y <- feApply(x, tr)
  expect_identical(statusAt(y, 2029L, feTypes)$type, "mineActive")
  expect_identical(statusAt(y, 2029L, feTypes)$status, "active")
  s30 <- statusAt(y, 2030L, feTypes)
  expect_identical(c(s30$type, s30$status), c("mineClosed", "inactive"))
})

test_that("a prefix expands to every matching feature; proposed until the activation year", {
  ids <- c(paste0("corridorHistorical2021:MVH:", 1:3), "corridorHistorical2021:ASC:1")
  x <- feFeats(ids, "allSeasonRoad", status = "proposed")
  ev <- feEvents(list(year = 2030L, featureID = "corridorHistorical2021:MVH:*",
                      expectType = "allSeasonRoad", newStatus = "active"))
  tr <- featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L)
  expect_identical(sort(tr$featureID), sort(ids[1:3]))
  expect_true(all(tr$status == "active" & is.na(tr$type) & tr$eventRow == 1L))
  y <- feApply(x, tr)
  expect_true(all(statusAt(y, 2029L, feTypes)$status == "proposed"))
  s <- statusAt(y, 2030L, feTypes)
  expect_identical(s$status, c("active", "active", "active", "proposed"))
})

test_that("an expectType that does not match stops at init, naming the row", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  ev <- feEvents(list(year = 2045L, featureID = "m1", expectType = "allSeasonRoad",
                      newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L),
               "row 1.*expectType allSeasonRoad.*mineActive")
})

test_that("expectType replays earlier rows of the same table, in year order", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  # Written out of year order on purpose.
  ok <- feEvents(
    list(year = 2040L, featureID = "m1", expectType = "mineClosed", newStatus = "removed"),
    list(year = 2030L, action = "replaceType", featureID = "m1", expectType = "mineActive",
         newType = "mineClosed"))
  tr <- featureEventsToTransitions(x, ok, feTypes, 2020L, 2049L)
  expect_identical(tr$year, c(2030L, 2040L))  # application order: year, then row
  expect_identical(tr$eventRow, c(2L, 1L))
  stale <- ok
  stale$expectType[1] <- "mineActive"  # the 2030 row already closed it
  expect_error(featureEventsToTransitions(x, stale, feTypes, 2020L, 2049L),
               "row 1.*expectType mineActive.*mineClosed")
})

test_that("unknown IDs and patterns matching nothing stop at init", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  bad <- feEvents(list(year = 2045L, featureID = "nope", expectType = "mineActive",
                       newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, bad, feTypes, 2020L, 2049L),
               "unknown featureID.*nope")
  pat <- feEvents(list(year = 2045L, featureID = "zz:*", expectType = "mineActive",
                       newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, pat, feTypes, 2020L, 2049L),
               "matches no feature.*zz:\\*")
  expect_error(featureEventsToTransitions(x, feEvents(list(
    year = 2045L, featureID = "*", expectType = "mineActive", newStatus = "inactive")),
    feTypes, 2020L, 2049L), "prefix")
})

test_that("one feature matched by two rows in one year stops, exact and prefix included", {
  x <- feFeats(c("c:1", "c:2"), "allSeasonRoad", status = "proposed")
  ev <- feEvents(
    list(year = 2030L, featureID = "c:*", expectType = "allSeasonRoad", newStatus = "active"),
    list(year = 2030L, featureID = "c:2", expectType = "allSeasonRoad", newStatus = "active"))
  expect_error(featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L),
               "rows 1 and 2.*c:2.*2030")
  # Different features in one year apply in file order.
  ok <- feEvents(
    list(year = 2030L, featureID = "c:2", expectType = "allSeasonRoad", newStatus = "active"),
    list(year = 2030L, featureID = "c:1", expectType = "allSeasonRoad", newStatus = "active"))
  expect_identical(featureEventsToTransitions(x, ok, feTypes, 2020L, 2049L)$featureID,
                   c("c:2", "c:1"))
  # The same feature in different years is fine.
  two <- feEvents(
    list(year = 2030L, featureID = "c:1", expectType = "allSeasonRoad", newStatus = "active"),
    list(year = 2035L, featureID = "c:1", expectType = "allSeasonRoad", newStatus = "inactive"))
  expect_identical(nrow(featureEventsToTransitions(x, two, feTypes, 2020L, 2049L)), 2L)
})

test_that("years: after the end stops; before the start is baseline history after entry", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  late <- feEvents(list(year = 2050L, featureID = "m1", expectType = "mineActive",
                        newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, late, feTypes, 2020L, 2049L), "2050.*2049")
  hist <- feEvents(list(year = 2010L, featureID = "m1", expectType = "mineActive",
                        newStatus = "inactive"))
  expect_identical(featureEventsToTransitions(x, hist, feTypes, 2020L, 2049L)$year, 2010L)
  early <- feEvents(list(year = 1990L, featureID = "m1", expectType = "mineActive",
                         newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, early, feTypes, 2020L, 2049L),
               "row 1.*before the feature's entry")
})

test_that("the table itself is validated: columns, actions, statuses, types, source", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  base <- list(year = 2030L, featureID = "m1", expectType = "mineActive",
               newStatus = "inactive")
  run <- function(ev) featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L)
  expect_error(run(feEvents(base)[, -1]), "columns.*year")
  expect_error(run(feEvents(modifyList(base, list(action = "delete")))), "action")
  expect_error(run(feEvents(modifyList(base, list(newStatus = "recovered")))), "recovered")
  expect_error(run(feEvents(modifyList(base, list(newStatus = NA_character_)))),
               "newStatus")
  expect_error(run(feEvents(modifyList(base, list(newType = "mineClosed")))), "newType")
  expect_error(run(feEvents(modifyList(base, list(expectType = NA_character_)))),
               "expectType")
  expect_error(run(feEvents(modifyList(base, list(source = NA_character_)))), "source")
  expect_error(run(feEvents(modifyList(base, list(year = NA_integer_)))), "year")
  rt <- list(year = 2030L, action = "replaceType", featureID = "m1",
             expectType = "mineActive")
  expect_error(run(feEvents(rt)), "newType")
  expect_error(run(feEvents(modifyList(rt, list(newType = "notAType")))), "unknown type")
  expect_error(run(feEvents(modifyList(rt, list(newType = "mineClosed",
                                                newStatus = "active")))), "newStatus")
})

test_that("setStatus validation applies: active into an inUse FALSE type needs a type", {
  x <- feFeats("m1", "mineClosed", yearOn = 2000L)
  ev <- feEvents(list(year = 2030L, featureID = "m1", expectType = "mineClosed",
                      newStatus = "active"))
  expect_error(featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L), "inUse|type")
})

test_that("no events gives an empty transitions table", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  for (ev in list(NULL, feEvents())) {
    tr <- featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L)
    expect_identical(nrow(tr), 0L)
    expect_identical(names(tr), c(names(transitionColumns()), "eventRow"))
  }
})

test_that("the output applies through setStatus() in returned order (year, then row)", {
  x <- feFeats("m1", "mineClosed", yearOn = 2000L)
  ev <- feEvents(
    list(year = 2040L, featureID = "m1", expectType = "mineActive", newStatus = "active"),
    list(year = 2030L, action = "replaceType", featureID = "m1", expectType = "mineClosed",
         newType = "mineActive"))
  tr <- featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L)
  expect_identical(tr$eventRow, c(2L, 1L))
  y <- feApply(x, tr)
  expect_identical(statusAt(y, 2029L, feTypes)$type, "mineClosed")
  expect_identical(statusAt(y, 2030L, feTypes)$type, "mineActive")
  expect_identical(statusAt(y, 2040L, feTypes)$status, "active")
})

test_that("year must be numeric and whole: factor, logical and character stop", {
  x <- feFeats("m1", "mineActive")
  mk <- function(yr) {
    ev <- feEvents(list(year = 2050L, featureID = "m1", expectType = "mineActive",
                        newStatus = "inactive"))
    ev$year <- yr
    ev
  }
  run <- function(ev) featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L)
  expect_error(run(mk(factor("2050"))), "year must be numeric")
  expect_error(run(mk(TRUE)), "year must be numeric")
  expect_error(run(mk("2050")), "year must be numeric")
  expect_error(run(mk(2030.5)), "whole year")
  expect_identical(run(mk(2030))$year, 2030L)
})

test_that("transition rules are checked on the complete schedule, with existing transitions", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  x <- setStatus(x, "m1", "active", 2050L, source = "existing", types = feTypes)
  ev <- feEvents(
    list(year = 2030L, action = "replaceType", featureID = "m1", expectType = "mineActive",
         newType = "mineClosed"),
    list(year = 2040L, action = "replaceType", featureID = "m1", expectType = "mineClosed",
         newType = "mineActive"))
  tr <- featureEventsToTransitions(x, ev, feTypes, 2020L, 2060L)
  # setStatus() row by row checks each call against a partial schedule and
  # refuses the 2030 row; applyFeatureEvents() appends the validated whole.
  expect_error(feApply(x, tr), "needs type")
  y <- applyFeatureEvents(x, ev, feTypes, 2020L, 2060L)
  expect_identical(nrow(y$transitions), 3L)
  expect_identical(statusAt(y, 2030L, feTypes)$type, "mineClosed")
  expect_identical(statusAt(y, 2040L, feTypes)$type, "mineActive")
  expect_identical(statusAt(y, 2050L, feTypes)$status, "active")
  # A real conflict with an existing transition still stops.
  bad <- feEvents(list(year = 2050L, featureID = "m1", expectType = "mineActive",
                       newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, bad, feTypes, 2020L, 2060L), "same year|one year")
})

test_that("the state after the events is evaluated at init (recovery year bound)", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  tp <- registry("disturbanceTypes", data.frame(type = "mineClosed",
                                               recoveryRule = "fixedAge:20@closed",
                                               stringsAsFactors = FALSE))
  ev <- feEvents(list(year = 9990L, action = "replaceType", featureID = "m1",
                      expectType = "mineActive", newType = "mineClosed"))
  expect_error(featureEventsToTransitions(x, ev, tp, 2020L, 9999L), "recovery year")
})

test_that("a feature ID containing * cannot be selected exactly", {
  x <- feFeats("m*1", "mineActive", yearOn = 2000L)
  ev <- feEvents(list(year = 2030L, featureID = "m*1", expectType = "mineActive",
                      newStatus = "inactive"))
  expect_error(featureEventsToTransitions(x, ev, feTypes, 2020L, 2049L), "ending in one \\*")
})

test_that("an identical retry is a no-op: replacement, expiry reactivation, mixed prefix", {
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  ev <- feEvents(list(year = 2030L, action = "replaceType", featureID = "m1",
                      expectType = "mineActive", newType = "mineClosed"))
  y <- applyFeatureEvents(x, ev, feTypes, 2020L, 2049L)
  y2 <- applyFeatureEvents(y, ev, feTypes, 2020L, 2049L)
  expect_identical(nrow(y2$transitions), 1L)
  # Status-only reactivation in the simulated expiry year (takes back the type).
  tp <- registry("disturbanceTypes", data.frame(type = "mineActive",
                                               operatingLife = "fixedLife:10>mineClosed",
                                               stringsAsFactors = FALSE))
  s <- feFeats("m1", "mineActive", yearOn = 2000L, origin = "simulated")
  re <- feEvents(list(year = 2010L, featureID = "m1", expectType = "mineClosed",
                      newStatus = "active"))
  r1 <- applyFeatureEvents(s, re, tp, 2005L, 2049L)
  r2 <- applyFeatureEvents(r1, re, tp, 2005L, 2049L)
  expect_identical(nrow(r2$transitions), 1L)
  # Prefix retry: some matches already applied, some new.
  p <- feFeats(c("c:1", "c:2", "c:3"), "mineActive", yearOn = 2000L)
  p <- setStatus(p, "c:1", "inactive", 2030L, type = "mineClosed", source = "test fixture",
                 types = feTypes)
  pe <- feEvents(list(year = 2030L, action = "replaceType", featureID = "c:*",
                      expectType = "mineActive", newType = "mineClosed"))
  expect_error(applyFeatureEvents(p, feEvents(list(
    year = 2030L, action = "replaceType", featureID = "c:*", expectType = "mineActive",
    newType = "mineClosed", source = "other")), feTypes, 2020L, 2049L), "expectType")
  p2 <- applyFeatureEvents(p, pe, feTypes, 2020L, 2049L)
  expect_identical(nrow(p2$transitions), 3L)
})

# A proposed simulated mineActive that closes ten years after entry, into a
# mineClosed type whose recovery clock starts at closure.
feExpiryTypes <- function() {
  registry("disturbanceTypes", data.frame(
    type = c("mineActive", "mineClosed"),
    operatingLife = c("fixedLife:10>mineClosed", NA),
    recoveryRule = c(NA, "fixedAge:20@closed"), stringsAsFactors = FALSE))
}

test_that("every year of the run is evaluated for the touched features", {
  # Existing activation in 9990 starts a yearOn clock after a 9980 replacement.
  tp <- registry("disturbanceTypes", data.frame(type = "mineActive",
                                               recoveryRule = "fixedAge:20@yearOn",
                                               stringsAsFactors = FALSE))
  x <- feFeats("r1", "allSeasonRoad", status = "proposed")
  x <- setStatus(x, "r1", "active", 9990L, source = "existing", types = tp)
  ev <- feEvents(list(year = 9980L, action = "replaceType", featureID = "r1",
                      expectType = "allSeasonRoad", newType = "mineActive"))
  expect_error(applyFeatureEvents(x, ev, tp, 9970L, 9999L), "9990.*r1|r1.*9990|recovery year")
  # A derived expiry in 9990 starts the closed clock.
  tx <- feExpiryTypes()
  s <- feFeats("m1", "mineActive", status = "proposed", origin = "simulated")
  act <- feEvents(list(year = 9980L, featureID = "m1", expectType = "mineActive",
                       newStatus = "active"))
  expect_error(applyFeatureEvents(s, act, tx, 9970L, 9999L), "9990")
  # A removal in the expiry year repairs the state (and the pre-event type is
  # read without needing recovery to be computable).
  rm <- rbind(act, feEvents(list(year = 9990L, featureID = "m1", expectType = "mineClosed",
                                 newStatus = "removed")))
  y <- applyFeatureEvents(s, rm, tx, 9970L, 9999L)
  expect_identical(statusAt(y, 9990L, tx)$status, "removed")
})

test_that("a missing type and the literal type name NA are different transitions", {
  base <- registry("disturbanceTypes")
  row <- base[base$type == "mineClosed", ]
  row$type <- "NA"
  tNA <- rbind(base, row)
  x <- feFeats("m1", "mineActive", yearOn = 2000L)
  x <- setStatus(x, "m1", "inactive", 2030L, source = "test fixture", types = tNA)
  rep <- function(expect) feEvents(list(year = 2030L, action = "replaceType",
                                        featureID = "m1", expectType = expect, newType = "NA"))
  # Right precondition: not a retry, so it reaches the same-year conflict check.
  expect_error(applyFeatureEvents(x, rep("mineActive"), tNA, 2020L, 2049L),
               "two different transitions of one feature in one year")
  # Wrong precondition: not a retry, so the precondition stops it first.
  expect_error(applyFeatureEvents(x, rep("mineClosed"), tNA, 2020L, 2049L),
               "expectType mineClosed but m1 is mineActive")
})
