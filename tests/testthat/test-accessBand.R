# Access-weighted potential seam: accessBandDraw() and its weights table.
# Synthetic geometry only: 1 km squares and straight roads in ESRI:102002.

crsAB <- "ESRI:102002"

# A 1 km square with its lower-left corner at (x, y), in metres.
squareAB <- function(x, y, s = 1000) {
  rbind(c(x, y), c(x + s, y), c(x + s, y + s), c(x, y + s), c(x, y))
}

# Potential polygons: one row per element of xs (metres), all at y = 0.
potentialAB <- function(xs, ranks, base = NULL) {
  v <- terra::vect(lapply(xs, function(x) squareAB(x, 0)), type = "polygons", crs = crsAB)
  v$Potential <- ranks
  if (!is.null(base)) v$PotentialBase <- base
  v
}

# Roads: one vertical line per element of xs (metres), with type `types`.
roadsAB <- function(xs, types) {
  v <- terra::vect(lapply(xs, function(x) rbind(c(x, -5000), c(x, 5000))),
                   type = "lines", crs = crsAB)
  v$type <- types
  v
}

weightsAB <- function(...) {
  base <- data.table::data.table(
    roadTypes = "allSeasonRoad|highway", minKm = c(0, 10), maxKm = c(10, Inf),
    weight = c(1, 0.1), source = "", evidence = "Synthetic test row")
  extra <- list(...)
  if (length(extra)) base <- rbind(base, data.table::as.data.table(extra))
  base
}

test_that("the near band is drawn in proportion to weight x area (about 91 %)", {
  # A sits on the road (0 km); B is 50 km away. Equal areas, equal rank.
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  tab <- accessBandTable(pot, roads, weightsAB())
  expect_equal(tab$weight, c(1, 0.1))
  expect_equal(tab$probability, c(1, 0.1) / 1.1, tolerance = 1e-3)
  seed <- streamSeed(7, "accessBand")
  near <- vapply(1:1000, function(s) {
    out <- accessBandDraw(pot, roads, weightsAB(), seed = seed, step = s)
    out$Potential[1] > out$Potential[2]
  }, logical(1))
  bounds <- stats::qbinom(c(0.0005, 0.9995), 1000, 1 / 1.1)
  expect_gte(sum(near), bounds[1])
  expect_lte(sum(near), bounds[2])
})

test_that("only the highest base rank counts as available area", {
  # Near band holds only a rank-1 polygon (a cancelled permit); the rank-4 claim
  # is far away. The far band is drawn every time.
  pot <- potentialAB(c(0, 50000), c(1, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  tab <- accessBandTable(pot, roads, weightsAB())
  expect_equal(tab$availableAreaM2[tab$weight == 1], 0)
  expect_equal(tab$probability[tab$weight == 0.1], 1)
  seed <- streamSeed(3, "accessBand")
  for (s in 1:50) {
    out <- accessBandDraw(pot, roads, weightsAB(), seed = seed, step = s)
    expect_identical(out$PotentialBase, c(1, 4))
    expect_true(out$Potential[2] > out$Potential[1])
  }
})

test_that("a winter road does not change a band under an all-season-only table", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  allSeason <- roadsAB(500, "allSeasonRoad")
  withWinter <- rbind(allSeason, roadsAB(50500, "winterRoad"))
  expect_equal(accessPolygonWeights(pot, allSeason, weightsAB()), c(1, 0.1))
  expect_equal(accessPolygonWeights(pot, withWinter, weightsAB()), c(1, 0.1))
})

test_that("a new all-season road near B raises B's band weight", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  before <- roadsAB(500, "allSeasonRoad")
  after <- rbind(before, roadsAB(52000, "highway"))  # 1 km east of B
  expect_equal(accessPolygonWeights(pot, before, weightsAB())[2], 0.1)
  expect_equal(accessPolygonWeights(pot, after, weightsAB())[2], 1)
})

test_that("the polygon weight is the largest over road-type sets", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- rbind(roadsAB(500, "allSeasonRoad"), roadsAB(50500, "winterRoad"))
  w <- weightsAB(roadTypes = "winterRoad|winterRoadTC", minKm = c(0, 5), maxKm = c(5, Inf),
                 weight = c(0.5, 0), source = "", evidence = "Synthetic test row")
  expect_equal(accessPolygonWeights(pot, roads, w), c(1, 0.5))
  # No roads at all: every polygon takes the open-ended band of each set.
  expect_equal(accessPolygonWeights(pot, NULL, w), c(0.1, 0.1))
})

test_that("the drawn band is ranked top, order within it preserved, base kept", {
  # Near band: ranks 4, 2, 3 (x = 0, 2, 4 km); far band: ranks 4, 1.
  pot <- potentialAB(c(0, 2000, 4000, 50000, 52000), c(4, 2, 3, 4, 1))
  roads <- roadsAB(-500, "allSeasonRoad")
  w <- weightsAB()
  w$weight[2] <- 0  # the far band can never be drawn
  out <- accessBandDraw(pot, roads, w, seed = streamSeed(1, "accessBand"))
  expect_identical(out$PotentialBase, c(4, 2, 3, 4, 1))
  near <- 1:3
  expect_true(min(out$Potential[near]) > max(out$Potential[-near]))
  expect_identical(order(out$Potential[near]), order(c(4, 2, 3)))
  expect_identical(out$Potential[-near], c(4, 1))
  expect_identical(nrow(out), nrow(pot))
  # A second call starts from PotentialBase, so offsets never stack.
  again <- accessBandDraw(out, roads, w, seed = streamSeed(1, "accessBand"))
  expect_identical(again$Potential, out$Potential)
  expect_identical(again$PotentialBase, out$PotentialBase)
})

test_that("draws are reproducible and leave the caller's random stream alone", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  set.seed(11)
  before <- .Random.seed
  a <- vapply(1:30, function(s) accessBandDraw(pot, roads, weightsAB(), seed = 5L, step = s)$Potential[1],
              numeric(1))
  expect_identical(.Random.seed, before)
  b <- vapply(1:30, function(s) accessBandDraw(pot, roads, weightsAB(), seed = 5L, step = s)$Potential[1],
              numeric(1))
  expect_identical(a, b)
})

test_that("no drawable band leaves the base ranking and says so", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  w <- weightsAB()
  w$weight <- c(0, 0)
  expect_message(out <- accessBandDraw(pot, roadsAB(500, "allSeasonRoad"), w, seed = 1L),
                 "no band")
  expect_identical(out$Potential, c(4, 4))
  expect_identical(out$PotentialBase, c(4, 4))
})

test_that("accessBandDraw checks its layers", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  bad <- pot
  bad$Potential <- c(4, NA)
  expect_error(accessBandDraw(bad, roads, weightsAB(), seed = 1L), "Potential")
  noType <- roads
  noType$type <- NULL
  expect_error(accessBandDraw(pot, noType, weightsAB(), seed = 1L), "type")
  expect_error(accessBandDraw(pot, roads, weightsAB(), seed = NA), "seed")
  expect_error(accessBandDraw(pot, roads, weightsAB(), seed = 1L, step = 0), "step")
})

test_that("validateAccessWeights accepts a good table and rejects bad ones", {
  expect_silent(validateAccessWeights(weightsAB()))
  # Rows may come in any order and type sets in any spelling order.
  w <- weightsAB()[2:1]
  w$roadTypes <- c("highway|allSeasonRoad", "allSeasonRoad|highway")
  expect_silent(validateAccessWeights(w))
  # The last band may end before Inf.
  w <- weightsAB()
  w$maxKm[2] <- 50
  expect_silent(validateAccessWeights(w))

  w <- weightsAB(); w$extra <- 1
  expect_error(validateAccessWeights(w), "columns")
  w <- weightsAB(); w$evidence <- NULL
  expect_error(validateAccessWeights(w), "columns")
  w <- weightsAB(); w$roadTypes[1] <- "allSeasonRoad|notAType"
  expect_error(validateAccessWeights(w), "notAType")
  w <- weightsAB(); w$minKm[1] <- 1
  expect_error(validateAccessWeights(w), "start at 0")
  w <- weightsAB(); w$minKm[2] <- 12
  expect_error(validateAccessWeights(w), "gap")
  w <- weightsAB(); w$minKm[2] <- 8
  expect_error(validateAccessWeights(w), "overlap")
  w <- weightsAB(); w$weight[2] <- -0.1
  expect_error(validateAccessWeights(w), "weight")
  w <- weightsAB(); w$weight[2] <- NA
  expect_error(validateAccessWeights(w), "weight")
  w <- weightsAB(); w$maxKm[1] <- 0
  expect_error(validateAccessWeights(w), "maxKm")
  w <- weightsAB(); w$evidence[1] <- ""
  expect_error(validateAccessWeights(w), "evidence")
  # A road type may belong to one set only.
  w <- weightsAB(roadTypes = "highway|winterRoad", minKm = 0, maxKm = Inf, weight = 0.2,
                 source = "", evidence = "Synthetic test row")
  expect_error(validateAccessWeights(w), "highway")
  expect_error(validateAccessWeights(weightsAB()[0]), "no rows")
})
