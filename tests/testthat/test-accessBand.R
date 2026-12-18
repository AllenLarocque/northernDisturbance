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
  expect_equal(tab$minKm, c(0, 10))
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

test_that("only the drawn band's global top-rank polygons are promoted; base kept", {
  # Near band: ranks 4, 2, 3 (x = 0, 2, 4 km); far band: ranks 4, 1.
  pot <- potentialAB(c(0, 2000, 4000, 50000, 52000), c(4, 2, 3, 4, 1))
  roads <- roadsAB(-500, "allSeasonRoad")
  w <- weightsAB()
  w$weight[2] <- 0  # the far band can never be drawn
  out <- accessBandDraw(pot, roads, w, seed = streamSeed(1, "accessBand"))
  expect_identical(out$PotentialBase, c(4, 2, 3, 4, 1))
  # The near rank-4 polygon is top; the near rank-2 and rank-3 polygons keep their
  # base ranks, so fallback goes through the ordinary rank order.
  expect_true(out$Potential[1] > max(out$Potential[-1]))
  expect_identical(out$Potential[-1], c(2, 3, 4, 1))
  expect_identical(nrow(out), nrow(pot))
  # A second call starts from PotentialBase, so offsets never stack.
  again <- accessBandDraw(out, roads, w, seed = streamSeed(1, "accessBand"))
  expect_identical(again$Potential, out$Potential)
  expect_identical(again$PotentialBase, out$PotentialBase)
})

test_that("free top-rank ground outside the band comes before lower ranks inside it", {
  # Reviewer's case: the drawn (near) band holds a rank-4 polygon P1 and a rank-1
  # polygon P2; a rank-4 polygon P3 lies outside it. Only P1 is promoted, so if P1
  # is full the generator falls back to P3 (rank 4) before P2 (rank 1).
  pot <- potentialAB(c(0, 2000, 50000), c(4, 1, 4))
  w <- weightsAB()
  w$weight[2] <- 0
  out <- accessBandDraw(pot, roadsAB(-500, "allSeasonRoad"), w, seed = 1L)
  expect_true(out$Potential[1] > out$Potential[3])
  expect_true(out$Potential[3] > out$Potential[2])
  expect_identical(out$Potential[2:3], c(1, 4))
})

test_that("each table row is its own band, even with equal weights", {
  # A is on an all-season road, B on a winter road; both rows weigh 1.
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- rbind(roadsAB(500, "allSeasonRoad"), roadsAB(50500, "winterRoad"))
  w <- weightsAB(roadTypes = "winterRoad|winterRoadTC", minKm = c(0, 10), maxKm = c(10, Inf),
                 weight = c(1, 0), source = "", evidence = "Synthetic test row")
  tab <- accessBandTable(pot, roads, w)
  expect_identical(nrow(tab), 4L)
  near <- tab$minKm == 0
  expect_equal(tab$probability[near], c(0.5, 0.5), tolerance = 1e-3)
  expect_equal(sum(tab$probability[!near]), 0)
  both <- 0L
  nA <- 0L
  for (s in 1:400) {
    out <- accessBandDraw(pot, roads, w, seed = 9L, step = s)
    promoted <- out$Potential > out$PotentialBase
    expect_identical(sum(promoted), 1L)
    nA <- nA + promoted[1]
  }
  expect_gte(nA, stats::qbinom(0.0005, 400, 0.5))
  expect_lte(nA, stats::qbinom(0.9995, 400, 0.5))
})

test_that("a row with no top-rank area is never drawn, whatever its weight", {
  # A (rank 1) on a winter road, B (rank 4) on an all-season road; both rows weigh 1.
  pot <- potentialAB(c(0, 50000), c(1, 4))
  roads <- rbind(roadsAB(500, "winterRoad"), roadsAB(50500, "allSeasonRoad"))
  w <- weightsAB(roadTypes = "winterRoad|winterRoadTC", minKm = c(0, 10), maxKm = c(10, Inf),
                 weight = c(1, 0), source = "", evidence = "Synthetic test row")
  tab <- accessBandTable(pot, roads, w)
  expect_equal(tab$probability[tab$roadTypes == "winterRoad|winterRoadTC"], c(0, 0))
  for (s in 1:30) {
    out <- accessBandDraw(pot, roads, w, seed = 2L, step = s)
    expect_identical(out$Potential[1], 1)
    expect_true(out$Potential[2] > 4)
  }
})

test_that("a polygon's band is the row of largest weight; ties go to the nearer road", {
  # A is 0.5 km from an all-season road and 3 km from a winter road; both rows weigh 1.
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- rbind(roadsAB(-500, "allSeasonRoad"), roadsAB(-3000, "winterRoad"))
  w <- weightsAB(roadTypes = "winterRoad|winterRoadTC", minKm = c(0, 10), maxKm = c(10, Inf),
                 weight = c(1, 0), source = "", evidence = "Synthetic test row")
  b <- accessPolygonBands(pot, roads, w)
  expect_identical(b$roadTypes[1], "allSeasonRoad|highway")
  expect_equal(b$distanceKm[1], 0.5)
  # Swap the distances: the winter road is nearer and wins the tie.
  roads2 <- rbind(roadsAB(-3000, "allSeasonRoad"), roadsAB(-500, "winterRoad"))
  b2 <- accessPolygonBands(pot, roads2, w)
  expect_identical(b2$roadTypes[1], "winterRoad|winterRoadTC")
  # B: no road within 10 km; the all-season far row (0.1) beats the winter far row (0).
  expect_identical(b$roadTypes[2], "allSeasonRoad|highway")
  expect_equal(b$weight, c(1, 0.1))
})

test_that("available area is the union, so overlapping polygons count once", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  dup <- rbind(pot[1], pot)
  base <- accessBandTable(pot, roads, weightsAB())
  twice <- accessBandTable(dup, roads, weightsAB())
  expect_equal(twice$probability, base$probability)
  expect_equal(twice$availableAreaM2, base$availableAreaM2)
})

test_that("extreme but valid weights give finite probabilities; unrepresentable ranks stop", {
  pot <- potentialAB(c(0, 50000), c(4, 4))
  roads <- roadsAB(500, "allSeasonRoad")
  w <- weightsAB()
  w$weight <- c(1e308, 1e307)
  tab <- accessBandTable(pot, roads, w)
  expect_true(all(is.finite(tab$probability)))
  expect_equal(sum(tab$probability), 1)
  expect_equal(tab$probability[1], 10 / 11, tolerance = 1e-3)
  big <- potentialAB(c(0, 50000), c(1e16, 1e16))
  expect_error(accessBandDraw(big, roads, weightsAB(), seed = 1L), "range")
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

  # Each set's last band must end at Inf.
  w <- weightsAB(); w$maxKm[2] <- 50
  expect_error(validateAccessWeights(w), "Inf")
  # Empty types, including a leading or trailing |.
  for (rt in c("allSeasonRoad|highway|", "|allSeasonRoad|highway", "allSeasonRoad||highway")) {
    w <- weightsAB(); w$roadTypes <- rt
    expect_error(validateAccessWeights(w), "empty")
  }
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

test_that("an inactive row's extreme weight never erases a drawable row", {
  # A (rank 4) in the near row of weight 1e-100; B (rank 1) in the far row of
  # weight 1e308, which has no top-rank ground. The near row is drawn every time.
  pot <- potentialAB(c(0, 50000), c(4, 1))
  roads <- roadsAB(500, "allSeasonRoad")
  w <- weightsAB()
  w$weight <- c(1e-100, 1e308)
  tab <- accessBandTable(pot, roads, w)
  expect_equal(tab$availableAreaM2, c(1e6, 0))
  expect_identical(tab$probability, c(1, 0))
  out <- accessBandDraw(pot, roads, w, seed = 1L)
  expect_identical(out$Potential, c(5, 1))
})

test_that("invalid (self-intersecting) polygons are repaired before the union", {
  # A bow-tie (two 0.25 km2 triangles) and a 1 km2 square, both top rank, in one band.
  bowtie <- rbind(c(0, 0), c(1000, 1000), c(1000, 0), c(0, 1000), c(0, 0))
  pot <- terra::vect(list(bowtie, squareAB(2000, 0)), type = "polygons", crs = crsAB)
  pot$Potential <- c(4, 4)
  expect_false(all(terra::is.valid(pot)))
  roads <- roadsAB(1500, "allSeasonRoad")
  tab <- accessBandTable(pot, roads, weightsAB())
  expect_equal(tab$availableAreaM2[1], 1.5e6)
  expect_equal(tab$probability, c(1, 0))
  out <- accessBandDraw(pot, roads, weightsAB(), seed = 1L)
  # The returned layer keeps its own geometry; only Potential changes.
  expect_identical(terra::geom(out), terra::geom(pot))
  expect_identical(out$Potential, c(5, 5))
})
