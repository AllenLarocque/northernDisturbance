# Small in-memory fixtures in ESRI:102002; no network.
crs <- "ESRI:102002"
sq <- function(x0, y0 = 0, s = 500) {
  sprintf("POLYGON ((%s %s, %s %s, %s %s, %s %s, %s %s))", x0, y0, x0 + s, y0,
          x0 + s, y0 + s, x0, y0 + s, x0, y0)
}
# A disturbanceFeatures object from WKT and attribute columns.
feats <- function(wkt, type, status = "active", x = newFeatures(), ...) {
  n <- length(wkt)
  id <- paste0("f", nrow(x$attr) + seq_len(n))
  attr <- data.frame(featureID = id, type = type,
                     status = rep(status, length.out = n), ...)
  g <- terra::vect(wkt, crs = crs)
  g$featureID <- id
  addFeatures(x, attr, g)
}
ov <- function(featureID, zoiM, priority = NA_real_, framework = "bathurstCLDF",
               variant = "plan") {
  data.frame(featureID = featureID, framework = framework, variant = variant,
             zoiM = zoiM, priority = priority, source = NA_character_,
             evidence = "test")
}
area <- function(v) sum(terra::expanse(v, unit = "m", transform = FALSE))
bi <- function(x, overrides = NULL, year = 2020L, ...) {
  buildInfluence(x, overrides = overrides, framework = "bathurstCLDF",
                 variant = "plan", year = year, ...)
}
q <- 30L # buildInfluence default quadsegs

test_that("featuresAtYear keeps features on the landscape in the year", {
  # f6 comes on in the year itself and is kept; f5 goes off in it and is not.
  x <- feats(c(sq(0), sq(1000), sq(2000), sq(3000), sq(4000), sq(5000)),
             type = "settlement",
             yearOn = c(2020L, 2000L, 2000L, NA, 2019L, 2019L),
             yearOff = c(NA, 2018L, 2021L, NA, 2019L, NA))
  out <- featuresAtYear(x, 2019)
  expect_s3_class(out, "disturbanceFeatures")
  expect_setequal(out$attr$featureID, c("f3", "f4", "f6"))
  expect_setequal(out$polygons$featureID, c("f3", "f4", "f6"))
  expect_error(featuresAtYear(x, 2019.5), "whole year")
  expect_error(featuresAtYear(x, c(2019, 2020)), "whole year")
})

test_that("overlapping zones: total is the union; overlap goes to the lower priority", {
  # settlement (priority 1, 15 km) and mineActive (priority 2, 14 km), 20 km apart.
  x <- feats(c(sq(0), sq(20000)), type = c("settlement", "mineActive"))
  out <- bi(x)
  expect_identical(names(out), c("type", "priority", "zoiUsedM", "area_m2"))
  expect_identical(out$type, c("settlement", "mineActive"))
  expect_equal(out$priority, c(1, 2))
  expect_equal(out$zoiUsedM, c(15000, 14000))
  expect_true(terra::same.crs(out, crs))
  b1 <- terra::buffer(terra::vect(sq(0), crs = crs), 15000, quadsegs = q)
  b2 <- terra::buffer(terra::vect(sq(20000), crs = crs), 14000, quadsegs = q)
  union <- terra::aggregate(rbind(b1, b2))
  expect_equal(sum(out$area_m2), area(union), tolerance = 1e-6)
  expect_equal(out$area_m2, terra::expanse(out, unit = "m", transform = FALSE))
  # The whole settlement zone is kept; mineActive loses the overlap.
  expect_equal(out$area_m2[1], area(b1), tolerance = 1e-6)
  expect_equal(out$area_m2[2], area(terra::erase(b2, b1)), tolerance = 1e-6)
  expect_lt(out$area_m2[2], area(b2))
  # Disjoint across types.
  expect_equal(area(terra::aggregate(out)), sum(out$area_m2), tolerance = 1e-6)
})

test_that("equal priorities are broken by type name", {
  # industrial and culvert both have priority 16 and a 1 km zone.
  x <- feats(c(sq(0), sq(1500)), type = c("industrial", "culvert"))
  out <- bi(x)
  expect_identical(out$type, c("culvert", "industrial"))
  b <- terra::buffer(terra::vect(sq(1500), crs = crs), 1000, quadsegs = q)
  expect_equal(out$area_m2[1], area(b), tolerance = 1e-6)
})

test_that("features of non-counting status contribute nothing", {
  x <- feats(c(sq(0), sq(40000)), type = "settlement",
             status = c("proposed", "active"))
  out <- bi(x)
  b <- terra::buffer(terra::vect(sq(40000), crs = crs), 15000, quadsegs = q)
  expect_equal(sum(out$area_m2), area(b), tolerance = 1e-6)
  only <- bi(queryFeatures(x, status = "proposed", year = 2020L))
  expect_equal(nrow(only), 0)
})

test_that("a zone of 0 or NA contributes the footprint only, with no default buffer", {
  x <- feats(sq(0), type = "settlement")
  out <- bi(x, overrides = ov("f1", 0))
  expect_equal(out$area_m2, 500 * 500)
  expect_equal(out$zoiUsedM, 15000) # the rule's value, not the override's
  rules <- registry("zoiRules", overrides = data.frame(
    type = "settlement", framework = "bathurstCLDF", variant = "plan",
    zoiM = NA_real_, zoiMaxM = NA_real_, priority = NA_real_,
    countsStatus = "active", source = NA_character_, evidence = "test"))
  out <- bi(x, rules = rules)
  expect_equal(out$area_m2, 500 * 500)
  expect_true(is.na(out$priority))
})

test_that("an override zone of 2000 m beats a rule of 5000 m", {
  x <- feats(sq(0), type = "mineralExploration")
  out <- bi(x, overrides = ov("f1", 2000))
  b <- terra::buffer(terra::vect(sq(0), crs = crs), 2000, quadsegs = q)
  expect_equal(out$area_m2, area(b), tolerance = 1e-6)
  expect_equal(out$zoiUsedM, 5000)
})

test_that("an override for another framework or variant is ignored", {
  x <- feats(sq(0), type = "mineralExploration")
  o <- rbind(ov("f1", 0, framework = "otherFramework"),
             ov("f1", 100, variant = "otherVariant"))
  out <- bi(x, overrides = o)
  b <- terra::buffer(terra::vect(sq(0), crs = crs), 5000, quadsegs = q)
  expect_equal(out$area_m2, area(b), tolerance = 1e-6)
})

test_that("overrides of features not in x (filtered out by year) are ignored", {
  x <- feats(c(sq(0), sq(1000)), type = "settlement", yearOn = c(2000L, 2030L))
  o <- ov(c("f1", "f2"), c(0, 0))
  out <- bi(featuresAtYear(x, 2019), overrides = o)
  expect_equal(out$area_m2, 500 * 500)
  # The whole object with the year gives the same: f2 is not there in 2019.
  expect_equal(bi(x, overrides = o, year = 2019L)$area_m2, 500 * 500)
})

test_that("lines are buffered by half their width, or half the type default", {
  # highway: defaultWidthM 60.
  # Different lengths, so swapping the two widths would change the total.
  line <- "LINESTRING (0 0, 1000 0)"
  line2 <- "LINESTRING (0 5000, 2500 5000)"
  x <- feats(c(line, line2), type = "highway", widthM = c(20, NA))
  out <- bi(x, overrides = ov(c("f1", "f2"), c(0, 0)))
  l1 <- terra::vect(line, crs = crs)
  l2 <- terra::vect(line2, crs = crs)
  swapped <- area(terra::buffer(l1, 30, quadsegs = q)) +
    area(terra::buffer(l2, 10, quadsegs = q))
  expect_gt(abs(out$area_m2 - swapped), 1000)
  expect_equal(out$area_m2, area(terra::buffer(l1, 10, quadsegs = q)) +
                 area(terra::buffer(l2, 30, quadsegs = q)), tolerance = 1e-6)
  # With a zone: the zone is the footprint buffered by the zone width.
  out <- bi(feats(line, type = "highway", widthM = 20))
  expect_equal(out$area_m2, area(terra::buffer(l1, 5010, quadsegs = q)),
               tolerance = 1e-6)
})

test_that("points are buffered by half the type default width", {
  x <- feats("POINT (0 0)", type = "highway")
  out <- bi(x, overrides = ov("f1", 0))
  expect_equal(out$area_m2, area(terra::buffer(terra::vect("POINT (0 0)", crs = crs),
                                               30, quadsegs = q)), tolerance = 1e-6)
})

test_that("a line or point with no width and no type default stops, naming the type", {
  x <- feats("LINESTRING (0 0, 1000 0)", type = "settlement")
  expect_error(bi(x), "no width.*settlement")
  x <- feats("POINT (0 0)", type = "camp")
  expect_error(bi(x), "no width.*camp")
  x <- feats("LINESTRING (0 0, 1000 0)", type = "settlement", widthM = 0)
  expect_error(bi(x), "no width.*settlement")
})

test_that("lines, polygons and points are combined per type", {
  x <- feats(sq(50000), type = "settlement")
  x <- feats("LINESTRING (0 3000, 1000 3000)", type = "highway", x = x, widthM = 20)
  x <- feats("POINT (0 0)", type = "highway", x = x)
  out <- bi(x)
  expect_setequal(out$type, c("settlement", "highway"))
  expect_equal(nrow(out), 2)
})

test_that("a type wholly inside a higher-priority zone is dropped", {
  x <- feats(c(sq(0), sq(0)), type = c("settlement", "mineActive"))
  out <- bi(x)
  expect_identical(out$type, "settlement")
})

test_that("an empty input gives a 0-row result with the columns and CRS", {
  for (x in list(newFeatures(),
                 feats(sq(0), type = "settlement", status = "removed"))) {
    out <- bi(x)
    expect_s4_class(out, "SpatVector")
    expect_equal(nrow(out), 0)
    expect_identical(names(out), c("type", "priority", "zoiUsedM", "area_m2"))
    expect_true(terra::same.crs(out, crs))
  }
})

test_that("geometry not in ESRI:102002 stops", {
  x <- feats(sq(0), type = "settlement")
  g <- x$polygons
  terra::crs(g) <- "EPSG:3857"
  x$polygons <- g
  expect_error(bi(x), "ESRI:102002")
})

test_that("a non-NA override priority that differs from its type's stops", {
  x <- feats(sq(0), type = "settlement")
  expect_error(bi(x, overrides = ov("f1", 1000, priority = 5)),
               "priority.*settlement")
  out <- bi(x, overrides = ov("f1", 1000, priority = 1))
  expect_equal(out$priority, 1)
})

test_that("a feature whose type has no rule stops, naming the types", {
  x <- feats(c(sq(0), sq(1000)), type = c("trail", "forestry"))
  rules <- registry("zoiRules")
  rules <- rules[!(rules$framework == "bathurstCLDF" & rules$type %in% c("trail", "forestry"))]
  expect_error(bi(x, rules = rules), "no zoiRules row.*(trail|forestry)")
})

test_that("a type with a zone but no priority stops", {
  rules <- registry("zoiRules", data.frame(type = "camp", framework = "bathurstCLDF",
                                           variant = "plan", priority = NA_real_))
  x <- feats(sq(0), type = "camp")
  expect_error(bi(x, rules = rules), "no priority.*camp")
  out <- bi(x, overrides = ov("f1", 0), rules = rules)
  expect_equal(out$area_m2, 500 * 500)
})

test_that("quadsegs is passed to the buffers", {
  x <- feats(sq(0), type = "settlement")
  coarse <- bi(x, quadsegs = 2L)
  fine <- bi(x)
  expect_lt(coarse$area_m2, fine$area_m2)
})

test_that("chained overlaps of several types: sum is the union, rows disjoint", {
  # Four types in a chain, each zone overlapping the next, plus two
  # overlapping features of the same type (mineralExploration).
  x <- feats(c(sq(0), sq(20000), sq(36000), sq(36300), sq(42000)),
             type = c("settlement", "mineActive", "mineralExploration",
                      "mineralExploration", "industrial"))
  out <- bi(x)
  expect_identical(out$type, c("settlement", "mineActive", "mineralExploration",
                               "industrial"))
  w <- c(15000, 14000, 5000, 5000, 1000)
  zones <- do.call(rbind, lapply(seq_along(w), function(i) {
    terra::buffer(terra::vect(c(sq(0), sq(20000), sq(36000), sq(36300),
                                sq(42000))[i], crs = crs), w[i], quadsegs = q)
  }))
  expect_equal(sum(out$area_m2), area(terra::aggregate(zones)), tolerance = 1e-6)
  for (i in 1:3) for (j in (i + 1):4) {
    # Pairwise disjoint: the union of two rows has the sum of their areas.
    expect_equal(area(terra::aggregate(out[c(i, j)])),
                 out$area_m2[i] + out$area_m2[j], tolerance = 1e-6)
  }
  # The two same-type features are not double counted.
  me <- terra::aggregate(zones[3:4])
  expect_equal(out$area_m2[3],
               area(terra::erase(me, terra::aggregate(zones[1:2]))), tolerance = 1e-6)
})

bowtie <- "POLYGON ((0 0, 1000 1000, 1000 0, 0 1000, 0 0))" # true area 500,000

test_that("an invalid (bowtie) polygon is repaired, with a message", {
  x <- feats(bowtie, type = "settlement")
  expect_message(out <- bi(x, overrides = ov("f1", 0)), "repaired 1 invalid polygon geometries.*f1")
  expect_equal(out$area_m2, 5e5, tolerance = 1e-9)
  expect_message(out <- bi(x, overrides = ov("f1", 100)), "repaired")
  fixed <- terra::makeValid(terra::vect(bowtie, crs = crs))
  expect_equal(out$area_m2, area(terra::buffer(fixed, 100, quadsegs = q)),
               tolerance = 1e-6)
  expect_message(out <- bi(x), "repaired")
  expect_equal(out$area_m2, area(terra::buffer(fixed, 15000, quadsegs = q)),
               tolerance = 1e-6)
})

test_that("a repaired bowtie overlapping another type gives no error", {
  x <- feats(c(bowtie, sq(500)), type = c("settlement", "mineActive"))
  expect_message(out <- bi(x, overrides = ov(c("f1", "f2"), c(0, 0))), "repaired")
  expect_identical(out$type, c("settlement", "mineActive"))
  # mineActive (500..1000 square) loses its overlap with the bowtie.
  expect_equal(sum(out$area_m2), 5e5 + 250000 - 125000, tolerance = 1e-9)
})

childFrameworks <- function() {
  registry("frameworks", overrides = data.frame(
    framework = "bathurstCLDF", variant = "planChild", parentVariant = "plan",
    metric = "areaUnionKm2",
    bufferRule = "byType", mergeRule = "unionPrecedence",
    fireTreatment = "separate", specialFun = NA_character_, methodVerified = NA, zoiScale = NA_real_,
    countsInventories = NA_character_, countsOrigins = NA_character_,
    source = NA_character_, evidence = "test"))
}

test_that("overrides follow the variant chain; the most specific wins", {
  x <- feats(c(sq(0), sq(50000)), type = "mineralExploration")
  o <- rbind(ov(c("f1", "f2"), c(2000, 2000)), ov("f2", 0, variant = "planChild"))
  out <- buildInfluence(x, overrides = o, framework = "bathurstCLDF",
                        variant = "planChild", frameworks = childFrameworks(), year = 2020L)
  # f1 inherits the plan override (2000 m); f2 takes the child's (0 m).
  b <- terra::buffer(terra::vect(sq(0), crs = crs), 2000, quadsegs = q)
  expect_equal(out$area_m2, area(b) + 500 * 500, tolerance = 1e-6)
  # The plan variant ignores the child's override.
  out <- bi(x, overrides = o)
  expect_equal(out$area_m2, 2 * area(b), tolerance = 1e-6)
})

test_that("quadsegs must be a whole number", {
  x <- feats(sq(0), type = "settlement")
  expect_error(bi(x, quadsegs = 2.5), "whole number")
  expect_error(bi(x, quadsegs = 0), "whole number")
})

zeroArea <- "POLYGON ((0 0, 1000 0, 2000 0, 0 0))"

test_that("a zero-area polygon with a zone is buffered as its collapsed line", {
  # industrial: 1000 m rule.
  x <- feats(zeroArea, type = "industrial")
  expect_message(out <- bi(x), "zero-area polygon buffered as line/point.*f1 \\(lines\\)")
  collapsed <- terra::makeValid(terra::vect(zeroArea, crs = crs))
  expect_identical(terra::geomtype(collapsed), "lines")
  expect_equal(out$area_m2, area(terra::buffer(collapsed, 1000, quadsegs = q)),
               tolerance = 1e-6)
})

test_that("a zero-area polygon with zone 0 is dropped with a message", {
  x <- feats(zeroArea, type = "settlement")
  expect_message(out <- bi(x, overrides = ov("f1", 0)),
                 "zero-area polygon dropped: contributes no area.*f1")
  expect_equal(nrow(out), 0)
  expect_identical(names(out), c("type", "priority", "zoiUsedM", "area_m2"))
  # Mixed with a valid feature and a bowtie (repaired, not dropped).
  x <- feats(c(zeroArea, sq(5000), bowtie), type = "settlement")
  msgs <- character(0)
  out <- withCallingHandlers(bi(x, overrides = ov(c("f1", "f2", "f3"), 0)),
                             message = function(m) {
                               msgs <<- c(msgs, conditionMessage(m))
                               invokeRestart("muffleMessage")
                             })
  expect_true(any(grepl("zero-area polygon dropped.*f1", msgs)))
  expect_true(any(grepl("repaired 1 invalid polygon geometries.*f3", msgs)))
  expect_equal(out$area_m2, 500 * 500 + 5e5, tolerance = 1e-9)
})

# A settlement, and lines of `type` 100 km away so their zones could not hide
# in it. Lines have no width, as an uncounted type needs none.
withLines <- function(type, n = 1L) {
  x <- feats(sq(0), type = "settlement")
  y <- 1e5 + seq_len(n) * 1e4
  feats(sprintf("LINESTRING (0 %s, 10000 %s)", y, y), type = type, x = x)
}
# frameworks with a bestScience child of bathurstCLDF/plan.
childFrameworks <- function() {
  fw <- registry("frameworks")
  child <- data.table::copy(fw[fw$framework == "bathurstCLDF" & fw$variant == "plan"])
  for (nm in setdiff(names(child), c("framework", "evidence"))) {
    data.table::set(child, j = nm, value = child[[nm]][NA_integer_])
  }
  child$variant <- "bestScience"
  child$parentVariant <- "plan"
  rbind(fw, child)
}

test_that("cutlines (ilcCodeSL) add nothing to the Bathurst plan metric and do not stop it", {
  alone <- bi(feats(sq(0), type = "settlement"))
  x <- withLines("ilcCodeSL", 2L)
  # The ILC override gives each line 500 m: it must not bring the type back.
  o <- ov(c("f2", "f3"), 500)
  expect_message(out <- bi(x, overrides = o), "countsStatus none.*ilcCodeSL \\(2\\)")
  expect_identical(as.data.frame(out), as.data.frame(alone))
})

test_that("countsStatus none is general: any type, whatever its status, counted in a message", {
  rules <- registry("zoiRules", data.frame(
    type = c("camp", "mineClosed"), framework = "bathurstCLDF", variant = "plan",
    countsStatus = "none"))
  x <- feats(c(sq(0), sq(1e5), sq(2e5), sq(3e5)),
             type = c("settlement", "camp", "camp", "mineClosed"),
             status = c("active", "active", "inactive", "inactive"))
  # mineClosed is inUse FALSE: an explicit none is not the "can never count" mistake.
  expect_message(out <- bi(x, rules = rules), "camp \\(2\\), mineClosed \\(1\\)")
  expect_identical(out$type, "settlement")
  # Only uncounted features: an empty result, not an error.
  expect_message(none <- bi(feats(sq(0), type = "camp"), rules = rules), "camp \\(1\\)")
  expect_identical(nrow(none), 0)
  # No message when nothing is dropped.
  expect_no_message(bi(feats(sq(0), type = "settlement"), rules = rules))
})

test_that("a child variant inherits none unless it lists its own row", {
  x <- withLines("ilcCodeSL")
  x$attr$widthM[2] <- 8
  o <- ov("f2", 500)
  fw <- childFrameworks()
  best <- function(rules) {
    buildInfluence(x, rules = rules, overrides = o, framework = "bathurstCLDF",
                   variant = "bestScience", frameworks = fw, year = 2020L)
  }
  rules <- registry("zoiRules")
  expect_message(out <- best(rules), "ilcCodeSL \\(1\\)")
  expect_identical(out$type, "settlement")
  own <- data.table::copy(rules[rules$framework == "bathurstCLDF" & rules$type == "ilcCodeSL"])
  own$variant <- "bestScience"
  own$countsStatus <- "active"
  own$priority <- 19
  # The child's own row wins over the plan's feature override (both 500 m here).
  expect_message(out <- best(rbind(rules, own)),
                 "1 inherited feature override.*child rule wins.*ilcCodeSL \\(1\\)")
  expect_identical(out$type, c("settlement", "ilcCodeSL"))
  b <- terra::buffer(terra::vect("LINESTRING (0 110000, 10000 110000)", crs = crs), 504,
                     quadsegs = q)
  expect_equal(out$area_m2[2], area(b), tolerance = 1e-6)
})

test_that("dropping uncounted features keeps overrides and types aligned", {
  # An uncounted feature first, then two counting ones with overrides; f3
  # becomes a camp in 2015, so from then on its override no longer applies.
  x <- feats(c(sq(0), sq(1e5), sq(2e5)), type = c("ilcCodeSL", "settlement", "quarry"))
  x <- setStatus(x, "f3", "active", 2015L, type = "camp", source = "test")
  o <- ov(c("f1", "f2", "f3"), c(500, 123, 250))
  zone <- function(x0, d) {
    area(terra::buffer(terra::vect(sq(x0), crs = crs), d, quadsegs = q))
  }
  before <- suppressMessages(bi(x, overrides = o, year = 2014L))
  expect_identical(before$type, c("settlement", "quarry"))
  expect_equal(before$area_m2, c(zone(1e5, 123), zone(2e5, 250)), tolerance = 1e-6)
  after <- suppressMessages(bi(x, overrides = o, year = 2015L))
  expect_identical(after$type, c("settlement", "camp"))
  expect_equal(after$area_m2, c(zone(1e5, 123), zone(2e5, 5000)), tolerance = 1e-6)
})
