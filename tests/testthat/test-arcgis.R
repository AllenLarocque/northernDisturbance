# Fake ArcGIS REST layer for tests: no network.
#
# Pages are GeoJSON FeatureCollections of points. GeoJSON (RFC 7946) has no
# CRS member, which means WGS 84 longitude/latitude (EPSG:4326); the points
# are therefore given in lon/lat, somewhere in the NWT.

fakeLayerUrl <- "https://example.invalid/arcgis/rest/services/X/MapServer/1"

# GeoJSON page of features `ids`. `type` is the layer's geometry type ("point",
# "line" or "polygon"; the odd ids of a line or polygon layer are the Multi
# form, as ArcGIS mixes them). Ids in `empty` have no geometry: `emptyGeom` is
# the geometry member written for them ("null" is what ArcGIS sends).
geojsonPoints <- function(ids, empty = integer(0), type = "point",
                          emptyGeom = "null") {
  geom <- function(i) {
    x <- -115 + i / 10
    y <- 62 + i / 10
    odd <- i %% 2L == 1L
    switch(type,
      point = sprintf('{"type":"Point","coordinates":[%.4f,%.4f]}', x, y),
      line = if (odd) {
        sprintf('{"type":"MultiLineString","coordinates":[[[%.4f,%.4f],[%.4f,%.4f]]]}',
                x, y, x + 0.5, y + 0.5)
      } else {
        sprintf('{"type":"LineString","coordinates":[[%.4f,%.4f],[%.4f,%.4f]]}',
                x, y, x + 0.5, y + 0.5)
      },
      polygon = {
        ring <- sprintf("[[%.4f,%.4f],[%.4f,%.4f],[%.4f,%.4f],[%.4f,%.4f]]",
                        x, y, x + 0.5, y, x + 0.5, y + 0.5, x, y)
        if (odd) sprintf('{"type":"MultiPolygon","coordinates":[[%s]]}', ring)
        else sprintf('{"type":"Polygon","coordinates":[%s]}', ring)
      })
  }
  feats <- vapply(ids, function(i) {
    sprintf(paste0('{"type":"Feature","id":%d,"geometry":%s,"properties":{',
                   '"OBJECTID":%d,"NAME":"f%d"}}'),
            i, if (i %in% empty) emptyGeom else geom(i), i, i)
  }, character(1))
  paste0('{"type":"FeatureCollection","features":[',
         paste(feats, collapse = ","), "]}")
}

# The first and last OBJECTID a page request asks for.
askedIds <- function(query) {
  m <- regmatches(query$where, regexec(
    "^\\((.*)\\) AND OBJECTID >= ([0-9]+) AND OBJECTID <= ([0-9]+)$", query$where))[[1]]
  as.numeric(m[3:4])
}
idsBody <- function(ids) {
  sprintf('{"objectIdFieldName":"OBJECTID","objectIds":[%s]}',
          paste(format(ids, scientific = FALSE, trim = TRUE), collapse = ","))
}
# No waiting between attempts.
noPause <- function(env = parent.frame()) {
  local_mocked_bindings(arcgisPause = function(seconds) NULL, .env = env)
}

# A fetch(url, query) that serves `served` features (OBJECTID 1..served)
# while reporting `count`. Records every call in env$calls. Features in `empty`
# have no geometry (see geojsonPoints()); `count` includes them, as ArcGIS does.
fakeFetch <- function(count, served = count, maxRecordCount = 1000,
                      env = new.env(), empty = integer(0), type = "point",
                      emptyGeom = "null") {
  env$calls <- list()
  force(served)
  function(url, query) {
    env$calls[[length(env$calls) + 1L]] <- c(list(url = url), query)
    if (identical(url, fakeLayerUrl)) {
      stopifnot(identical(query$f, "json"))
      return(sprintf(paste0(
        '{"name":"x","objectIdField":"OBJECTID","maxRecordCount":%d,"fields":[',
        '{"name":"OBJECTID","type":"esriFieldTypeOID"},',
        '{"name":"NAME","type":"esriFieldTypeString"}]}'), maxRecordCount))
    }
    stopifnot(identical(url, paste0(fakeLayerUrl, "/query")))
    if (identical(query$returnCountOnly, "true")) {
      return(sprintf('{"count":%d}', count))
    }
    if (identical(query$returnIdsOnly, "true")) return(idsBody(seq_len(count)))
    stopifnot(identical(query$f, "geojson"),
              identical(query$orderByFields, "OBJECTID"))
    ids <- seq_len(served)
    want <- askedIds(query)
    geojsonPoints(ids[ids >= want[1] & ids <= want[2]], empty = empty, type = type,
                  emptyGeom = emptyGeom)
  }
}

pageCalls <- function(env) {
  Filter(function(q) identical(q$f, "geojson"), env$calls)
}

test_that("getSourceLayer returns a local fixture, in ESRI:102002, without network", {
  fixture <- withr::local_tempfile(fileext = ".gpkg")
  v <- terra::vect(cbind(c(-115, -114), c(62, 63)), crs = "EPSG:4326",
                   atts = data.frame(id = 1:2))
  terra::writeVector(v, fixture)
  src <- registry("sources")[sourceKey == "cldfRAA"]
  src$url <- fixture
  fetchCalled <- FALSE
  local_mocked_bindings(arcgisFetch = function(url, query) {
    fetchCalled <<- TRUE
    stop("network used")
  })
  out <- getSourceLayer("cldfRAA", tempdir(), overrides = list(sources = src))
  expect_s4_class(out, "SpatVector")
  expect_equal(nrow(out), 2L)
  expect_true(terra::same.crs(out, "ESRI:102002"))
  expect_false(fetchCalled)
})

test_that("getSourceLayer stops on an unknown source key", {
  expect_error(getSourceLayer("noSuchSource", tempdir()), "unknown source")
})

test_that("arcgisLayer pages 5 features in 3 pages of 2", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  out <- arcgisLayer(fakeLayerUrl, dest, pageSize = 2,
                     fetch = fakeFetch(5, env = env))
  expect_identical(out, dest)
  expect_length(pageCalls(env), 3L)
  v <- terra::vect(dest)
  expect_equal(nrow(v), 5L)
  expect_setequal(v$OBJECTID, 1:5)
})

test_that("exactly 2 x 2 features take 2 pages, with no empty third page", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, pageSize = 2, fetch = fakeFetch(4, env = env))
  expect_length(pageCalls(env), 2L)
  expect_equal(nrow(terra::vect(dest)), 4L)
})

test_that("pageSize defaults to the layer's maxRecordCount", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, fetch = fakeFetch(5, maxRecordCount = 3, env = env))
  pages <- pageCalls(env)
  expect_length(pages, 2L)
  expect_identical(askedIds(pages[[1]]), c(1, 3))
  expect_equal(nrow(terra::vect(dest)), 5L)
})

test_that("an error body errors and leaves no destfile and no temp file", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  errFetch <- function(url, query) {
    if (identical(query$f, "geojson")) '{"error":{"code":400,"message":"bad"}}'
    else fakeFetch(5)(url, query)
  }
  expect_error(arcgisLayer(fakeLayerUrl, dest, pageSize = 2, fetch = errFetch),
               "400")
  expect_false(file.exists(dest))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a short page errors with the missing record and leaves no file", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  expect_error(arcgisLayer(fakeLayerUrl, dest, pageSize = 2,
                           fetch = fakeFetch(5, served = 4)),
               "without OBJECTID 5")
  expect_false(file.exists(dest))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a failed write leaves no destfile and no temp file", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  local_mocked_bindings(writeVector = function(x, filename, ...) {
    writeLines("partial", filename)
    stop("disk full")
  }, .package = "terra")
  expect_error(arcgisLayer(fakeLayerUrl, dest, pageSize = 2, fetch = fakeFetch(5)),
               "disk full")
  expect_false(file.exists(dest))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("output is in ESRI:102002", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, pageSize = 2, fetch = fakeFetch(5))
  v <- terra::vect(dest)
  expect_true(terra::same.crs(v, "ESRI:102002"))
  # The points really were projected from lon/lat, not relabelled.
  expect_gt(max(abs(terra::crds(v))), 1000)
})

test_that("getSourceLayer downloads through prepInputs and arcgisLayer", {
  skip_if_not_installed("reproducible")
  dir <- withr::local_tempdir()
  env <- new.env()
  fake <- fakeFetch(5, maxRecordCount = 2, env = env)
  local_mocked_bindings(arcgisFetch = fake)
  src <- registry("sources")[sourceKey == "cldfRAA"]
  src$url <- fakeLayerUrl
  withr::local_options(reproducible.verbose = -2)
  out <- getSourceLayer("cldfRAA", dir, overrides = list(sources = src))
  expect_s4_class(out, "SpatVector")
  expect_equal(nrow(out), 5L)
  expect_true(terra::same.crs(out, "ESRI:102002"))
  expect_true(file.exists(file.path(dir, "cldfRAA.gpkg")))
  # A second call reuses the checked file: no new requests.
  n <- length(env$calls)
  out2 <- getSourceLayer("cldfRAA", dir, overrides = list(sources = src))
  expect_equal(nrow(out2), 5L)
  expect_length(env$calls, n)
})

test_that("getSourceLayer fails on a failed download and leaves no file", {
  skip_if_not_installed("reproducible")
  dir <- withr::local_tempdir()
  env <- new.env()
  fake <- fakeFetch(5, served = 4, maxRecordCount = 2, env = env)
  local_mocked_bindings(arcgisFetch = fake)
  src <- registry("sources")[sourceKey == "cldfRAA"]
  src$url <- fakeLayerUrl
  withr::local_options(reproducible.verbose = -2)
  expect_error(getSourceLayer("cldfRAA", dir, overrides = list(sources = src)),
               "without OBJECTID 5")
  expect_false(file.exists(file.path(dir, "cldfRAA.gpkg")))
  # The download ran once: a failure is not retried request by request.
  expect_length(Filter(function(q) identical(q$returnCountOnly, "true"), env$calls), 1L)
})

test_that("arcgisFetch errors on a top-level error body", {
  expect_error(arcgisCheckBody('{"error":{"code":498,"message":"Invalid token"}}'),
               "498")
  expect_silent(arcgisCheckBody('{"count":3}'))
})

test_that("column types are widened across pages, not coerced to page 1's", {
  # Page 1: VAL integer, NOTE null; page 2: VAL real, NOTE text.
  pageText <- c(
    paste0('{"type":"FeatureCollection","features":[{"type":"Feature","geometry":',
           '{"type":"Point","coordinates":[-115,62]},"properties":',
           '{"OBJECTID":1,"VAL":1,"NOTE":null}}]}'),
    paste0('{"type":"FeatureCollection","features":[{"type":"Feature","geometry":',
           '{"type":"Point","coordinates":[-114,63]},"properties":',
           '{"OBJECTID":2,"VAL":2.5,"NOTE":"b"}}]}'))
  fetch <- function(url, query) {
    if (identical(url, fakeLayerUrl)) return('{"maxRecordCount":1}')
    if (identical(query$returnCountOnly, "true")) return('{"count":2}')
    if (identical(query$returnIdsOnly, "true")) return(idsBody(1:2))
    pageText[askedIds(query)[1]]
  }
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, fetch = fetch)
  v <- terra::vect(dest)
  v <- v[order(v$OBJECTID), ]
  expect_equal(v$VAL, c(1, 2.5))
  expect_identical(v$NOTE, c(NA, "b"))
})

test_that("a failing fetch is called once, not re-run by the error handler", {
  n <- 0L
  fetch <- function(url, query) {
    n <<- n + 1L
    stop("HTTP 504")
  }
  expect_error(arcgisLayer(fakeLayerUrl, tempfile(fileext = ".gpkg"), fetch = fetch),
               "HTTP 504")
  expect_identical(n, 1L)
})

# A fetch serving `pages` (GeoJSON texts, one feature each) with metadata `fields`.
onePerPageFetch <- function(pages, fields) {
  function(url, query) {
    if (identical(url, fakeLayerUrl)) {
      return(paste0('{"objectIdField":"OBJECTID","maxRecordCount":1,"fields":',
                    fields, "}"))
    }
    if (identical(query$returnCountOnly, "true")) {
      return(sprintf('{"count":%d}', length(pages)))
    }
    if (identical(query$returnIdsOnly, "true")) return(idsBody(seq_along(pages)))
    pages[askedIds(query)[1]]
  }
}

pointPage <- function(id, props) {
  sprintf(paste0('{"type":"FeatureCollection","features":[{"type":"Feature",',
                 '"geometry":{"type":"Point","coordinates":[-115,62]},',
                 '"properties":{"OBJECTID":%d,%s}}]}'), id, props)
}

test_that("an integer field null on page 1 stays integer (type from metadata)", {
  fetch <- onePerPageFetch(
    c(pointPage(1, '"YEAR":null'), pointPage(2, '"YEAR":2015')),
    paste0('[{"name":"OBJECTID","type":"esriFieldTypeOID"},',
           '{"name":"YEAR","type":"esriFieldTypeInteger"}]'))
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, fetch = fetch)
  v <- terra::vect(dest)
  v <- v[order(v$OBJECTID), ]
  expect_type(v$YEAR, "integer")
  expect_identical(v$YEAR, c(NA, 2015L))
})

test_that("a date field mixing null, text and epoch ms is numeric epoch ms", {
  fetch <- onePerPageFetch(
    c(pointPage(1, '"D":null'), pointPage(2, '"D":"2019-01-02T00:00:00Z"'),
      pointPage(3, '"D":1546387200000')),
    paste0('[{"name":"OBJECTID","type":"esriFieldTypeOID"},',
           '{"name":"D","type":"esriFieldTypeDate"}]'))
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, fetch = fetch)
  v <- terra::vect(dest)
  v <- v[order(v$OBJECTID), ]
  expect_type(v$D, "double")
  expect_equal(v$D, c(NA, 1546387200000, 1546387200000))
})

test_that("a field missing from the metadata ignores pages where it is all NA", {
  fetch <- onePerPageFetch(
    c(pointPage(1, '"X":null'), pointPage(2, '"X":7')),
    '[{"name":"OBJECTID","type":"esriFieldTypeOID"}]')
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, fetch = fetch)
  v <- terra::vect(dest)
  v <- v[order(v$OBJECTID), ]
  expect_identical(v$X, c(NA, 7L))
})

test_that("a value that does not fit the metadata type stops", {
  fetch <- onePerPageFetch(
    c(pointPage(1, '"YEAR":2015'), pointPage(2, '"YEAR":2015.5')),
    paste0('[{"name":"OBJECTID","type":"esriFieldTypeOID"},',
           '{"name":"YEAR","type":"esriFieldTypeInteger"}]'))
  expect_error(arcgisLayer(fakeLayerUrl, tempfile(fileext = ".gpkg"), fetch = fetch),
               "YEAR.*cannot be read as integer")
})

test_that("the object-ID field is always requested, so repeated pages are caught", {
  # A broken server that ignores the IDs asked for (every page is the first) and
  # returns only the requested fields.
  requested <- character(0)
  fetch <- function(url, query) {
    if (identical(url, fakeLayerUrl)) {
      return('{"objectIdField":"OBJECTID","maxRecordCount":2}')
    }
    if (identical(query$returnCountOnly, "true")) return('{"count":4}')
    if (identical(query$returnIdsOnly, "true")) return(idsBody(1:4))
    requested <<- c(requested, query$outFields)
    fields <- strsplit(query$outFields, ",")[[1]]
    feats <- vapply(1:2, function(i) {
      props <- c(OBJECTID = sprintf('"OBJECTID":%d', i),
                 RAA = sprintf('"RAA":"Area %d"', i))[fields]
      sprintf(paste0('{"type":"Feature","geometry":{"type":"Point",',
                     '"coordinates":[-115,62]},"properties":{%s}}'),
              paste(props, collapse = ","))
    }, character(1))
    paste0('{"type":"FeatureCollection","features":[', paste(feats, collapse = ","), "]}")
  }
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_error(arcgisLayer(fakeLayerUrl, dest, outFields = "RAA", fetch = fetch),
               "OBJECTID 1, 2 that were not asked for")
  expect_true(all(requested == "RAA,OBJECTID"))
  expect_false(file.exists(dest))
})

test_that("pageSize larger than maxRecordCount is refused", {
  expect_error(arcgisLayer(fakeLayerUrl, tempfile(fileext = ".gpkg"), pageSize = 5,
                           fetch = fakeFetch(5, maxRecordCount = 2)),
               "larger than the layer's maxRecordCount 2")
})

test_that("arcgisFetch refuses NULL, NA or multi-value query entries", {
  expect_error(arcgisFetch("https://example.invalid", list(f = "json", where = NULL)),
               "single non-NA values: where")
  expect_error(arcgisFetch("https://example.invalid", list(f = c("a", "b"))),
               "single non-NA values: f")
  expect_error(arcgisFetch("https://example.invalid", list(f = NA)),
               "single non-NA values: f")
  expect_identical(arcgisQueryUrl("https://x", list(where = "1=1", f = "json")),
                   "https://x?where=1%3D1&f=json")
})

okResponse <- function(body) list(status_code = 200L, content = charToRaw(body))

test_that("arcgisFetch retries 5xx and connection errors, then succeeds", {
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    switch(n,
           list(status_code = 504L, content = raw(0)),
           stop("Timeout was reached"),
           okResponse('{"count":3}'))
  })
  expect_identical(arcgisFetch("https://x", list(f = "json"), backoff = 0),
                   '{"count":3}')
  expect_identical(n, 3L)
})

test_that("arcgisFetch gives up after its retries", {
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    list(status_code = 503L, content = raw(0))
  })
  expect_error(arcgisFetch("https://x", backoff = 0, retries = 3),
               "HTTP 503.*after 4 attempts")
  expect_identical(n, 4L)
})

test_that("arcgisFetch does not retry a 4xx or an error body", {
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    list(status_code = 404L, content = raw(0))
  })
  expect_error(arcgisFetch("https://x", backoff = 0), "HTTP 404")
  expect_identical(n, 1L)
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    okResponse('{"error":{"code":400,"message":"bad where"}}')
  })
  expect_error(arcgisFetch("https://x", backoff = 0), "ArcGIS error 400")
  expect_identical(n, 1L)
})

test_that("arcgisFetch retries an HTTP 200 body with an error code >= 500", {
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    if (n < 3L) okResponse('{"error":{"code":500,"message":"query timed out"}}')
    else okResponse('{"count":3}')
  })
  expect_identical(arcgisFetch("https://x", backoff = 0), '{"count":3}')
  expect_identical(n, 3L)
  n <- 0L
  local_mocked_bindings(arcgisRequest = function(url, timeout) {
    n <<- n + 1L
    okResponse('{"error":{"code":504,"message":"timeout"}}')
  })
  expect_error(arcgisFetch("https://x", backoff = 0, retries = 3),
               "ArcGIS error 504.*after 4 attempts")
  expect_identical(n, 4L)
})

test_that("getSourceLayer stops on a local fixture without a CRS", {
  v <- terra::vect(cbind(c(0, 1), c(0, 1)), atts = data.frame(id = 1:2))
  src <- registry("sources")[sourceKey == "cldfRAA"]
  # GeoPackage reads back as "Undefined geographic SRS"; shapefile as "".
  for (ext in c(".gpkg", ".shp")) {
    fixture <- withr::local_tempfile(fileext = ext)
    terra::writeVector(v, fixture)
    src$url <- fixture
    expect_error(getSourceLayer("cldfRAA", tempdir(), overrides = list(sources = src)),
                 "has no CRS")
  }
})

# Records without geometry (ecccHumanLines, layer 181: 8 of 30,178). GDAL's
# GeoJSON reader gives a page that mixes null and real geometries to terra
# without a geometry type, and terra::vect() then keeps only the null records.

readBack <- function(dest) terra::vect(dest)

test_that("an empty record first on a page: the others are read, it is reported", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                fetch = fakeFetch(7, empty = 1L)),
    "1 record without geometry.*OBJECTID 1")
  v <- readBack(dest)
  expect_equal(nrow(v), 6L)
  expect_setequal(v$OBJECTID, 2:7)
  expect_false(anyNA(terra::crds(v)))
})

test_that("an empty record in the middle of a page: the others are read", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                fetch = fakeFetch(7, empty = 2L)),
    "1 record without geometry.*OBJECTID 2")
  v <- readBack(dest)
  expect_setequal(v$OBJECTID, c(1L, 3:7))
})

test_that("an empty record last on a page, and on the last page", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                fetch = fakeFetch(7, empty = c(3L, 7L))),
    "2 records without geometry.*OBJECTID 3, 7")
  v <- readBack(dest)
  expect_setequal(v$OBJECTID, c(1:2, 4:6))
})

test_that("a page with every record empty is skipped and the rest is read", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 2,
                fetch = fakeFetch(7, empty = 3:4, env = env)),
    "2 records without geometry.*OBJECTID 3, 4")
  expect_length(pageCalls(env), 4L)  # every page was requested
  v <- readBack(dest)
  expect_setequal(v$OBJECTID, c(1:2, 5:7))
})

test_that("empty records on several pages are all reported", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                fetch = fakeFetch(10, empty = c(2L, 5L, 6L, 10L))),
    "4 records without geometry.*OBJECTID 2, 5, 6, 10")
  expect_setequal(readBack(dest)$OBJECTID, c(1L, 3:4, 7:9))
})

test_that("a record whose geometry has no coordinates counts as empty", {
  for (g in c('{"type":"Point","coordinates":[]}',
              '{"type":"LineString","coordinates":[]}',
              '{"type":"Polygon","coordinates":[]}',
              '{"type":"MultiPolygon","coordinates":[[]]}',
              '{"type":"GeometryCollection","geometries":[]}',
              '{}')) {
    dest <- withr::local_tempfile(fileext = ".gpkg")
    expect_message(
      arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                  fetch = fakeFetch(5, empty = 2L, emptyGeom = g)),
      "1 record without geometry.*OBJECTID 2", info = g)
    expect_setequal(readBack(dest)$OBJECTID, c(1L, 3:5))
  }
})

test_that("line layers: empty records are left out, mixed Multi/single kept", {
  # `coordinates: []` is what ArcGIS sends for an empty polyline (layer 181).
  for (g in c('{"type":"LineString","coordinates":[]}', "null")) {
    dest <- withr::local_tempfile(fileext = ".gpkg")
    expect_message(
      arcgisLayer(fakeLayerUrl, dest, pageSize = 4,
                  fetch = fakeFetch(9, empty = c(1L, 6L), type = "line",
                                    emptyGeom = g)),
      "2 records without geometry", info = g)
    v <- readBack(dest)
    expect_equal(terra::geomtype(v), "lines")
    expect_setequal(v$OBJECTID, c(2:5, 7:9))
    expect_true(all(terra::perim(v) > 0))
  }
})

test_that("polygon layers: empty records are left out, not kept as empty rows", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 4,
                fetch = fakeFetch(9, empty = c(2L, 9L), type = "polygon")),
    "2 records without geometry")
  v <- readBack(dest)
  expect_equal(terra::geomtype(v), "polygons")
  expect_setequal(v$OBJECTID, c(1L, 3:8))
  expect_true(all(terra::expanse(v) > 0))
})

test_that("no empty records: no message, and the pages are used as they came", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_no_message(arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                                fetch = fakeFetch(7)))
  expect_equal(nrow(readBack(dest)), 7L)
})

test_that("the count check adds the empty records to those read", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  # The server lists 8 but serves 7, one of them empty.
  expect_error(suppressMessages(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                fetch = fakeFetch(8, served = 7, empty = 4L))),
    "without OBJECTID 8")
  expect_false(file.exists(dest))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("every record empty is an error, not an empty file", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  expect_error(suppressMessages(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 2,
                fetch = fakeFetch(4, empty = 1:4))),
    "no record has geometry")
  expect_false(file.exists(dest))
})

test_that("an empty record repeated on two pages is caught", {
  # Page 2 starts with OBJECTID 3 again, which has no geometry on either page.
  dup <- function(url, query) {
    if (identical(query$f, "geojson")) {
      return(geojsonPoints(if (askedIds(query)[1] == 1) 1:3 else c(3L, 4L, 5L), empty = 3L))
    }
    fakeFetch(6)(url, query)
  }
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_error(suppressMessages(arcgisLayer(fakeLayerUrl, dest, pageSize = 3,
                                            fetch = dup)),
               "OBJECTID 3 that were not asked for")
})

test_that("a long list of empty records is shortened in the message", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  msg <- tryCatch(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 200,
                fetch = fakeFetch(130, empty = 11:130)),
    message = function(m) conditionMessage(m))
  expect_match(msg, "120 records without geometry")
  expect_match(msg, "OBJECTID 11, 12, ")
  expect_match(msg, "and 70 more")
  expect_no_match(msg, "130")
})

test_that("kept records come through a rewritten page unchanged", {
  # A page with an empty record is rewritten before terra reads it. Coordinates
  # to full double precision, nulls, quotes and non-ASCII text must survive.
  feat <- function(i, geom, props) {
    sprintf('{"type":"Feature","id":%d,"geometry":%s,"properties":%s}', i, geom,
            props)
  }
  pt <- function(x, y) sprintf('{"type":"Point","coordinates":[%.17g,%.17g]}', x, y)
  f1 <- feat(1L, pt(-115.12345678901234, 62 + 1 / 3),
             '{"OBJECTID":1,"NAME":"caf\\u00e9 \\"A\\" \\\\ \u00e9","VAL":0.1,"NOTE":null}')
  f2 <- feat(2L, pt(-114.5, 62.5),
             '{"OBJECTID":2,"NAME":"b","VAL":1234567890.123456,"NOTE":"x"}')
  fEmpty <- feat(3L, "null", '{"OBJECTID":3,"NAME":"c","VAL":null,"NOTE":null}')
  page <- function(...) {
    paste0('{"type":"FeatureCollection","features":[', paste(c(...), collapse = ","),
           "]}")
  }
  meta <- paste0('{"name":"x","objectIdField":"OBJECTID","maxRecordCount":10,',
                 '"fields":[{"name":"OBJECTID","type":"esriFieldTypeOID"},',
                 '{"name":"NAME","type":"esriFieldTypeString"},',
                 '{"name":"VAL","type":"esriFieldTypeDouble"},',
                 '{"name":"NOTE","type":"esriFieldTypeString"}]}')
  serve <- function(pageText, count) {
    function(url, query) {
      if (identical(url, fakeLayerUrl)) return(meta)
      if (identical(query$returnCountOnly, "true")) return(sprintf('{"count":%d}', count))
      if (identical(query$returnIdsOnly, "true")) return(idsBody(seq_len(count)))
      pageText
    }
  }
  clean <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, clean, fetch = serve(page(f1, f2), 2L))
  withEmpty <- withr::local_tempfile(fileext = ".gpkg")
  suppressMessages(arcgisLayer(fakeLayerUrl, withEmpty,
                               fetch = serve(page(f1, fEmpty, f2), 3L)))
  a <- terra::vect(clean)
  b <- terra::vect(withEmpty)
  expect_identical(terra::as.data.frame(b), terra::as.data.frame(a))
  expect_identical(terra::crds(b), terra::crds(a))
})

test_that("getSourceLayer stops on a local file that terra would read short", {
  # Same terra behaviour as for a downloaded page: an empty record among real
  # ones makes terra::vect() return only the empty record. A local file is not
  # rewritten, so a silent loss of the rest is turned into an error.
  fixture <- withr::local_tempfile(fileext = ".geojson")
  writeLines(geojsonPoints(1:3, empty = 2L), fixture)
  src <- registry("sources")[sourceKey == "cldfRAA"]
  src$url <- fixture
  expect_error(
    suppressWarnings(getSourceLayer("cldfRAA", tempdir(), overrides = list(sources = src))),
    "read 1 of 3 records")
})

test_that("getSourceLayer reads a local file with no empty record as before", {
  fixture <- withr::local_tempfile(fileext = ".geojson")
  writeLines(geojsonPoints(1:3), fixture)
  src <- registry("sources")[sourceKey == "cldfRAA"]
  src$url <- fixture
  out <- getSourceLayer("cldfRAA", tempdir(), overrides = list(sources = src))
  expect_equal(nrow(out), 3L)
})

# Pages and records the server cannot answer because the response is too large,
# and answers that are not what was asked for.

# A server with records `ids` that fails on a page of more than `maxOk` records,
# and on any page holding a record of `heavy` (a named vector: OBJECTID = the
# most decimals it can be asked with; -1 = never). `failure` is the body it
# answers with, or a function that signals the failure. Features are points
# with 17 digits that are rounded when geometryPrecision is given. `alter` gets
# the features of a page (a named list of their JSON) and the query, and
# returns the features to send.
heavyFetch <- function(count, maxOk = Inf, heavy = numeric(0),
                       failure = '{"error":{"code":500,"message":"too big"}}',
                       env = new.env(), empty = integer(0), ids = 100 + seq_len(count),
                       alter = function(feats, query) feats, geometryType = NULL) {
  env$calls <- list()
  function(url, query) {
    env$calls[[length(env$calls) + 1L]] <- query
    if (identical(url, fakeLayerUrl)) {
      return(paste0('{"objectIdField":"OBJECTID","maxRecordCount":1000,',
                    if (!is.null(geometryType)) sprintf('"geometryType":"%s",', geometryType),
                    '"fields":[{"name":"OBJECTID","type":"esriFieldTypeOID"}]}'))
    }
    if (identical(query$returnCountOnly, "true")) {
      return(sprintf('{"count":%d}', length(ids)))
    }
    if (identical(query$returnIdsOnly, "true")) return(idsBody(ids))
    want <- askedIds(query)
    on <- ids[ids >= want[1] & ids <= want[2]]
    digits <- if (is.null(query$geometryPrecision)) 17 else as.numeric(query$geometryPrecision)
    limit <- heavy[as.character(on)]
    if (length(on) > maxOk || any(digits > limit, na.rm = TRUE)) {
      return(if (is.function(failure)) failure() else failure)
    }
    feats <- lapply(on, function(i) {
      xy <- round(c(-115 + i / 1e6 + 0.1234567891234, 62.1234567891234), digits)
      feature(i, if (i %in% empty) "null" else
        sprintf('{"type":"Point","coordinates":[%.15g,%.15g]}', xy[1], xy[2]))
    })
    names(feats) <- on
    page(alter(feats, query))
  }
}
feature <- function(id, geometry) {
  sprintf('{"type":"Feature","id":%.0f,"geometry":%s,"properties":{"OBJECTID":%.0f}}',
          id, geometry, id)
}
page <- function(feats) {
  paste0('{"type":"FeatureCollection","features":[', paste(unlist(feats), collapse = ","), "]}")
}
point <- '{"type":"Point","coordinates":[-115,62]}'

geomCalls <- function(env) {
  Filter(function(q) identical(q$returnGeometry, "true"), env$calls)
}
precisions <- function(env) unlist(lapply(geomCalls(env), `[[`, "geometryPrecision"))
lonlat <- function(v) terra::crds(terra::project(v, "EPSG:4326"))
# Runs arcgisLayer() to a file in an own folder; expects an error matching
# `pattern`, and no file left.
expectNoLayer <- function(pattern, ...) {
  dir <- withr::local_tempdir()
  expect_error(suppressMessages(arcgisLayer(fakeLayerUrl, file.path(dir, "layer.gpkg"), ...)),
               pattern)
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
}

test_that("a page the server cannot answer is split until its parts are read", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_no_message(arcgisLayer(fakeLayerUrl, dest, pageSize = 40,
                                fetch = heavyFetch(100, maxOk = 10, env = env)))
  expect_identical(readBack(dest)$OBJECTID, 101:200)  # all, once, in order
  # Full precision is never given up for a page that can be split.
  expect_null(precisions(env))
  # One failing page; the pages after it start at the size that worked.
  sizes <- vapply(geomCalls(env), function(q) diff(askedIds(q)) + 1, numeric(1))
  expect_identical(sizes, c(40, rep(10, 10)))
})

test_that("records are asked by ID: gaps, any order, large IDs and the caller's where", {
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  ids <- c(100000, 7, 99999, 2000000, 100001, 12)
  arcgisLayer(fakeLayerUrl, dest, pageSize = 2, where = "A = 1 OR B = 2",
              fetch = heavyFetch(ids = ids, env = env))
  expect_equal(readBack(dest)$OBJECTID, sort(ids))
  w <- vapply(geomCalls(env), `[[`, "", "where")
  expect_identical(w, paste0("(A = 1 OR B = 2) AND OBJECTID >= ", c("7", "99999", "100001"),
                             " AND OBJECTID <= ", c("12", "100000", "2000000")))
  other <- Filter(function(q) !is.null(q$returnIdsOnly) || !is.null(q$returnCountOnly),
                  env$calls)
  expect_true(all(vapply(other, `[[`, "", "where") == "A = 1 OR B = 2"))
})

test_that("an ID list that does not fit the count, or repeats an ID, stops", {
  listing <- function(ids) {
    inner <- heavyFetch(4)
    function(url, query) {
      if (identical(query$returnIdsOnly, "true")) idsBody(ids) else inner(url, query)
    }
  }
  expectNoLayer("4 records but lists 3", fetch = listing(101:103))
  # An ID above 2^53 is read as another number, so it would fetch another record.
  big <- function(body) {
    inner <- heavyFetch(4)
    function(url, query) if (identical(query$returnIdsOnly, "true")) body else inner(url, query)
  }
  expectNoLayer("whole numbers", fetch = big('{"objectIds":[101,102,103,9007199254740993]}'))
  expectNoLayer("whole numbers", fetch = big('{"objectIds":[101,102,103,104.5]}'))
  expectNoLayer("cut short", fetch = big('{"objectIds":[101,102,103,104],"exceededTransferLimit":true}'))
  expectNoLayer("repeat", fetch = listing(c(101, 102, 102, 104)))
})

test_that("a page with a record missing, added or repeated stops, whatever the total", {
  # 101 alone, then 103, 104 and 998: four records in all, as many as expected.
  swap <- function(feats, query) {
    if ("102" %in% names(feats)) feats["101"] else c(feats, feature(998, point))
  }
  expectNoLayer("without OBJECTID 102", pageSize = 2, fetch = heavyFetch(4, alter = swap))
  expectNoLayer("OBJECTID 998 that were not asked for", pageSize = 4,
                fetch = heavyFetch(4, alter = function(f, q) c(f, feature(998, point))))
  expectNoLayer("OBJECTID 103 more than once", pageSize = 4,
                fetch = heavyFetch(4, alter = function(f, q) c(f, f["103"])))
  # The same for the parts of a split page.
  expectNoLayer("without OBJECTID 102", pageSize = 4,
                fetch = heavyFetch(4, maxOk = 1, alter = function(f, q) f[names(f) != "102"]))
})

test_that("a page that came back short is asked once more", {
  n <- 0L
  once <- function(feats, query) {
    n <<- n + 1L
    if (n == 1L) feats[-2] else feats
  }
  dest <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, dest, pageSize = 4, fetch = heavyFetch(4, alter = once))
  expect_identical(readBack(dest)$OBJECTID, 101:104)
  expect_identical(n, 2L)
  n <- 0L
  expectNoLayer("without OBJECTID 102", pageSize = 4,
                fetch = heavyFetch(4, alter = function(f, q) {
                  n <<- n + 1L
                  f[-2]
                }))
  expect_identical(n, 2L)
})

test_that("a record that fails alone is asked with rounded coordinates, and reported", {
  noPause()
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  full <- withr::local_tempfile(fileext = ".gpkg")
  arcgisLayer(fakeLayerUrl, full, fetch = heavyFetch(30))
  msgs <- testthat::capture_messages(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 30,
                fetch = heavyFetch(30, heavy = c("117" = 8), env = env)))
  expect_length(msgs, 1L)
  expect_match(msgs, "OBJECTID 117")
  expect_match(msgs, "8 decimals")
  expect_match(msgs, "estimated at up to 0.00079 m", fixed = TRUE)
  v <- readBack(dest)
  expect_identical(v$OBJECTID, 101:130)
  # Only that record is rounded; the others are what the server has.
  a <- terra::crds(v); b <- terra::crds(readBack(full))
  expect_identical(a[-17, ], b[-17, ])
  shift <- sqrt(sum((a[17, ] - b[17, ])^2))
  expect_gt(shift, 0)
  expect_lt(shift, 0.00079)
  rounded <- Filter(function(q) !is.null(q$geometryPrecision), geomCalls(env))
  expect_length(rounded, 1L)
  expect_identical(askedIds(rounded[[1]]), c(117, 117))
})

test_that("precision goes down one step at a time, only as far as needed", {
  noPause()
  env <- new.env()
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 5,
                fetch = heavyFetch(5, heavy = c("103" = 6), env = env)),
    "OBJECTID 103.*6 decimals.*up to 0.079 m")
  expect_identical(unique(precisions(env)), c("8", "7", "6"))
  expect_equal(lonlat(readBack(dest))[3, ], c(x = -114.87644, y = 62.123457),
               tolerance = 1e-10)
})

test_that("a record that fails at every precision stops the call, naming it", {
  noPause()
  expectNoLayer("OBJECTID 104.*too big", pageSize = 5,
                fetch = heavyFetch(5, heavy = c("104" = -1)))
})

test_that("a rounded answer must be the record asked for, with a usable shape", {
  noPause()
  # `change` alters the answer for 102, which needs rounding.
  ask <- function(pattern, change, type = NULL) {
    alter <- function(feats, query) {
      if (is.null(query$geometryPrecision)) feats else change(feats)
    }
    expectNoLayer(pattern, pageSize = 4,
                  fetch = heavyFetch(4, heavy = c("102" = 8), alter = alter,
                                     geometryType = type))
  }
  ask("OBJECTID 999 that were not asked for", function(f) list(feature(999, point)))
  ask("OBJECTID 102.*no geometry", function(f) list(feature(102, "null")))
  ask("without OBJECTID 102", function(f) list())
  at <- function(xy) paste(rep(xy, 4), collapse = ",")
  polygon <- sprintf('{"type":"Polygon","coordinates":[[%s]]}', at("[-115,62]"))
  line <- sprintf('{"type":"LineString","coordinates":[%s]}', at("[-115,62]"))
  real <- '{"type":"LineString","coordinates":[[-115,62],[-114,62]]}'
  ask("OBJECTID 102.*collapsed", function(f) list(feature(102, polygon)), "esriGeometryPolygon")
  ask("OBJECTID 102.*collapsed", function(f) list(feature(102, line)), "esriGeometryPolyline")
  ask("OBJECTID 102.*lines.*points", function(f) list(feature(102, real)), "esriGeometryPoint")
})

test_that("every kind of server failure splits a page", {
  html <- "<!DOCTYPE html><html>Server error</html>"  # sent with HTTP 200
  http <- function() arcgisStatusError(504L, "https://x", "")
  for (f in list(html, http, '{"x":1}')) {
    dest <- withr::local_tempfile(fileext = ".gpkg")
    arcgisLayer(fakeLayerUrl, dest, pageSize = 8,
                fetch = heavyFetch(8, maxOk = 2, failure = f))
    expect_identical(readBack(dest)$OBJECTID, 101:108)
  }
})

test_that("one wrong body for a single record does not cost it its precision", {
  noPause()
  env <- new.env()
  n <- 0L
  inner <- heavyFetch(1, env = env)
  fetch <- function(url, query) {
    if (identical(query$returnGeometry, "true")) {
      n <<- n + 1L
      if (n == 1L) return("<html>busy</html>")
    }
    inner(url, query)
  }
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_no_message(arcgisLayer(fakeLayerUrl, dest, fetch = fetch))
  expect_identical(n, 2L)
  expect_null(precisions(env))
  # Twice: the response is too large, and rounding follows.
  env <- new.env()
  expect_message(arcgisLayer(fakeLayerUrl, dest, pageSize = 1, fetch = heavyFetch(
    1, heavy = c("101" = 8), failure = "<html>busy</html>", env = env)), "8 decimals")
  expect_length(geomCalls(env), 3L)
})

test_that("a refused request is not split, rounded or asked again", {
  for (code in c(400L, 403L, 429L, 499L)) {
    env <- new.env()
    bad <- sprintf('{"error":{"code":%d,"message":"no"}}', code)
    expectNoLayer(as.character(code), pageSize = 8,
                  fetch = heavyFetch(8, maxOk = 2, failure = bad, env = env))
    expect_length(geomCalls(env), 1L)
  }
  # Also for a single record, at full precision or rounded.
  noPause()
  http429 <- function() arcgisStatusError(429L, "https://x", "")
  env <- new.env()
  expectNoLayer("HTTP 429", fetch = heavyFetch(1, heavy = c("101" = 8), failure = http429,
                                               env = env))
  expect_length(geomCalls(env), 1L)
  env <- new.env()
  expectNoLayer("HTTP 429", fetch = heavyFetch(
    1, heavy = c("101" = 8), env = env,
    alter = function(f, q) if (is.null(q$geometryPrecision)) f else http429()))
  expect_identical(precisions(env), "8")
  # An error that is not from the server (a defect in `fetch`) is not hidden.
  env <- new.env()
  expectNoLayer("a bug", pageSize = 8,
                fetch = heavyFetch(8, maxOk = 2, env = env, failure = function() stop("a bug")))
  expect_length(geomCalls(env), 1L)
})

test_that("a page that can be split gets one short attempt, a record ten minutes in all", {
  # A server that never answers: every attempt lasts as long as it is allowed.
  now <- 0
  seen <- list()
  local_mocked_bindings(arcgisNow = function() now,
                        arcgisPause = function(seconds) now <<- now + seconds)
  inner <- heavyFetch(4)
  fetch <- function(url, query, timeout = 300, retries = 3) {
    if (!identical(query$returnGeometry, "true")) return(inner(url, query))
    seen[[length(seen) + 1L]] <<- list(
      n = diff(askedIds(query)) + 1, timeout = timeout, retries = retries,
      digits = query$geometryPrecision %||% "full")
    now <<- now + timeout
    arcgisServerFailure("Timeout was reached")
  }
  expectNoLayer("OBJECTID 101.*Timeout was reached", pageSize = 4, fetch = fetch)
  n <- vapply(seen, `[[`, 0, "n")
  timeout <- vapply(seen, `[[`, 0, "timeout")
  expect_true(all(vapply(seen, `[[`, 0, "retries") == 0))
  expect_identical(timeout[n > 1], 60)
  expect_lte(sum(timeout[n == 1]), 600)
  # Every precision had its turn within that time.
  expect_identical(unique(vapply(seen[n == 1], `[[`, "", "digits")), c("full", "8", "7", "6"))
})

test_that("records without geometry are still left out and counted on split pages", {
  dest <- withr::local_tempfile(fileext = ".gpkg")
  expect_message(
    arcgisLayer(fakeLayerUrl, dest, pageSize = 12,
                fetch = heavyFetch(12, maxOk = 3, empty = c(105L, 111L))),
    "2 records without geometry.*OBJECTID 105, 111")
  expect_identical(readBack(dest)$OBJECTID, setdiff(101:112, c(105L, 111L)))
})

test_that("arcgisFetch marks failures of the server, not refusals", {
  cls <- function(res) {
    local_mocked_bindings(arcgisRequest = function(url, timeout) {
      if (is.function(res)) res() else res
    })
    class(tryCatch(arcgisFetch("https://x", backoff = 0, retries = 0),
                   error = function(e) e))
  }
  mark <- "arcgisServerFailure"
  expect_true(mark %in% cls(list(status_code = 504L, content = raw(0))))
  expect_true(mark %in% cls(function() stop("Timeout was reached")))
  expect_true(mark %in% cls(okResponse('{"error":{"code":500,"message":"x"}}')))
  expect_true(mark %in% cls(okResponse("<html>")))
  expect_false(mark %in% cls(list(status_code = 404L, content = raw(0))))
  expect_false(mark %in% cls(okResponse('{"error":{"code":400,"message":"x"}}')))
})
