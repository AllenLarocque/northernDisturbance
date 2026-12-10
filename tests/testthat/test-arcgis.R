# Fake ArcGIS REST layer for tests: no network.
#
# Pages are GeoJSON FeatureCollections of points. GeoJSON (RFC 7946) has no
# CRS member, which means WGS 84 longitude/latitude (EPSG:4326); the points
# are therefore given in lon/lat, somewhere in the NWT.

fakeLayerUrl <- "https://example.invalid/arcgis/rest/services/X/MapServer/1"

geojsonPoints <- function(ids) {
  feats <- vapply(ids, function(i) {
    sprintf(paste0('{"type":"Feature","id":%d,"geometry":{"type":"Point",',
                   '"coordinates":[%.4f,%.4f]},"properties":{"OBJECTID":%d,',
                   '"NAME":"f%d"}}'),
            i, -115 + i / 10, 62 + i / 10, i, i)
  }, character(1))
  paste0('{"type":"FeatureCollection","features":[',
         paste(feats, collapse = ","), "]}")
}

# A fetch(url, query) that serves `served` features (OBJECTID 1..served)
# while reporting `count`. Records every call in env$calls.
fakeFetch <- function(count, served = count, maxRecordCount = 1000,
                      env = new.env()) {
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
    stopifnot(identical(query$f, "geojson"),
              identical(query$orderByFields, "OBJECTID"))
    off <- as.integer(query$resultOffset)
    n <- as.integer(query$resultRecordCount)
    ids <- seq_len(served)
    geojsonPoints(ids[ids > off & ids <= off + n])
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
  expect_identical(pages[[1]]$resultRecordCount, "3")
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

test_that("a short page errors with the expected count and leaves no file", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "layer.gpkg")
  expect_error(arcgisLayer(fakeLayerUrl, dest, pageSize = 2,
                           fetch = fakeFetch(5, served = 4)),
               "expected 5")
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
               "expected 5")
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
    pageText[as.integer(query$resultOffset) + 1L]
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
    pages[as.integer(query$resultOffset) + 1L]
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
  # A broken server that ignores resultOffset (every page is the first) and
  # returns only the requested fields.
  requested <- character(0)
  fetch <- function(url, query) {
    if (identical(url, fakeLayerUrl)) {
      return('{"objectIdField":"OBJECTID","maxRecordCount":2}')
    }
    if (identical(query$returnCountOnly, "true")) return('{"count":4}')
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
               "duplicate OBJECTID")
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
