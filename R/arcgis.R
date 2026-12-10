#' Download an ArcGIS REST layer to a GeoPackage
#'
#' Reads every feature of an ArcGIS REST (MapServer or FeatureServer) layer,
#' page by page, and writes them to `destfile`. The result is complete or
#' there is an error: the number of features read must equal the layer's
#' count for `where`, and the file is written to a temporary file in the same
#' folder and then renamed, so a failure never leaves a partial `destfile`
#' (an existing `destfile` is left as it was).
#'
#' Requests: `<url>?f=json` for the layer's `maxRecordCount` and
#' `objectIdField` (default `OBJECTID`); `<url>/query` with
#' `returnCountOnly=true` for the count; then pages with `resultOffset`,
#' `resultRecordCount`, `orderByFields=<objectIdField>`, `outSR=4326` and
#' `f=geojson`. GeoJSON without a `crs` member is WGS 84 longitude/latitude
#' (RFC 7946); each page is read with [terra::vect()], the pages are combined,
#' and the result is projected to `crs`.
#'
#' @param url The layer URL, ending in the layer number (no `/query`).
#' @param destfile Path of the GeoPackage to write. Its layer is named after
#'   the file.
#' @param where SQL `where` clause.
#' @param outFields Fields to return, comma-separated, or `"*"`.
#' @param crs CRS of the output.
#' @param pageSize Features per request. `NULL` uses the layer's
#'   `maxRecordCount`.
#' @param fetch A function `fetch(url, query)` returning the response body as
#'   text, where `query` is a named list of query parameters; see
#'   [arcgisFetch()]. Replaceable for tests.
#' @return `destfile`, invisibly.
#' @export
arcgisLayer <- function(url, destfile, where = "1=1", outFields = "*",
                        crs = "ESRI:102002", pageSize = NULL,
                        fetch = arcgisFetch) {
  stopifnot(is.character(url), length(url) == 1L,
            is.character(destfile), length(destfile) == 1L)
  url <- sub("/+$", "", url)
  fail <- function(...) stop("arcgisLayer: ", ..., " (", url, ")", call. = FALSE)

  meta <- arcgisCheckBody(fetch(url, list(f = "json")))
  oid <- if (is.null(meta$objectIdField)) "OBJECTID" else meta$objectIdField
  if (is.null(pageSize)) {
    pageSize <- meta$maxRecordCount
    if (is.null(pageSize)) fail("layer metadata has no maxRecordCount; give pageSize")
  }
  pageSize <- as.integer(pageSize)
  if (length(pageSize) != 1L || is.na(pageSize) || pageSize < 1L) {
    fail("pageSize must be a positive integer")
  }

  queryUrl <- paste0(url, "/query")
  count <- arcgisCheckBody(fetch(queryUrl, list(where = where, returnCountOnly = "true",
                                           f = "json")))$count
  if (is.null(count)) fail("count query returned no count")
  count <- as.integer(count)
  if (count == 0L) fail("no features match where = ", where)

  pageDir <- tempfile("arcgisPages")
  dir.create(pageDir)
  on.exit(unlink(pageDir, recursive = TRUE), add = TRUE)
  offsets <- seq(0L, count - 1L, by = pageSize)
  pages <- lapply(offsets, function(off) {
    txt <- fetch(queryUrl, list(
      where = where, outFields = outFields, orderByFields = oid,
      resultOffset = as.character(off), resultRecordCount = as.character(pageSize),
      returnGeometry = "true", outSR = "4326", f = "geojson"))
    arcgisCheckBody(txt)
    pageFile <- file.path(pageDir, paste0("page", off, ".geojson"))
    writeLines(txt, pageFile, useBytes = TRUE)
    terra::vect(pageFile)
  })
  v <- combinePages(pages)
  if (nrow(v) != count) {
    fail("expected ", count, " features, got ", nrow(v))
  }
  if (oid %in% names(v) && anyDuplicated(v[[oid, drop = TRUE]])) {
    fail("duplicate ", oid, " values across pages")
  }
  v <- terra::project(v, crs)
  writeVectorAtomic(v, destfile)
  invisible(destfile)
}

#' Fetch an ArcGIS REST response
#'
#' The default `fetch` of [arcgisLayer()]: a GET request with a timeout. It
#' stops on a failed request, an HTTP status other than 200, or a body with a
#' top-level `"error"` (ArcGIS reports errors that way with HTTP 200).
#'
#' @param url Request URL, without a query string.
#' @param query Named list of query parameters (URL-encoded here).
#' @param timeout Seconds allowed for the whole request.
#' @return The response body as a UTF-8 string.
#' @export
arcgisFetch <- function(url, query = list(), timeout = 300) {
  if (length(query)) {
    url <- paste0(url, "?", paste0(names(query), "=",
                                   curl::curl_escape(as.character(unlist(query))),
                                   collapse = "&"))
  }
  h <- curl::new_handle(timeout = timeout, connecttimeout = 60, failonerror = FALSE)
  res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) {
    stop("arcgisFetch: request failed: ", conditionMessage(e), " (", url, ")",
         call. = FALSE)
  })
  if (res$status_code != 200L) {
    stop("arcgisFetch: HTTP ", res$status_code, " (", url, ")", call. = FALSE)
  }
  txt <- rawToChar(res$content)
  Encoding(txt) <- "UTF-8"
  arcgisCheckBody(txt)
  txt
}

# Stops if txt is not JSON or has a top-level "error"; returns the parsed body.
arcgisCheckBody <- function(txt) {
  force(txt)  # a failing fetch() must error here, not inside the tryCatch below
  body <- tryCatch(jsonlite::parse_json(txt, simplifyVector = FALSE),
                   error = function(e) {
                     stop("ArcGIS response is not JSON: ", substr(txt, 1, 200),
                          call. = FALSE)
                   })
  if (is.list(body) && !is.null(names(body)) && "error" %in% names(body)) {
    e <- body$error
    stop("ArcGIS error ", paste(e$code, collapse = ""), ": ",
         paste(c(e$message, unlist(e$details)), collapse = "; "), call. = FALSE)
  }
  invisible(body)
}

# rbind for pages read separately. terra's rbind keeps the first page's column
# types and silently coerces the rest (2.5 into an integer column becomes 2), and
# GDAL infers types page by page, so a column can be integer on one page and
# real or text on another. Each column is widened to the widest type among the
# pages (logical < integer < numeric < character); other mixes stop.
combinePages <- function(pages) {
  atts <- lapply(pages, function(p) terra::as.data.frame(p))
  cols <- unique(unlist(lapply(atts, names)))
  order <- c("logical", "integer", "numeric", "character")
  for (nm in cols) {
    cls <- unique(unlist(lapply(atts, function(a) {
      if (nm %in% names(a)) class(a[[nm]])[1] else NULL
    })))
    if (length(cls) > 1L) {
      if (!all(cls %in% order)) {
        stop("arcgisLayer: column ", nm, " has incompatible types across pages: ",
             paste(cls, collapse = ", "), call. = FALSE)
      }
      to <- order[max(match(cls, order))]
      atts <- lapply(atts, function(a) {
        if (nm %in% names(a)) a[[nm]] <- match.fun(paste0("as.", to))(a[[nm]])
        a
      })
    }
  }
  atts <- lapply(atts, function(a) {
    for (nm in setdiff(cols, names(a))) a[[nm]] <- rep(NA, nrow(a))
    a[cols]
  })
  geoms <- lapply(pages, function(p) {
    terra::values(p) <- NULL
    p
  })
  v <- do.call(rbind, geoms)
  if (length(cols)) terra::values(v) <- do.call(rbind, atts)
  v
}

# Writes v to destfile through a temporary file in the same folder, then
# renames it. On error neither destfile (if new) nor the temporary file remains.
writeVectorAtomic <- function(v, destfile) {
  dir <- dirname(destfile)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  ext <- tools::file_ext(destfile)
  tmp <- tempfile(paste0(".", basename(destfile), "-"), tmpdir = dir,
                  fileext = if (nzchar(ext)) paste0(".", ext) else "")
  cleanTmp <- function() unlink(paste0(tmp, c("", "-journal", "-wal", "-shm")))
  ok <- FALSE
  on.exit(if (!ok) cleanTmp(), add = TRUE)
  terra::writeVector(v, tmp, layer = tools::file_path_sans_ext(basename(destfile)),
                     overwrite = TRUE)
  if (!file.rename(tmp, destfile)) {
    stop("arcgisLayer: could not rename ", tmp, " to ", destfile, call. = FALSE)
  }
  ok <- TRUE
  invisible(destfile)
}

#' Get a source layer
#'
#' The one way modules get a source layer. Looks `sourceKey` up in the
#' `sources` registry (with `overrides$sources`). If its `url` is an existing
#' local file (such as a test fixture), that file is read. Otherwise the layer
#' is downloaded by [reproducible::prepInputs()] with [arcgisLayer()] as its
#' download function, to `<sourceKey>.gpkg` in `destinationPath`; prepInputs
#' records the file in `CHECKSUMS.txt` and reuses it while it matches. A
#' failed download is attempted once per call and its error is reported.
#'
#' @param sourceKey A key of the `sources` registry.
#' @param destinationPath Folder for downloaded files (in a module,
#'   `inputPath(sim)`).
#' @param overrides Optional list of registry overrides; `overrides$sources`
#'   is passed to [registry()].
#' @return A `SpatVector`.
#' @export
getSourceLayer <- function(sourceKey, destinationPath, overrides = NULL) {
  stopifnot(is.character(sourceKey), length(sourceKey) == 1L)
  src <- registry("sources", overrides$sources)
  hit <- src$sourceKey == sourceKey  # outside [ ]: the column shares the name
  row <- src[hit]
  if (nrow(row) != 1L) {
    stop("getSourceLayer: unknown source ", sourceKey, "; one of ",
         paste(src$sourceKey, collapse = ", "), call. = FALSE)
  }
  layerUrl <- row$url
  if (file.exists(layerUrl)) return(terra::vect(layerUrl))

  # The dlFun contract of reproducible (checked against 3.2.1.9095):
  # - a quoted dlFun is evaluated with `targetFile` and `destinationPath`
  #   bound to the values prepInputs uses (destinationPath is the shared
  #   folder when reproducible.destinationPathShared is set);
  # - a non-NULL value is taken as the loaded object: with a character `fun`
  #   prepInputs would return arcgisLayer's path, so `fun` is a call, which
  #   is evaluated with `targetFile` = the file's full path;
  # - a NULL value makes prepInputs download `url` itself (wrong here);
  # - on error it re-evaluates the call in other frames and retries the
  #   download; arcgisDownloadOnce() makes those re-runs repeat the first
  #   error instead of downloading again.
  state <- new.env(parent = emptyenv())
  dl <- bquote(northernDisturbance:::arcgisDownloadOnce(
    .(state), .(layerUrl), file.path(destinationPath, targetFile)))
  reproducible::prepInputs(url = layerUrl, targetFile = paste0(sourceKey, ".gpkg"),
                           destinationPath = destinationPath, dlFun = dl,
                           fun = quote(terra::vect(targetFile)))
}

# arcgisLayer(url, destfile), at most once per `state`: after an error, later
# calls with the same state repeat that error without a request. destfile is
# not evaluated on a repeat.
arcgisDownloadOnce <- function(state, url, destfile) {
  if (!is.null(state$error)) stop(state$error)
  tryCatch(arcgisLayer(url, destfile), error = function(e) {
    state$error <- e
    stop(e)
  })
}
