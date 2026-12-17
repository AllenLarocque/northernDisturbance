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
#' and the result is projected to `crs`. The object-ID field is always
#' requested, so duplicate features across pages are detected.
#'
#' Records without geometry are left out. ArcGIS sends them as a geometry with
#' no coordinates (layer 181: `{"type":"LineString","coordinates":[]}`; Esri
#' JSON `"paths":[]`) or as `null`; both count. A message gives their number
#' and object IDs, and the count check is features read plus records left out
#' against the server's count. They are taken out of the page text before
#' terra reads it: on a page that mixes empty and real geometries
#' [terra::vect()] drops the real features (points, lines) or keeps the empty
#' ones as empty rows (polygons). Only a page that has empty records is
#' re-written, with numbers kept to full double precision. A layer in which no
#' record has geometry is an error.
#'
#' Requests the server cannot answer. A response can be too large to send, for a
#' page of many records or for one record with very many vertices (layer 109,
#' `ecccFireHistory`, holds both). So when a page fails (HTTP 5xx, no answer in time, an
#' ArcGIS error of 500 or more, or a body that is not JSON):
#' * a page of several records is split in four, and the parts again, down to
#'   single records; the pages after it start at the size that worked. A page
#'   that can be split gets one attempt of 60 seconds (if `fetch` has `retries`
#'   and `timeout` arguments, as [arcgisFetch()] has);
#' * a single record that fails with all the attempts of `fetch` is asked with
#'   its coordinates rounded (`geometryPrecision`) to 8, then 7, then 6
#'   decimals of a degree. That moves a vertex by less than 1 mm, 1 cm and
#'   10 cm. A message gives the record's object ID, the decimals and the
#'   largest shift. No other record is rounded;
#' * a record that still fails stops the call, naming it.
#' A request the server refuses (HTTP 4xx, an ArcGIS error below 500) stops the
#' call at once.
#'
#' Positions: the server projects to longitude/latitude, and terra back to
#' `crs`. The two steps do not use the same NAD83 to WGS 84 shift, so a layer
#' stored in `ESRI:102002` comes out about 1.27 m from its stored position
#' (measured 2026-12-17 on five layers of the sources registry: 0.74 m west,
#' 1.03 m north, the same for lines and polygons). Positions of such layers
#' relative to each other, and areas, are not affected. Reading the stored
#' coordinates would need `f=json`: GeoJSON is sent in longitude/latitude only.
#'
#' Column types come from the layer metadata's `fields`, not from what GDAL
#' guesses page by page: integer for `esriFieldTypeOID`, `SmallInteger` and
#' `Integer`; numeric for `Double` and `Single`; character for `String`,
#' `GUID` and `GlobalID`; and numeric milliseconds since 1970-01-01 UTC for
#' `Date` (the form ArcGIS sends). A column missing from the metadata takes
#' the widest type found on the pages (logical < integer < numeric <
#' character), ignoring pages where it is all `NA`.
#'
#' @param url The layer URL, ending in the layer number (no `/query`).
#' @param destfile Path of the GeoPackage to write. Its layer is named after
#'   the file.
#' @param where SQL `where` clause.
#' @param outFields Fields to return, comma-separated, or `"*"`.
#' @param crs CRS of the output.
#' @param pageSize Features per request. `NULL` uses the layer's
#'   `maxRecordCount`; a larger value is refused (the server would cut pages
#'   short).
#' @param fetch A function `fetch(url, query)` returning the response body as
#'   text, where `query` is a named list of query parameters; see
#'   [arcgisFetch()]. Replaceable for tests. A failure of the server is an
#'   error of class `arcgisServerFailure` or an error body.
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
  maxRecords <- meta$maxRecordCount
  if (is.null(pageSize)) {
    pageSize <- maxRecords
    if (is.null(pageSize)) fail("layer metadata has no maxRecordCount; give pageSize")
  }
  pageSize <- suppressWarnings(as.integer(pageSize))
  if (length(pageSize) != 1L || is.na(pageSize) || pageSize < 1L) {
    fail("pageSize must be a positive integer")
  }
  if (!is.null(maxRecords) && pageSize > maxRecords) {
    fail("pageSize ", pageSize, " is larger than the layer's maxRecordCount ",
         maxRecords)
  }
  outFields <- withObjectIdField(outFields, oid)
  fieldTypes <- esriFieldTypes(meta$fields)

  queryUrl <- paste0(url, "/query")
  count <- arcgisCheckBody(fetch(queryUrl, list(where = where, returnCountOnly = "true",
                                           f = "json")))$count
  if (is.null(count)) fail("count query returned no count")
  count <- as.integer(count)
  if (count == 0L) fail("no features match where = ", where)

  pageDir <- tempfile("arcgisPages")
  dir.create(pageDir)
  on.exit(unlink(pageDir, recursive = TRUE), add = TRUE)
  read <- readPages(fetch, queryUrl, count, pageSize, pageDir, oid,
                    list(where = where, outFields = outFields, orderByFields = oid,
                         outSR = "4326"), fail)
  pages <- Filter(Negate(is.null), lapply(read, `[[`, "vect"))
  emptyIds <- unlist(lapply(read, `[[`, "empty"), use.names = FALSE)
  nEmpty <- length(emptyIds)
  if (!length(pages)) {
    fail("no record has geometry (", nEmpty, " of ", count, " records are empty)")
  }
  v <- combinePages(pages, fieldTypes)
  if (nrow(v) + nEmpty != count) {
    fail("expected ", count, " features, got ", nrow(v), " with geometry and ",
         nEmpty, " without")
  }
  ids <- c(if (oid %in% names(v)) as.character(v[[oid, drop = TRUE]]), emptyIds)
  if (anyDuplicated(ids[!is.na(ids)])) {
    fail("duplicate ", oid, " values across pages")
  }
  if (nEmpty) reportEmptyGeometry(emptyIds, oid, url)
  v <- terra::project(v, crs)
  writeVectorAtomic(v, destfile)
  invisible(destfile)
}

# Seconds allowed for a page that can still be split. The largest pages that
# come through (about 32 MB) take about 25 s; a failure takes 105 s or more.
splitPageTimeout <- 60
# Decimals of a degree tried, in this order, for a record that fails alone.
coordinateDecimals <- c(8L, 7L, 6L)

# Reads records 1 to `count` in pages of at most `pageSize`, splitting a page
# the server cannot answer (see arcgisLayer()). `params` are the query
# parameters common to every page. Returns a list of readPage() results in
# record order.
readPages <- function(fetch, queryUrl, count, pageSize, pageDir, oid, params, fail) {
  ask <- function(off, n, ..., quick = FALSE) {
    query <- c(params, list(resultOffset = as.character(off),
                            resultRecordCount = as.character(n)), list(...))
    opts <- if (quick) {
      o <- list(timeout = splitPageTimeout, retries = 0)
      o[names(o) %in% names(formals(fetch))]
    }
    do.call(fetch, c(list(queryUrl, query), opts))
  }
  page <- function(off, n, ...) {
    readPage(ask(off, n, returnGeometry = "true", f = "geojson", ...),
             off, n, pageDir, oid, fail)
  }
  largest <- 0L  # the largest page read so far in the current range
  readRange <- function(off, n) {
    if (n == 1L) {
      out <- list(readRecord(off, page, ask, oid, fail))
      largest <<- max(largest, 1L)
      return(out)
    }
    out <- tryCatch(page(off, n, quick = TRUE), arcgisServerFailure = function(e) NULL)
    if (!is.null(out)) {
      largest <<- max(largest, n)
      return(list(out))
    }
    step <- as.integer(ceiling(n / 4))
    starts <- seq(0L, n - 1L, by = step)
    do.call(c, lapply(starts, function(s) readRange(off + s, min(step, n - s))))
  }
  out <- list()
  off <- 0L
  size <- pageSize
  while (off < count) {
    n <- min(size, count - off)
    largest <- 0L
    out <- c(out, readRange(off, n))
    off <- off + n
    if (largest < n) size <- largest
  }
  out
}

# One page's text as list(vect = its features with geometry, or NULL; empty =
# the IDs of its records without).
readPage <- function(txt, off, n, pageDir, oid, fail) {
  body <- arcgisCheckBody(txt)
  if (!is.list(body$features)) {
    fail("page at offset ", off, " has no \"features\" list")
  }
  # Records without geometry never reach terra: see dropEmptyGeometry().
  split <- dropEmptyGeometry(body, oid, off)
  if (!length(split$body$features)) {
    return(list(vect = NULL, empty = split$empty))
  }
  if (length(split$empty)) txt <- pageJson(split$body)
  pageFile <- file.path(pageDir, paste0("page", off, "_", n, ".geojson"))
  writeLines(txt, pageFile, useBytes = TRUE)
  # DATE_AS_STRING: keep GDAL from guessing dates from text; types are set
  # from the layer metadata in combinePages().
  list(vect = terra::vect(pageFile, opts = "DATE_AS_STRING=YES"), empty = split$empty)
}

# The record at offset `off`, at full precision if the server can, else with
# rounded coordinates and a message. `page` and `ask` are those of readPages().
readRecord <- function(off, page, ask, oid, fail) {
  err <- NULL
  get <- function(...) {
    tryCatch(page(off, 1L, ...), arcgisServerFailure = function(e) {
      err <<- e
      NULL
    })
  }
  out <- get()
  if (!is.null(out)) return(out)
  # Its ID, asked without the geometry the server fails on.
  id <- tryCatch({
    b <- arcgisCheckBody(ask(off, 1L, returnGeometry = "false", f = "json"))
    format(b$features[[1L]]$attributes[[oid]], scientific = FALSE)
  }, error = function(e) paste0("(unknown: record ", off + 1L, " in ", oid, " order)"))
  for (digits in coordinateDecimals) {
    out <- get(geometryPrecision = as.character(digits))
    if (is.null(out)) next
    # Rounding moves each coordinate by at most half a unit; a degree is at
    # most 111.7 km.
    shift <- sqrt(2) * 0.5 * 10^-digits * 111700
    message("arcgisLayer: the server cannot send ", oid, " ", id, " at full coordinate ",
            "precision; read with ", digits, " decimals of a degree, which moves its ",
            "vertices by less than ", format(signif(shift, 2), scientific = FALSE), " m")
    return(out)
  }
  fail("the server cannot send ", oid, " ", id, ", not even with ", digits,
       " decimals of a degree: ", conditionMessage(err))
}

# Splits a parsed GeoJSON page (as from arcgisCheckBody()) into the features
# with geometry and the IDs of those without. Returns list(body = the page
# with only the features that have geometry, empty = character vector of the
# empty records' IDs, in page order).
#
# Why (checked against terra 1.9-60, GDAL 3.8.4): a GeoJSON page that mixes
# empty (null, or no coordinates) and real geometries is read by terra::vect()
# as one layer of the type it gives the empty records ("polygons"). With the warning "Ignoring n point
# geometries" it returns only the null records. A point or line page therefore
# loses all its real features and the later rbind fails; a polygon page keeps
# the real ones but also the null records as empty rows (ecccHumanLines, layer
# 181: 8 of 30,178 records). Taking them out before terra sees the page fixes
# both.
dropEmptyGeometry <- function(body, oid, off) {
  feats <- body$features
  empty <- vapply(feats, function(f) geometryIsEmpty(f$geometry), logical(1))
  ids <- character(0)
  if (any(empty)) {
    ids <- vapply(which(empty), function(k) featureId(feats[[k]], oid, off, k),
                  character(1))
    body$features <- feats[!empty]
  }
  list(body = body, empty = ids)
}

# TRUE for a GeoJSON geometry that is null, has no coordinates (what the server
# sends for an empty polyline: {"type":"LineString","coordinates":[]}), or is a
# collection of such geometries.
geometryIsEmpty <- function(g) {
  if (is.null(g) || !length(g)) return(TRUE)
  if (identical(g$type, "GeometryCollection")) {
    return(all(vapply(g$geometries, geometryIsEmpty, logical(1))))
  }
  length(unlist(g$coordinates)) == 0L
}

# The record's object ID as text: its `oid` property, else the feature `id`,
# else its place in the page.
featureId <- function(f, oid, off, k) {
  id <- f$properties[[oid]] %||% f$id
  if (is.null(id) || length(id) != 1L || is.na(id)) {
    return(paste0("(unknown: page offset ", off, ", record ", k, ")"))
  }
  if (is.numeric(id)) format(id, scientific = FALSE, trim = TRUE) else as.character(id)
}

# JSON text of a parsed page. 17 significant digits read back as the same
# double, so coordinates and values are what the server sent.
pageJson <- function(body) {
  as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null",
                                digits = I(17)))
}

# Tells which records were left out; the IDs are shortened past `maxShown`.
reportEmptyGeometry <- function(ids, oid, url, maxShown = 50L) {
  n <- length(ids)
  more <- if (n > maxShown) paste0(", and ", n - maxShown, " more") else ""
  message("arcgisLayer: left out ", n, " record", if (n != 1L) "s",
          " without geometry (", oid, " ", paste(utils::head(ids, maxShown), collapse = ", "),
          more, "): ", url)
}

# outFields with the object-ID field added when it is not "*" and lacks it.
withObjectIdField <- function(outFields, oid) {
  stopifnot(is.character(outFields), length(outFields) == 1L)
  f <- trimws(strsplit(outFields, ",", fixed = TRUE)[[1]])
  if ("*" %in% f || oid %in% f) return(outFields)
  paste(c(f[nzchar(f)], oid), collapse = ",")
}

# Named character vector: field name to R class, from the layer metadata's
# `fields`. Field types without a mapping are left out.
esriFieldTypes <- function(fields) {
  map <- c(esriFieldTypeOID = "integer", esriFieldTypeSmallInteger = "integer",
           esriFieldTypeInteger = "integer", esriFieldTypeDouble = "numeric",
           esriFieldTypeSingle = "numeric", esriFieldTypeString = "character",
           esriFieldTypeGUID = "character", esriFieldTypeGlobalID = "character",
           esriFieldTypeDate = "date")
  if (!length(fields)) return(character(0))
  nm <- vapply(fields, function(f) as.character(f$name %||% NA), character(1))
  ty <- vapply(fields, function(f) as.character(f$type %||% NA), character(1))
  keep <- !is.na(nm) & ty %in% names(map)
  stats::setNames(unname(map[ty[keep]]), nm[keep])
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Fetch an ArcGIS REST response
#'
#' The default `fetch` of [arcgisLayer()]: a GET request with a timeout. A
#' request that fails with HTTP 5xx, a timeout or a connection error is
#' retried up to `retries` times, waiting `backoff`, `2 * backoff`,
#' `4 * backoff`, ... seconds; so is an HTTP 200 body whose top-level `"error"`
#' has a code of 500 or more (ArcGIS reports server-side failures, such as a
#' query timeout, that way). It stops without retrying on any other status
#' than 200 (such as 4xx) or on a body error with a code below 500.
#'
#' A failure of the server (after the retries), or a body that is not JSON (a
#' server can send an HTML error page with HTTP 200), is an error of class
#' `arcgisServerFailure`; [arcgisLayer()] then asks for less.
#'
#' @param url Request URL, without a query string.
#' @param query Named list of query parameters, each a single non-`NA` value
#'   (URL-encoded here).
#' @param timeout Seconds allowed for each attempt.
#' @param retries Retries after the first attempt.
#' @param backoff Seconds before the first retry; doubled for each next one.
#' @return The response body as a UTF-8 string.
#' @export
arcgisFetch <- function(url, query = list(), timeout = 300, retries = 3,
                        backoff = 1) {
  url <- arcgisQueryUrl(url, query)
  attempt <- 0L
  repeat {
    res <- tryCatch(arcgisRequest(url, timeout), error = function(e) e)
    retryable <- if (inherits(res, "error")) {
      TRUE
    } else if (res$status_code == 200L) {
      # ArcGIS reports server-side failures (such as a query timeout) as
      # HTTP 200 with {"error":{"code":5xx}}; those are retried too.
      isTRUE(arcgisErrorCode(responseText(res)) >= 500)
    } else {
      res$status_code >= 500L
    }
    if (!retryable || attempt >= retries) break
    Sys.sleep(backoff * 2^attempt)
    attempt <- attempt + 1L
  }
  tries <- if (attempt) paste0(", after ", attempt + 1L, " attempts") else ""
  if (inherits(res, "error")) {
    arcgisServerFailure("arcgisFetch: request failed: ", conditionMessage(res), " (",
                        url, tries, ")")
  }
  if (res$status_code != 200L) {
    arcgisStatusError(res$status_code, url, tries)
  }
  txt <- responseText(res)
  tryCatch(arcgisCheckBody(txt), error = function(e) {
    e$message <- paste0(conditionMessage(e), tries)
    stop(e)  # keeps its class
  })
  txt
}

# An error saying that the server failed, as opposed to refusing the request.
arcgisServerFailure <- function(...) {
  stop(structure(class = c("arcgisServerFailure", "error", "condition"),
                 list(message = paste0(...), call = NULL)))
}

# The error for an HTTP status other than 200: 5xx is a failure of the server.
arcgisStatusError <- function(status, url, tries) {
  err <- if (status >= 500L) arcgisServerFailure else function(...) stop(..., call. = FALSE)
  err("arcgisFetch: HTTP ", status, " (", url, tries, ")")
}

responseText <- function(res) {
  txt <- rawToChar(res$content)
  Encoding(txt) <- "UTF-8"
  txt
}

# The top-level error code of an ArcGIS response, or NA if there is none (or
# the body is not JSON). Only short bodies are parsed: an error body is small,
# and a large page is checked once, by arcgisCheckBody().
arcgisErrorCode <- function(txt) {
  if (nchar(txt, type = "bytes") > 65536L) return(NA_integer_)
  body <- tryCatch(jsonlite::parse_json(txt, simplifyVector = FALSE),
                   error = function(e) NULL)
  if (!is.list(body) || is.null(names(body)) || !"error" %in% names(body)) {
    return(NA_integer_)
  }
  suppressWarnings(as.integer(body$error$code[1]))
}

# url with query appended. Each query entry must be one non-NA value.
arcgisQueryUrl <- function(url, query) {
  if (!length(query)) return(url)
  if (!is.list(query) || is.null(names(query)) || any(!nzchar(names(query)))) {
    stop("arcgisFetch: query must be a named list", call. = FALSE)
  }
  bad <- !vapply(query, function(x) {
    is.atomic(x) && length(x) == 1L && !is.na(x)
  }, logical(1))
  if (any(bad)) {
    stop("arcgisFetch: query entries must be single non-NA values: ",
         paste(names(query)[bad], collapse = ", "), call. = FALSE)
  }
  vals <- vapply(query, as.character, character(1))
  paste0(url, "?", paste0(names(query), "=", curl::curl_escape(vals),
                          collapse = "&"))
}

# One GET request: list with status_code and content, or a curl error.
arcgisRequest <- function(url, timeout) {
  h <- curl::new_handle(timeout = timeout, connecttimeout = 60, failonerror = FALSE)
  curl::curl_fetch_memory(url, handle = h)
}

# Stops if txt is not JSON or has a top-level "error"; returns the parsed body.
# Not JSON, or an error code of 500 or more, is a failure of the server.
arcgisCheckBody <- function(txt) {
  force(txt)  # a failing fetch() must error here, not inside the tryCatch below
  body <- tryCatch(jsonlite::parse_json(txt, simplifyVector = FALSE),
                   error = function(e) {
                     arcgisServerFailure("ArcGIS response is not JSON: ",
                                         substr(txt, 1, 200))
                   })
  if (is.list(body) && !is.null(names(body)) && "error" %in% names(body)) {
    e <- body$error
    code <- suppressWarnings(as.integer(e$code[1]))
    err <- if (isTRUE(code >= 500L)) arcgisServerFailure else
      function(...) stop(..., call. = FALSE)
    err("ArcGIS error ", paste(e$code, collapse = ""), ": ",
        paste(c(e$message, unlist(e$details)), collapse = "; "))
  }
  invisible(body)
}

# rbind for pages read separately. terra's rbind keeps the first page's column
# types and silently coerces the rest (2.5 into an integer column becomes 2), and
# GDAL guesses types page by page (an all-null column is character, a date-like
# string is POSIXct). Each column is therefore set to its type from the layer
# metadata (`fieldTypes`, see esriFieldTypes()); a column not in the metadata
# takes the widest type of its non-NA pages (logical < integer < numeric <
# character). A value that would be lost in conversion stops.
combinePages <- function(pages, fieldTypes = character(0)) {
  atts <- lapply(pages, function(p) terra::as.data.frame(p))
  cols <- unique(unlist(lapply(atts, names)))
  ladder <- c("logical", "integer", "numeric", "character")
  for (nm in cols) {
    to <- fieldTypes[nm]
    if (is.na(to)) {
      cls <- unique(unlist(lapply(atts, function(a) {
        if (nm %in% names(a) && !all(is.na(a[[nm]]))) class(a[[nm]])[1] else NULL
      })))
      if (!length(cls)) cls <- "logical"
      if (!all(cls %in% ladder)) {
        stop("arcgisLayer: column ", nm, " has incompatible types across pages: ",
             paste(cls, collapse = ", "), call. = FALSE)
      }
      to <- ladder[max(match(cls, ladder))]
    }
    atts <- lapply(atts, function(a) {
      if (nm %in% names(a)) a[[nm]] <- asFieldType(a[[nm]], to, nm)
      a
    })
  }
  atts <- lapply(atts, function(a) {
    for (nm in setdiff(cols, names(a))) {
      a[[nm]] <- asFieldType(rep(NA, nrow(a)), fieldTypes[nm] %|NA|% "logical", nm)
    }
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

`%|NA|%` <- function(a, b) if (is.na(a)) b else unname(a)

# Converts column x to `to` ("logical", "integer", "numeric", "character" or
# "date" = numeric ms since 1970-01-01 UTC). Stops if a non-NA value would
# become NA or change.
asFieldType <- function(x, to, nm) {
  out <- if (all(is.na(x))) {
    switch(to, logical = rep(NA, length(x)), integer = rep(NA_integer_, length(x)),
           character = rep(NA_character_, length(x)), rep(NA_real_, length(x)))
  } else if (to == "date") {
    if (inherits(x, "POSIXt") || inherits(x, "Date")) {
      as.numeric(as.POSIXct(x, tz = "UTC")) * 1000
    } else if (is.character(x)) {
      iso <- sub("Z$", "", sub("T", " ", x, fixed = TRUE))
      as.numeric(as.POSIXct(iso, tz = "UTC", optional = TRUE)) * 1000
    } else {
      suppressWarnings(as.numeric(x))
    }
  } else if (inherits(x, "POSIXt") || inherits(x, "Date")) {
    NULL  # a date-like value for a non-date field: stop below
  } else {
    suppressWarnings(switch(to, logical = as.logical(x), integer = as.integer(x),
                            numeric = as.numeric(x), character = as.character(x)))
  }
  lost <- is.null(out) || any(is.na(out) & !is.na(x)) ||
    (to == "integer" && is.numeric(x) && any(out != x, na.rm = TRUE))
  if (lost) {
    stop("arcgisLayer: column ", nm, " (", class(x)[1], ") cannot be read as ", to,
         call. = FALSE)
  }
  out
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
#' local file (such as a test fixture), that file is read and projected to
#' `ESRI:102002`, like a downloaded layer (a file without a CRS stops). Otherwise the layer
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
  if (file.exists(layerUrl)) {
    v <- terra::vect(layerUrl)
    # A record without geometry among real ones makes terra::vect() return only
    # the empty records (see dropEmptyGeometry()). A local file is not
    # rewritten, so the loss is stopped, not left silent.
    nFile <- nrow(terra::vect(layerUrl, proxy = TRUE))
    if (nrow(v) != nFile) {
      stop("getSourceLayer: terra read ", nrow(v), " of ", nFile, " records of ",
           layerUrl, " for ", sourceKey, "; records without geometry next to real ",
           "ones make it drop the others. Remove the empty records from the file.",
           call. = FALSE)
    }
    # A GeoPackage stores a missing CRS as "Undefined geographic SRS" (lon/lat
    # on an unknown datum), so that counts as no CRS too.
    crsName <- terra::crs(v, describe = TRUE)$name
    if (terra::crs(v) == "" || isTRUE(grepl("^Undefined", crsName))) {
      stop("getSourceLayer: local file for ", sourceKey, " has no CRS: ", layerUrl,
           call. = FALSE)
    }
    return(terra::project(v, "ESRI:102002"))
  }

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
  # The head is `northernDisturbance::` so the call resolves in any frame.
  # Not `:::` (an R CMD check NOTE), and not the function object itself:
  # reproducible's call handling fails on a non-name head ("'match' requires
  # vector arguments"), even on success.
  state <- new.env(parent = emptyenv())
  dl <- bquote(northernDisturbance::arcgisDownloadOnce(
    .(state), .(layerUrl), file.path(destinationPath, targetFile)))
  reproducible::prepInputs(url = layerUrl, targetFile = paste0(sourceKey, ".gpkg"),
                           destinationPath = destinationPath, dlFun = dl,
                           fun = quote(terra::vect(targetFile)))
}

#' Download a layer at most once (internal)
#'
#' The download function [getSourceLayer()] gives to
#' [reproducible::prepInputs()]: [arcgisLayer()] at most once per `state`.
#' After an error, later calls with the same state repeat that error without
#' a request, and `destfile` is not evaluated. Exported only so the quoted
#' call can name it with `::`.
#'
#' @param state An environment, one per download.
#' @param url Layer URL.
#' @param destfile GeoPackage path.
#' @return `destfile`, invisibly.
#' @keywords internal
#' @export
arcgisDownloadOnce <- function(state, url, destfile) {
  if (!is.null(state$error)) stop(state$error)
  tryCatch(arcgisLayer(url, destfile), error = function(e) {
    state$error <- e
    stop(e)
  })
}
