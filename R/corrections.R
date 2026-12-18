#' Fields a record correction can change
#'
#' The values allowed in the `field` column of the `recordCorrections`
#' registry, and in the `corrected` column of the features (see
#' [featureColumns()]). Each has one branch in [applyRecordCorrections()].
#'
#' @return A character vector. `type`: the feature's type becomes `value`, a
#'   type of the disturbanceTypes registry.
#' @export
correctionFields <- function() {
  c("type")
}

#' Apply corrections of single source records
#'
#' Some source records are known to be wrong in a way the type mapping cannot
#' see, such as a remediation area that is a past mine site. The
#' `recordCorrections` registry lists them, one row per record and field:
#' `sourceKey` (a key of the sources registry), `sourceID` (the record's ID as
#' the adapter stores it in the feature's `sourceID`), `field` (one of
#' [correctionFields()]) and the new `value`, with `source` and `evidence`.
#' [runAdapters()] calls this function once, on the merged output of all
#' adapters, before anything reads the features' types.
#'
#' A correction applies to every feature of the record: every feature whose
#' `sourceID` is the row's and whose `source` is the row's `sourceKey`, or
#' another source key with the same `url` in `sources` (the same layer read by
#' another adapter, such as `ilcAreas` and `ilcAreasAfterECCC`). As a baseline
#' value it holds in every year of the feature.
#'
#' `type`: the feature's `type` becomes `value`; `sourceType` keeps the
#' source's label. The feature's zone overrides (from its source record, for
#' the old type) are dropped, so its zone comes from the rule of its new type.
#' A type correction may not move a feature between metric groups (human and
#' fire).
#'
#' Each corrected feature names the fields corrected in its `corrected` column.
#'
#' @param features A `disturbanceFeatures` object.
#' @param overrides A zone-override table (see [validateOverrides()]).
#' @param corrections A recordCorrections registry (see [registry()]).
#' @param sources The sources registry the `sourceKey`s are checked against.
#' @param types The disturbanceTypes registry the new types are checked
#'   against.
#' @return A list of `features` and `overrides` (validated again when a
#'   correction applied), and
#'   `corrections`: the corrections table with a column `nFeatures`, the number
#'   of features each row corrected. Stops, naming the rows, on an invalid
#'   registry (see [validateRegistry()]: duplicate rows, unknown fields), an
#'   unknown `sourceKey`, a type that is not in `types` or is of another
#'   metric group than the feature's type, and a feature corrected in one
#'   field by two rows. A correction whose record is not in `features` (a study
#'   area may not contain it) is not an error: a message lists those rows, and
#'   their `nFeatures` is 0.
#' @export
applyRecordCorrections <- function(features, overrides = emptyOverrides(),
                                   corrections = registry("recordCorrections"),
                                   sources = registry("sources"),
                                   types = registry("disturbanceTypes")) {
  stopifnot(inherits(features, "disturbanceFeatures"), is.data.frame(corrections),
            is.data.frame(types))
  fail <- function(...) stop("applyRecordCorrections: ", ..., call. = FALSE)
  validateRegistry("recordCorrections", corrections)
  features <- upgradeFeatures(features)
  rc <- data.table::copy(data.table::as.data.table(corrections))
  key <- keyString(rc, registryKeys()$recordCorrections)

  bad <- !rc$sourceKey %in% sources$sourceKey
  if (any(bad)) fail("unknown sourceKey (not in the sources registry): ", idList(key[bad]))
  if (any(rc$field == "type")) {
    bad <- rc$field == "type" & !rc$value %in% types$type
    if (any(bad)) {
      fail("value is not a disturbanceTypes type: ",
           idList(paste0(key[bad], " = ", rc$value[bad])))
    }
  }

  a <- features$attr
  # The source keys of the layer of each row: those with the same url.
  url <- sources$url[match(rc$sourceKey, sources$sourceKey)]
  hits <- lapply(seq_len(nrow(rc)), function(i) {
    keys <- if (is.na(url[i])) rc$sourceKey[i] else
      sources$sourceKey[!is.na(sources$url) & sources$url == url[i]]
    which(a$source %in% unique(c(rc$sourceKey[i], keys)) & a$sourceID %in% rc$sourceID[i])
  })
  data.table::set(rc, j = "nFeatures", value = lengths(hits))

  rows <- rep(seq_len(nrow(rc)), lengths(hits))
  hit <- unlist(hits)
  twice <- duplicated(paste(hit, rc$field[rows])) |
    duplicated(paste(hit, rc$field[rows]), fromLast = TRUE)
  if (any(twice)) {
    fail("features corrected twice in one field: ",
         idList(paste0(a$featureID[hit[twice]], " (", key[rows[twice]], ")")))
  }

  type <- a$type
  for (field in unique(rc$field[rows])) {
    on <- rc$field[rows] == field
    i <- hit[on]
    r <- rows[on]
    switch(field,
      type = {
        group <- function(t) types$metricGroup[match(t, types$type)]
        bad <- group(type[i]) != group(rc$value[r])
        if (any(bad, na.rm = TRUE)) {
          fail("a type correction may not change the metricGroup of a feature: ",
               idList(paste0(key[r][bad], " = ", rc$value[r][bad], " (", a$featureID[i][bad],
                             " is ", type[i][bad], ")")))
        }
        type[i] <- rc$value[r]
      },
      fail("no branch for field ", field)
    )
  }

  if (length(hit)) {
    a <- data.table::copy(a)
    data.table::set(a, j = "type", value = type)
    fields <- tapply(rc$field[rows], hit, function(f) unique(f), simplify = FALSE)
    at <- as.integer(names(fields))
    old <- a$corrected[at]
    data.table::set(a, i = at, j = "corrected", value = vapply(seq_along(at), function(k) {
      prev <- if (is.na(old[k])) character(0) else strsplit(old[k], "|", fixed = TRUE)[[1]]
      f <- unique(c(prev, fields[[k]]))
      paste(correctionFields()[correctionFields() %in% f], collapse = "|")
    }, ""))
    features$attr <- a
    retyped <- a$featureID[unique(hit[rc$field[rows] == "type"])]
    dropped <- overrides$featureID %in% retyped
    message("applyRecordCorrections: ", nrow(rc) - sum(rc$nFeatures == 0L),
            " corrections applied to ", length(unique(hit)), " features",
            if (any(dropped)) paste0("; zone overrides dropped for the retyped features ",
                                     idList(overrides$featureID[dropped])))
    overrides <- overrides[!dropped, , drop = FALSE]
    features <- validateFeatures(features, types = types)
    validateOverrides(overrides, features)
  }
  unused <- rc$nFeatures == 0L
  if (any(unused)) {
    message("applyRecordCorrections: ", sum(unused), " corrections whose record is not in ",
            "the features (a study area may not contain it): ", idList(key[unused]))
  }
  list(features = features, overrides = overrides, corrections = rc)
}
