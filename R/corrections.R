#' Corrections of single source records
#'
#' Some source records are known to be wrong in a way the type mapping cannot
#' see, such as a remediation area that is a past mine site. The
#' `recordCorrections` registry lists them, one row per record and field:
#' `sourceKey` (a key of the sources registry), `sourceID` (the record's ID as
#' the adapter stores it in the feature's `sourceID`), `field` (one of
#' [correctionFields()]) and the new `value`, with `source` and `evidence`.
#'
#' **Where they apply.** Every adapter ([adaptCLDFFootprint()], [adaptILC()],
#' [adaptILCAfterECCC()], [adaptECCC()], [adaptECCCFireHistory()]) applies them
#' itself, once the record's ID and its mapped type are known and before any
#' decision that depends on the type: the ILC label and code agreement, line
#' widths, the zone rule and priority, and which zone the source supplies. So
#' the features an adapter returns are corrected, whether it is called
#' directly or through [runAdapters()]. Features saved before corrections
#' existed are not: build them again from their layers.
#'
#' **Which features.** A row applies to every feature whose `sourceID` is the
#' row's and whose source is in the row's **record namespace**. A source's
#' namespace is its `recordNamespace` in the sources registry, or its own key
#' if that is empty or only white space (of any kind, Unicode spaces
#' included; a namespace with other characters is kept as it is). A namespace is only a name, shared by the sources that hold
#' the same records with the same ID field (`ilcAreasAfterECCC` is in namespace
#' `ilcAreas`); no source of that key need be in the build. These are the versions of one record: the features of that
#' ID in the sources of one namespace, each with its own `featureID`. Within one
#' layer, an adapter gives each ID one feature (a repeated ID stops it as a
#' duplicate `featureID`). As a baseline value, a correction holds in every
#' year of the feature.
#'
#' **Fields.** `type`: the feature's `type` becomes `value`, a type of the
#' disturbanceTypes registry of the same metric group (human or fire);
#' `sourceType` keeps the source's label. Where the type changes, the zone the
#' source record supplies for its old type is not used: the zone comes from the
#' new type's rule. Where it does not change, the record keeps its zone. A
#' corrected feature names the fields set in its `corrected` column (see
#' [featureColumns()]), whether or not the value changed.
#'
#' **Checks.** The registry is checked by [validateRegistry()] (duplicate rows,
#' unknown fields, missing values). Then: two rows for one record and field in
#' one namespace stop, also when the record is absent; a value the field's
#' handler refuses stops. The shipped rows (`corrections = NULL`) name sources
#' of the shipped sources registry; a shipped row whose namespace has no source
#' in the build's sources is unused, and its value is not checked. A table
#' given by the caller must name sources of the build's sources registry (an
#' unknown `sourceKey` stops), and all its values are checked. The table is
#' checked at the start of every adapter call and build, also when every layer
#' is empty. Every call checks and uses the table it is given: [runAdapters()]
#' checks its own once and hands that copy to its adapters, and no call sees
#' the table of another; `types = NULL` checks against the shipped disturbanceTypes. Messages name
#' the rows (`sourceKey / sourceID / field`).
#'
#' @name recordCorrections
NULL

# The correction handlers, one per field: the one place a field is defined.
# check(value, types): TRUE where a value is refused; refused: the message.
# apply(attr, i, value, types, rows, fail): the attribute table with rows i set
# to value; rows are the correction keys (for messages). It returns the table
# and `changed`, TRUE where a value changed (one per row of attr).
correctionHandlers <- list(
  type = list(
    check = function(value, types) !value %in% types$type,
    refused = "value is not a disturbanceTypes type",
    apply = function(attr, i, value, types, rows, fail) {
      old <- attr$type[i]
      group <- function(t) types$metricGroup[match(t, types$type)]
      bad <- !is.na(group(old)) & group(old) != group(value)
      if (any(bad)) {
        fail("a type correction may not change the metricGroup of a feature: ",
             idList(paste0(rows[bad], " = ", value[bad], " (", attr$featureID[i][bad],
                           " is ", old[bad], ")")))
      }
      changed <- logical(nrow(attr))
      changed[i] <- old != value
      data.table::set(attr, i = i, j = "type", value = value)
      list(attr = attr, changed = changed)
    }
  )
)

#' Fields a record correction can change
#'
#' The values allowed in the `field` column of the `recordCorrections`
#' registry and in the `corrected` column of the features: the fields that
#' have a correction handler (see [recordCorrections]). A new field is one new
#' handler.
#'
#' @return A character vector. `type`: the feature's type becomes `value`.
#' @export
correctionFields <- function() {
  names(correctionHandlers)
}

# Empty, or only white space in the Unicode sense: the POSIX space class, the
# separators (\p{Z}, with the no-break and other Unicode spaces), vertical tab,
# form feed and next line.
blankPattern <- "^[[:space:]\\p{Z}\\x{0B}\\x{0C}\\x{85}]*$"

# The record namespace of each source key: its recordNamespace, or itself
# where that is NA, empty or blank (blankPattern). Any other value is kept as
# it is, with the white space inside or around it.
recordNamespaces <- function(keys, sources) {
  ns <- sources$recordNamespace[match(keys, sources$sourceKey)]
  own <- is.na(ns) | grepl(blankPattern, ns, perl = TRUE)
  ns[own] <- keys[own]
  ns
}

# The corrections table, checked, with each row's `namespace`, `key` and
# `inBuild`. NULL: the shipped registry, whose rows resolve against the shipped
# sources; a shipped row is in the build when a source of the build's catalog
# is in its namespace, and only those rows have their values checked. Rows given
# by the caller must name sources of the catalog and are all checked. types
# NULL: the shipped disturbanceTypes registry. The result is a copy: a later
# change of the caller's table does not reach it.
resolveCorrections <- function(corrections, sources, types, caller) {
  fail <- function(...) stop(caller, ": recordCorrections: ", ..., call. = FALSE)
  types <- types %||% registry("disturbanceTypes")
  shipped <- is.null(corrections)
  if (shipped) corrections <- registry("recordCorrections")
  stopifnot(is.data.frame(corrections))
  validateRegistry("recordCorrections", corrections)
  # A new table of plain columns: no attribute of the input is carried over.
  rc <- data.table::as.data.table(lapply(
    stats::setNames(nm = names(registryColumns("recordCorrections"))),
    function(j) as.vector(corrections[[j]])))
  key <- keyString(rc, registryKeys()$recordCorrections)
  defs <- if (shipped) registry("sources") else sources
  bad <- !rc$sourceKey %in% defs$sourceKey
  if (any(bad)) {
    fail("unknown sourceKey (not in the ", if (shipped) "shipped " else "",
         "sources registry): ", idList(key[bad]))
  }
  ns <- recordNamespaces(rc$sourceKey, defs)
  inBuild <- if (shipped) ns %in% recordNamespaces(sources$sourceKey, sources) else
    rep(TRUE, nrow(rc))
  for (f in unique(rc$field[inBuild])) {
    on <- inBuild & rc$field == f
    bad <- correctionHandlers[[f]]$check(rc$value[on], types)
    if (any(bad)) {
      fail(correctionHandlers[[f]]$refused, ": ",
           idList(paste0(key[on][bad], " = ", rc$value[on][bad])))
    }
  }
  data.table::set(rc, j = "namespace", value = ns)
  data.table::set(rc, j = "key", value = key)
  data.table::set(rc, j = "inBuild", value = inBuild)
  id <- rc[, c("namespace", "sourceID", "field"), with = FALSE]
  twice <- duplicated(id) | duplicated(id, fromLast = TRUE)
  if (any(twice)) {
    fail("two corrections of one record and field (one record namespace): ",
         idList(key[twice]))
  }
  rc
}

# Applies resolved corrections `rc` (see resolveCorrections()) to the
# attribute rows of an adapter (columns featureID, type, source, sourceID at
# least). Returns the rows with `corrected`, and `changed`: per field, TRUE
# where a value changed.
correctRecords <- function(attr, rc, sources, types, caller) {
  fail <- function(...) stop(caller, ": recordCorrections: ", ..., call. = FALSE)
  types <- types %||% registry("disturbanceTypes")
  rc <- rc[rc$inBuild]
  attr <- data.table::copy(data.table::as.data.table(attr))
  if (!"corrected" %in% names(attr)) data.table::set(attr, j = "corrected", value = NA_character_)
  changed <- list()
  if (!nrow(rc) || !nrow(attr)) return(list(attr = attr, changed = changed))
  # Namespace and ID matched as separate values.
  rec <- data.table::data.table(namespace = recordNamespaces(attr$source, sources),
                                sourceID = attr$sourceID)
  for (f in correctionFields()) {
    r <- rc[rc$field == f]
    m <- r[rec, on = c("namespace", "sourceID"), which = TRUE, mult = "first"]
    i <- which(!is.na(m))
    if (!length(i)) next
    out <- correctionHandlers[[f]]$apply(attr, i, r$value[m[i]], types, r$key[m[i]], fail)
    attr <- out$attr
    changed[[f]] <- out$changed
    prev <- attr$corrected[i]
    data.table::set(attr, i = i, j = "corrected",
                    value = ifelse(is.na(prev), f, paste(prev, f, sep = "|")))
    # (i is not empty here, so ifelse() returns character.)
  }
  done <- !is.na(attr$corrected)
  if (any(done)) {
    message(caller, ": ", sum(done), " records corrected (recordCorrections): ",
            idList(attr$featureID[done]))
  }
  list(attr = attr, changed = changed)
}

# TRUE where the corrections changed a feature's type.
typeChanged <- function(cr) cr$changed$type %||% logical(nrow(cr$attr))

# The use of each correction row in a build: `nFeatures` (features of the
# record that carry the field in `corrected`) and `usage` (applied;
# noFeatureRetained: a layer of its namespace was adapted, but no feature of the
# record came out of it, because the record was absent or the adapter left it
# out; sourceNotInBuild: no layer of its namespace was adapted). Gives one
# message for the unused rows. `rc`: from resolveCorrections().
correctionUsage <- function(features, rc, sources, searched, caller) {
  a <- features$attr
  ns <- recordNamespaces(a$source, sources)
  done <- a$corrected
  done[is.na(done)] <- ""
  fields <- strsplit(done, "|", fixed = TRUE)
  n <- vapply(seq_len(nrow(rc)), function(k) {
    on <- which(ns == rc$namespace[k] & a$sourceID == rc$sourceID[k])
    sum(vapply(fields[on], function(f) rc$field[k] %in% f, logical(1)))
  }, integer(1))
  inSearch <- rc$inBuild & rc$namespace %in% recordNamespaces(searched, sources)
  usage <- ifelse(n > 0L, "applied", ifelse(inSearch, "noFeatureRetained", "sourceNotInBuild"))
  out <- rc[, names(registryColumns("recordCorrections")), with = FALSE]
  data.table::set(out, j = "nFeatures", value = n)
  data.table::set(out, j = "usage", value = usage)
  if (any(n == 0L)) {
    part <- function(u, label) {
      if (any(usage == u)) paste0(label, ": ", idList(rc$key[usage == u]))
    }
    message(caller, ": recordCorrections not used (", sum(n == 0L), "); ",
            paste(c(part("noFeatureRetained", "no matching feature retained from the layers searched"),
                    part("sourceNotInBuild", "source not in this build")), collapse = "; "))
  }
  out
}
