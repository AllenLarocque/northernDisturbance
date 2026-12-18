#' Registry key columns
#'
#' Registries are data tables shipped in `inst/registries/` (one CSV each).
#' Each row is identified by its key columns.
#'
#' @return A named list: registry name to a character vector of its key
#'   column(s).
#' @export
registryKeys <- function() {
  list(
    studyAreas = "studyArea",
    unitSets = "unitSet",
    frameworkUnits = c("framework", "unitSet", "metric"),
    herds = "herd",
    sources = "sourceKey",
    typeMaps = c("sourceFamily", "sourceType"),
    disturbanceTypes = "type",
    zoiRules = c("type", "framework", "variant"),
    frameworks = c("framework", "variant"),
    thresholds = c("framework", "unit", "metric", "tier"),
    generatorMaps = c("type", "geometry"),
    recordCorrections = c("sourceKey", "sourceID", "field")
  )
}

#' Registry columns
#'
#' The columns of a registry, in order, with the R class of each. Year-valued
#' columns (the `sources` coverage years) are stored as `numeric` and checked
#' to be whole years. Every
#' registry ends with `source` and `evidence`; a row whose `source` is empty
#' is an assumption.
#'
#' @param name A registry name, one of `names(registryKeys())`.
#' @return A named character vector: column name to R class.
#' @export
registryColumns <- function(name) {
  chr <- "character"
  num <- "numeric"
  cols <- switch(
    checkRegistryName(name, "registryColumns"),
    # extentSource: the sources key of the layer giving the study-area extent;
    # unitSets: the unitSets keys reported in it, "|"-separated.
    studyAreas = c(studyArea = chr, jurisdiction = chr, extentSource = chr,
                   unitSets = chr, crs = chr, resM = num),
    # A set of reporting units: the polygons of unitsSource, named by the
    # values of unitField, or one unit named unitConst (exactly one of the two).
    unitSets = c(unitSet = chr, unitsSource = chr, unitField = chr,
                 unitConst = chr),
    # Whether a framework's metric is tiered on a unit set (assignTier()).
    # unitFilter: "|"-separated unit names that limit the rows tiered; NA for
    # every unit of the set.
    frameworkUnits = c(framework = chr, unitSet = chr, metric = chr,
                       tiered = "logical", unitFilter = chr),
    herds = c(herd = chr, ecotype = chr, rangeSource = chr, frameworks = chr),
    # coverageStart, coverageEnd: the years the source covers (whole years;
    # NA until read from the live layer). For a snapshot, coverageEnd is its
    # vintage (the year the layer was made), set at source level, never
    # inferred from records. fireKind: `snapshot` or `annual` for a fire
    # inventory, NA for every other source (see checkFireInputs()).
    # inventory: the inventory the source belongs to (several sources, such as
    # a lines and an areas layer, can make one inventory); NA is the source
    # key. coverageGroup: inventories of one group are alternatives over the
    # same ground, never counted together; NA is the inventory (see
    # sourceInventories() and checkInventories()).
    # checksum, accessed: for a source read once by a person, such as a plan
    # document (no adapter): the SHA-256 of the file read and the date it was
    # fetched (YYYY-MM-DD). Empty for the live layers.
    # recordNamespace: the name of the ID space of the source's records (see
    # ?recordCorrections), shared by sources that hold the same records with
    # the same ID field; NA, empty or blank is the source's own key. It is only a name: no
    # source of that key need be in the table.
    sources = c(sourceKey = chr, url = chr, geometry = chr, licence = chr,
                jurisdiction = chr, adapter = chr, coverageStart = num,
                coverageEnd = num, fireKind = chr, inventory = chr,
                coverageGroup = chr, checksum = chr, accessed = chr,
                recordNamespace = chr),
    # defersToCodeClass: for a label that can sit on a coded feature (a bridge),
    # the disturbanceTypes class(es), "|"-separated, whose code type wins over
    # the label's type (see adaptILC()).
    typeMaps = c(sourceFamily = chr, sourceType = chr, type = chr,
                 defersToCodeClass = chr),
    # metricGroup: how the type counts in percent metrics and the fire window,
    # `human` or `fire` (see metricGroupLevels()); independent of `class`.
    # recoveryRule: see parseRecoveryRule(). inUse: FALSE for a type closed by
    # definition (mineClosed): an active feature of it reads as inactive.
    # operatingLife: empty, or fixedLife:<N> / fixedLife:<N>><newType>, the
    # life of a simulated feature (see parseOperatingLife() and statusAt()).
    disturbanceTypes = c(type = chr, class = chr, metricGroup = chr, defaultWidthM = num,
                         recoveryRule = chr, inUse = "logical", operatingLife = chr,
                         vegSeverity = num,
                         vegSeverityBasis = chr, vegPrescription = chr),
    # countsStatus: the statuses in which the type counts, "|"-separated
    # values of statusLevels(), or the whole value `none`: the type never
    # counts in this variant (see buildInfluence() and resolveZoiRules()).
    zoiRules = c(type = chr, framework = chr, variant = chr, zoiM = num,
                 zoiMaxM = num, priority = num, countsStatus = chr),
    frameworks = c(framework = chr, variant = chr, parentVariant = chr,
                   metric = chr, bufferRule = chr, mergeRule = chr, fireTreatment = chr,
                   specialFun = chr, methodVerified = "logical",
                   # zoiScale: the variant's own factor on every zone width (rule,
                   # range and feature override), never inherited; NA is 1 (see
                   # frameworkMethod() and variantZoiRules()).
                   zoiScale = num,
                   # "|"-separated inventories and feature origins the framework
                   # counts, inherited along the variant chain (see
                   # checkInventories()).
                   countsInventories = chr, countsOrigins = chr),
    # A tier holds lower <= value < upper, or value <= upper when
    # upperInclusive is TRUE; the next tier's lower is then exclusive (see
    # assignTier()).
    # metric: the frameworkMetrics metric the thresholds apply to (a unit has
    # one ladder, for one metric).
    thresholds = c(framework = chr, unit = chr, metric = chr, tier = chr,
                   tierOrder = num, lower = num, upper = num,
                   upperInclusive = "logical", units = chr),
    # How a feature type is sent to the anthroDisturbance_Generator
    # `disturbanceList` (see featuresToDisturbanceList()): the list position
    # `dataName` / `dataClass`, taken from a geometry set (`lines` or
    # `polygons`) only. `simulatable`: the out direction may assign this type to
    # features the generator makes in that class (see disturbanceListToFeatures()).
    generatorMaps = c(type = chr, geometry = chr, dataName = chr, dataClass = chr,
                      simulatable = "logical"),
    # A correction of one source record (see ?recordCorrections): the
    # record `sourceID` of source `sourceKey` (as the adapter stores them), the
    # `field` corrected (one of correctionFields()) and its new `value`.
    recordCorrections = c(sourceKey = chr, sourceID = chr, field = chr, value = chr)
  )
  c(cols, source = chr, evidence = chr)
}

# Stops unless name is a single known registry name; returns it.
checkRegistryName <- function(name, caller) {
  if (length(name) != 1L || !is.character(name) || !name %in% names(registryKeys())) {
    stop(caller, ": unknown registry: ", paste(name, collapse = ", "),
         "; one of ", paste(names(registryKeys()), collapse = ", "), call. = FALSE)
  }
  name
}

#' Read a registry
#'
#' Reads a registry from the package's `registries` folder, with each column
#' at the class given by [registryColumns()] and empty fields as `NA`. Each
#' row of `overrides` replaces the row with the same key, or is appended.
#' The result is checked with [validateRegistry()].
#'
#' Overrides may be partial rows. The key columns are required. A column
#' absent from the override table is taken from the shipped row; a column
#' present is taken as given for every row of that table, `NA` included (so
#' an override table that lists `recoveryRule` with `NA` clears it on all its
#' rows). A row whose key is not in the shipped registry is a new row and the
#' table must carry every column, except `frameworks` `zoiScale`: a new row may
#' omit it and then takes 1, so tables written before the column still work.
#'
#' @param name A registry name, one of `names(registryKeys())`.
#' @param overrides Optional `data.frame` with the key columns and any of the
#'   registry's other columns (any order). All-`NA` logical columns and
#'   integer columns are converted to the registry's class.
#' @param unitSets For `frameworkUnits` and `studyAreas`: the effective
#'   unitSets registry their references are checked against (see
#'   [validateRegistry()]); `NULL` for the shipped one.
#' @return A `data.table`.
#' @export
registry <- function(name, overrides = NULL, unitSets = NULL) {
  checkRegistryName(name, "registry")
  path <- system.file("registries", paste0(name, ".csv"),
                      package = "northernDisturbance")
  if (!nzchar(path)) {
    stop("registry: file not found for registry ", name, call. = FALSE)
  }
  dt <- readRegistryFile(name, path)
  if (!is.null(overrides)) {
    dt <- applyOverrides(name, dt, overrides, unitSets = unitSets)
  }
  validateRegistry(name, dt, unitSets = unitSets)
  dt
}

# Reads one registry CSV with the registry's column classes.
readRegistryFile <- function(name, path) {
  cols <- registryColumns(name)
  # fread reads a quoted empty field ("") as "", not NA; asColumnClass()
  # turns it into NA. Avoid embedded (doubled) quotes in evidence text.
  dt <- data.table::fread(path, colClasses = unname(cols),
                          na.strings = c("", "NA"), encoding = "UTF-8")
  if (!identical(names(dt), names(cols))) {
    stop("registry: ", name, ".csv columns must be, in order: ",
         paste(names(cols), collapse = ", "), call. = FALSE)
  }
  # fread of a header-only file gives logical columns; set every class.
  for (nm in names(cols)) {
    data.table::set(dt, j = nm, value = asColumnClass(dt[[nm]], cols[[nm]]))
  }
  dt
}

# Coerces a column read from CSV, or an all-NA/integer override column, to cl.
# Empty strings in character columns become NA.
asColumnClass <- function(col, cl) {
  if (cl == "character" && is.character(col)) {
    col[!is.na(col) & col == ""] <- NA_character_
    return(col)
  }
  if (cl == "numeric" && is.double(col)) return(col)
  if (cl == "logical" && is.logical(col)) return(col)
  if (allNALogical(col) || (cl == "numeric" && is.integer(col))) {
    return(switch(cl, character = as.character(col), numeric = as.double(col),
                  logical = as.logical(col)))
  }
  col
}

# Defaults, per registry, of columns a new override row may omit (see
# applyOverrides()).
newRowDefaults <- list(frameworks = list(zoiScale = 1))

# Replaces rows of dt that share a key with a row of ov; appends the rest.
# ov may be partial: key columns are required; a column absent from ov is
# taken from the row of dt with the same key; a column present is taken as
# given on every row of ov, NA included. A key not in dt is a new row and ov
# must then carry every column.
applyOverrides <- function(name, dt, ov, unitSets = NULL) {
  stopifnot(is.data.frame(ov))
  fail <- function(...) stop("registry: ", name, " overrides: ", ..., call. = FALSE)
  cols <- registryColumns(name)
  keys <- registryKeys()[[name]]
  ov <- data.table::copy(data.table::as.data.table(ov))
  if (anyDuplicated(names(ov))) fail("duplicate column names")
  unknown <- setdiff(names(ov), names(cols))
  if (length(unknown)) {
    fail("unknown columns ", idList(unknown), "; the columns are: ",
         paste(names(cols), collapse = ", "))
  }
  noKey <- setdiff(keys, names(ov))
  if (length(noKey)) {
    fail("key columns are required: missing ", idList(noKey))
  }
  for (nm in names(ov)) {
    data.table::set(ov, j = nm, value = asColumnClass(ov[[nm]], cols[[nm]]))
  }
  for (k in keys) {
    bad <- which(is.na(ov[[k]]) | ov[[k]] == "")
    if (length(bad)) fail("key column ", k, " has missing values (rows ", idList(bad), ")")
  }
  dupKey <- duplicated(ov[, keys, with = FALSE])
  if (any(dupKey)) {
    fail("duplicate key (", paste(keys, collapse = " / "), "): ",
         idList(keyString(ov, keys)[dupKey]))
  }
  m <- dt[ov[, keys, with = FALSE], on = keys, which = TRUE, mult = "first"]
  fresh <- is.na(m)
  # Columns added after a registry's first release: a new row that omits one
  # takes its default (tables written before the column keep working); an
  # existing row takes the shipped value, as for any absent column.
  for (nm in setdiff(names(newRowDefaults[[name]]), names(ov))) {
    v <- asColumnClass(dt[[nm]][m], cols[[nm]])
    v[fresh] <- newRowDefaults[[name]][[nm]]
    data.table::set(ov, j = nm, value = v)
  }
  absent <- setdiff(names(cols), names(ov))
  if (length(absent) && any(fresh)) {
    fail("a new row (", idList(keyString(ov, keys)[fresh]), ") needs every column; ",
         "columns missing from the override table: ", idList(absent))
  }
  for (nm in absent) {
    data.table::set(ov, j = nm, value = asColumnClass(dt[[nm]][m], cols[[nm]]))
  }
  data.table::setcolorder(ov, names(cols))
  validateRegistry(name, ov, unitSets = unitSets, .partial = TRUE)
  rbind(dt[!ov, on = keys], ov)
}

# The unitSets registry to check references against: the shipped one for NULL;
# a supplied table is validated (columns, keys, definitions) before use.
effectiveUnitSets <- function(unitSets) {
  if (is.null(unitSets)) return(registry("unitSets"))
  stopifnot(is.data.frame(unitSets))
  validateRegistry("unitSets", unitSets)
  unitSets
}

# One string per row: the key columns joined by " / ". For messages only.
keyString <- function(dt, keys) {
  do.call(paste, c(lapply(keys, function(k) dt[[k]]), sep = " / "))
}

#' Check a registry table
#'
#' @param name A registry name, one of `names(registryKeys())`.
#' @param dt A `data.frame` holding the registry.
#' @param unitSets A unitSets registry that `frameworkUnits` and `studyAreas`
#'   references are checked against; `NULL` for the shipped one. Pass the
#'   effective table when an override defines a new unit set.
#' @return `dt`, invisibly. Stops on columns that differ from
#'   [registryColumns()] (names, order or class), a missing (`NA` or empty)
#'   key value, a duplicate key, a row with neither `source` nor `evidence`
#'   (an assumption must say so in `evidence`), for `sources`, an `adapter`
#'   that is not `<function>:<argument>` or is used by two sources, a
#'   `checksum` that is not a 64-digit hexadecimal SHA-256 or an `accessed`
#'   that is not a date written `YYYY-MM-DD` (both may be `NA`), for
#'   `typeMaps`, a `defersToCodeClass` that is not a class of the shipped
#'   disturbanceTypes registry, and, for `zoiRules`, a
#'   negative `zoiM`, `zoiMaxM < zoiM`, or a `countsStatus` entry
#'   (pipe-separated) that is empty or not in [statusLevels()] (`none`, the
#'   type never counts, is allowed only as the whole value), and, for
#'   `unitSets`, a missing `unitsSource` or not exactly one of `unitField` and
#'   `unitConst`, and, for `frameworkUnits`, a missing `tiered` or a `unitFilter` on
#'   an untiered row, and, for `thresholds`, a missing `upperInclusive`, `tierOrder` or `metric`, and, for
#'   `frameworks`, a `zoiScale` that is not a finite number above 0, a
#'   `bufferRule` that is not `byType` or `uniform:<M>`, a `mergeRule` that is
#'   not `unionPrecedence` or `unionFire`, a `fireTreatment` that is not `separate` or `merged:<N>`
#'   (N a whole number of years, 1 to 200), and, for
#'   `recordCorrections`, a `field` that is not one of [correctionFields()] or a
#'   missing `value`, and, for
#'   `disturbanceTypes`, a `recoveryRule` that [parseRecoveryRule()] rejects, an
#'   `operatingLife` that [parseOperatingLife()] rejects or whose new type is
#'   not a type of the table, a missing `inUse`, or a
#'   `metricGroup` that is missing or not `human` or `fire`.
#' @param .partial Internal: `TRUE` for the rows of an override table, whose
#'   references to other rows (an `operatingLife` new type) are checked once
#'   the table is merged.
#' @export
validateRegistry <- function(name, dt, unitSets = NULL, .partial = FALSE) {
  checkRegistryName(name, "validateRegistry")
  stopifnot(is.data.frame(dt))
  fail <- function(...) stop("validateRegistry: ", name, ": ", ..., call. = FALSE)
  cols <- registryColumns(name)
  if (!identical(names(dt), names(cols))) {
    fail("columns must be, in order: ", paste(names(cols), collapse = ", "))
  }
  wrong <- names(cols)[!vapply(names(cols), function(nm) {
    hasColumnClass(dt[[nm]], cols[[nm]])
  }, logical(1))]
  if (length(wrong)) {
    fail("column class: ", paste0(wrong, " should be ", cols[wrong], collapse = "; "))
  }
  isMissing <- function(x) is.na(x) | x == ""
  keys <- registryKeys()[[name]]
  for (k in keys) {
    bad <- which(isMissing(dt[[k]]))
    if (length(bad)) {
      fail("key column ", k, " has missing values (rows ", idList(bad), ")")
    }
  }
  key <- keyString(dt, keys)
  dup <- duplicated(data.table::as.data.table(dt)[, keys, with = FALSE])
  if (any(dup)) {
    fail("duplicate key (", paste(keys, collapse = " / "), "): ", idList(key[dup]))
  }
  bad <- isMissing(dt$source) & isMissing(dt$evidence)
  if (any(bad)) {
    fail("rows with neither source nor evidence (label assumptions in evidence): ",
         idList(key[bad]))
  }
  if (name == "sources") {
    # adapter is "<function>:<argument>" (see sourceAdapters()).
    bad <- !is.na(dt$adapter) & !grepl(adapterPattern, dt$adapter)
    if (any(bad)) {
      fail("adapter must be <function>:<argument> (both R names): ", idList(key[bad]))
    }
    dup <- !is.na(dt$adapter) & duplicated(dt$adapter)
    if (any(dup)) {
      fail("duplicate adapter (two sources would be passed as one argument): ",
           idList(paste0(key[dup], " = ", dt$adapter[dup])))
    }
    bad <- !is.na(dt$checksum) & !grepl("\\A[0-9A-Fa-f]{64}\\z", dt$checksum, perl = TRUE)
    if (any(bad)) {
      fail("checksum must be a SHA-256 (64 hexadecimal digits) or empty: ", idList(key[bad]))
    }
    bad <- !is.na(dt$accessed) &
      (!grepl("\\A[0-9]{4}-[0-9]{2}-[0-9]{2}\\z", dt$accessed, perl = TRUE) |
         is.na(as.Date(dt$accessed, format = "%Y-%m-%d")))
    if (any(bad)) {
      fail("accessed must be a date written YYYY-MM-DD, or empty: ", idList(key[bad]))
    }
    for (col in c("coverageStart", "coverageEnd")) {
      bad <- !is.na(dt[[col]]) & (!is.finite(dt[[col]]) | dt[[col]] != round(dt[[col]]))
      if (any(bad)) {
        fail("coverage years must be whole numbers (", col, "): ", idList(key[bad]))
      }
    }
    bad <- !is.na(dt$coverageStart) & !is.na(dt$coverageEnd) &
      dt$coverageStart > dt$coverageEnd
    if (any(bad)) fail("coverageStart is after coverageEnd: ", idList(key[bad]))
    bad <- !is.na(dt$fireKind) & !dt$fireKind %in% c("snapshot", "annual")
    if (any(bad)) {
      fail("fireKind must be snapshot, annual or empty: ",
           idList(paste0(key[bad], " = ", dt$fireKind[bad])))
    }
    # One invariant: (sourceKey, adapter, fireKind) of a fire source must be an
    # allowed combination. A shipped fire key has exactly its shipped adapter
    # and kind; any other source using a fire adapter must have that adapter's
    # kind. The two are checked independently, so a swap fails on both.
    isEmpty <- function(v) is.na(v)
    same <- function(a, b) (isEmpty(a) & isEmpty(b)) | (!isEmpty(a) & !isEmpty(b) & a == b)
    ki <- match(dt$sourceKey, fireSourceTriples$sourceKey)
    badKey <- !is.na(ki) & !(same(dt$adapter, fireSourceTriples$adapter[ki]) &
                               same(dt$fireKind, fireSourceTriples$fireKind[ki]))
    if (any(badKey)) {
      fail("a shipped fire source must keep its adapter and fireKind (",
           idList(paste0(fireSourceTriples$sourceKey, ": ", fireSourceTriples$adapter,
                         " / ", fireSourceTriples$fireKind)), "): ",
           idList(paste0(key[badKey], " = ", ifelse(is.na(dt$adapter[badKey]), "NA", dt$adapter[badKey]),
                         " / ", ifelse(is.na(dt$fireKind[badKey]), "NA", dt$fireKind[badKey]))))
    }
    ai <- match(dt$adapter, fireSourceTriples$adapter)
    badAd <- !is.na(ai) & !same(dt$fireKind, fireSourceTriples$fireKind[ai])
    if (any(badAd)) {
      fail("fireKind does not match the adapter (adaptECCC:fire is snapshot, ",
           "adaptECCCFireHistory:fire is annual): ", idList(key[badAd]))
    }
    # inventory and coverageGroup: single names; an inventory sits in one group.
    for (col in c("inventory", "coverageGroup")) {
      bad <- !is.na(dt[[col]]) & (dt[[col]] == "" | grepl("|", dt[[col]], fixed = TRUE))
      if (any(bad)) {
        fail(col, " must be one name without '|' (or empty for the default): ",
             idList(key[bad]))
      }
    }
    si <- sourceInventories(dt)
    grpOf <- tapply(si$coverageGroup, si$inventory, function(g) sort(unique(g)))
    bad <- names(grpOf)[lengths(grpOf) > 1L]
    if (length(bad)) {
      fail("an inventory must sit in one coverageGroup: ",
           idList(vapply(bad, function(i) paste0(i, " in ", paste(grpOf[[i]], collapse = " and ")),
                         "")))
    }
    # No override lets two shipped alternatives count together.
    msg <- shippedInventoryProblem(si)
    if (!is.null(msg)) fail(msg)
    # Coverage is a range of real years.
    b <- yearBounds()
    for (col in c("coverageStart", "coverageEnd")) {
      bad <- !is.na(dt[[col]]) & (dt[[col]] < b[1] | dt[[col]] > b[2])
      if (any(bad)) {
        fail(col, " must be a year from ", b[1], " to ", b[2], ": ",
             idList(paste0(key[bad], " = ", dt[[col]][bad])))
      }
    }
  }
  if (name == "recordCorrections") {
    bad <- !dt$field %in% correctionFields()
    if (any(bad)) {
      fail("field must be one of ", paste(correctionFields(), collapse = ", "), ": ",
           idList(key[bad]))
    }
    bad <- isMissing(dt$value)
    if (any(bad)) fail("value is missing: ", idList(key[bad]))
  }
  if (name == "typeMaps" && any(!is.na(dt$defersToCodeClass))) {
    # Checked against the shipped disturbanceTypes registry.
    cls <- strsplit(dt$defersToCodeClass, "|", fixed = TRUE)
    known <- registry("disturbanceTypes")$class
    bad <- vapply(cls, function(x) !all(is.na(x)) && !all(x %in% known), logical(1))
    if (any(bad)) {
      fail("defersToCodeClass is not a disturbanceTypes class: ",
           idList(paste0(key[bad], " = ", dt$defersToCodeClass[bad])))
    }
  }
  if (name == "disturbanceTypes") {
    for (i in seq_len(nrow(dt))) {
      tryCatch(parseRecoveryRule(dt$recoveryRule[i]), error = function(e) {
        fail("recoveryRule of ", key[i], ": ", conditionMessage(e))
      })
    }
    bad <- is.na(dt$inUse)
    if (any(bad)) fail("inUse must be TRUE or FALSE: ", idList(key[bad]))
    for (i in seq_len(nrow(dt))) {
      life <- tryCatch(parseOperatingLife(dt$operatingLife[i]), error = function(e) {
        fail("operatingLife of ", key[i], ": ", conditionMessage(e))
      })
      if (!.partial && !is.na(life$newType) && !life$newType %in% dt$type) {
        fail("operatingLife of ", key[i], ": new type ", life$newType,
             " is not a type of the registry")
      }
      if (!.partial && !is.na(life$newType) &&
          (dt$metricGroup[i] %in% "fire") !=
            (dt$metricGroup[match(life$newType, dt$type)] %in% "fire")) {
        fail("operatingLife of ", key[i], ": new type ", life$newType, " is in another ",
             "fire group (metricGroup fire); an expiry may not move a feature into or out ",
             "of fire")
      }
    }
  }
  if (name == "generatorMaps") {
    bad <- !dt$geometry %in% c("lines", "polygons")
    if (any(bad)) {
      fail("geometry must be lines or polygons (other geometries are never sent): ",
           idList(key[bad]))
    }
    bad <- isMissing(dt$dataName) | isMissing(dt$dataClass) |
      grepl("/", dt$dataName, fixed = TRUE) | grepl("/", dt$dataClass, fixed = TRUE)
    if (any(bad)) {
      fail("dataName and dataClass are needed, without '/': ", idList(key[bad]))
    }
    bad <- is.na(dt$simulatable)
    if (any(bad)) fail("simulatable must be TRUE or FALSE: ", idList(key[bad]))
    cls <- paste0(dt$dataName, "/", dt$dataClass)
    nGeom <- tapply(dt$geometry, cls, function(g) length(unique(g)))
    if (any(nGeom > 1L)) {
      fail("a class takes one geometry (a SpatVector holds one geometry type): ",
           idList(names(nGeom)[nGeom > 1L]))
    }
    nCls <- tapply(cls, dt$type, function(cl) length(unique(cl)))
    if (any(nCls > 1L)) {
      fail("a type maps to one class: ", idList(names(nCls)[nCls > 1L]))
    }
  }
  if (name == "unitSets") {
    bad <- isMissing(dt$unitsSource) | isMissing(dt$unitField) == isMissing(dt$unitConst)
    if (any(bad)) {
      fail("each unit set needs a unitsSource and exactly one of unitField and ",
           "unitConst: ", idList(key[bad]))
    }
  }
  if (name == "frameworkUnits") {
    bad <- is.na(dt$tiered)
    if (any(bad)) fail("tiered must be TRUE or FALSE: ", idList(key[bad]))
    known <- effectiveUnitSets(unitSets)$unitSet
    bad <- !dt$unitSet %in% known
    if (any(bad)) {
      fail("undefined unit set (not in unitSets): ", idList(unique(dt$unitSet[bad])))
    }
    bad <- !is.na(dt$unitFilter) & (!dt$tiered | dt$unitFilter == "" |
      grepl("^\\||\\|\\||\\|$", dt$unitFilter))
    if (any(bad)) {
      fail("unitFilter needs tiered TRUE and non-empty |-separated units: ",
           idList(key[bad]))
    }
  }
  if (name == "studyAreas") {
    bad <- isMissing(dt$extentSource) | isMissing(dt$unitSets) |
      grepl("^\\||\\|\\||\\|$", dt$unitSets)
    if (any(bad)) {
      fail("extentSource and a |-separated unitSets are needed: ", idList(key[bad]))
    }
    refs <- strsplit(dt$unitSets, "|", fixed = TRUE)
    known <- effectiveUnitSets(unitSets)$unitSet
    undefined <- setdiff(unlist(refs), known)
    if (length(undefined)) {
      fail("undefined unit set (not in unitSets): ", idList(undefined))
    }
  }
  if (name == "thresholds") {
    bad <- is.na(dt$upperInclusive)
    if (any(bad)) fail("upperInclusive must be TRUE or FALSE: ", idList(key[bad]))
    bad <- is.na(dt$tierOrder)
    if (any(bad)) fail("tierOrder is missing: ", idList(key[bad]))
    bad <- isMissing(dt$metric)
    if (any(bad)) fail("metric is missing: ", idList(key[bad]))
  }
  if (name == "frameworks") {
    br <- dt$bufferRule
    bad <- !is.na(br) & br != "byType" &
      !(grepl("^uniform:[0-9]+(\\.[0-9]+)?$", br) & suppressWarnings(
        as.numeric(sub("^uniform:", "", br))) > 0)
    if (any(bad)) {
      fail("bufferRule must be byType or uniform:<M> (M > 0): ",
           idList(paste0(key[bad], " = ", br[bad])))
    }
    mr <- dt$mergeRule
    bad <- !is.na(mr) & !mr %in% c("unionPrecedence", "unionFire")
    if (any(bad)) {
      fail("mergeRule must be unionPrecedence or unionFire: ",
           idList(paste0(key[bad], " = ", mr[bad])))
    }
    for (col in c("countsInventories", "countsOrigins")) {
      v <- dt[[col]]
      bad <- !is.na(v) & (v == "" | grepl("^\\||\\|\\||\\|$", v))
      if (any(bad)) {
        fail(col, " must be |-separated names with none empty: ",
             idList(paste0(key[bad], " = ", v[bad])))
      }
    }
    bad <- !is.na(dt$zoiScale) & !(is.finite(dt$zoiScale) & dt$zoiScale > 0)
    if (any(bad)) {
      fail("zoiScale must be a finite number above 0 (or empty for 1): ",
           idList(paste0(key[bad], " = ", dt$zoiScale[bad])))
    }
    org <- unique(unlist(strsplit(dt$countsOrigins[!is.na(dt$countsOrigins)], "|", fixed = TRUE)))
    bad <- setdiff(org, originLevels())
    if (length(bad)) {
      fail("countsOrigins must be from ", paste(originLevels(), collapse = ", "), ": ",
           idList(bad))
    }
    ft <- dt$fireTreatment
    bad <- !is.na(ft) & !vapply(ft, function(v) {
      !inherits(try(parseFireTreatment(v), silent = TRUE), "try-error")
    }, logical(1))
    if (any(bad)) {
      fail("fireTreatment must be separate or merged:<N> (N whole years, ",
           "1 to ", maxFireWindowYears, "): ", idList(paste0(key[bad], " = ", ft[bad])))
    }
  }
  if (name == "disturbanceTypes") {
    bad <- is.na(dt$metricGroup) | !dt$metricGroup %in% metricGroupLevels()
    if (any(bad)) {
      fail("metricGroup must be one of ", paste(metricGroupLevels(), collapse = ", "),
           ": ", idList(key[bad]))
    }
  }
  if (name == "zoiRules") {
    bad <- !is.na(dt$zoiM) & dt$zoiM < 0
    if (any(bad)) fail("zoiM must be >= 0: ", idList(key[bad]))
    bad <- !is.na(dt$zoiMaxM) & (is.na(dt$zoiM) | dt$zoiMaxM < dt$zoiM)
    if (any(bad)) fail("zoiMaxM < zoiM (or zoiM missing): ", idList(key[bad]))
    cs <- dt$countsStatus[!is.na(dt$countsStatus)]
    empty <- cs == "" | grepl("^\\||\\|\\||\\|$", cs)
    if (any(empty)) {
      fail("countsStatus has an empty entry: ", idList(cs[empty]))
    }
    # `none` (the type never counts) is a whole value, not a status.
    entries <- strsplit(cs[!neverCounts(cs)], "|", fixed = TRUE)
    mixed <- vapply(entries, function(v) "none" %in% v, logical(1))
    if (any(mixed)) {
      fail("countsStatus none must stand alone (it means the type never counts): ",
           idList(vapply(entries[mixed], paste, "", collapse = "|")))
    }
    unknown <- setdiff(unlist(entries), statusLevels())
    if (length(unknown)) {
      fail("countsStatus entries must be in statusLevels(): ", idList(unknown))
    }
  }
  invisible(dt)
}

# TRUE where a zoiRules countsStatus says the type never counts. `none` is the
# whole value (validateRegistry() refuses it in a list).
neverCounts <- function(countsStatus) countsStatus %in% "none"

#' Variant chain of a framework
#'
#' Follows `parentVariant` from `variant` up to the root variant (the one with
#' no parent).
#'
#' @param framework A framework name.
#' @param variant A variant of `framework`.
#' @param frameworks A frameworks registry (see [registry()]).
#' @return A character vector: `variant`, its parent, and so on to the root.
#'   Stops with `"variant chain loops"` if a variant recurs, or
#'   `"unknown parent variant"` if a parent is not a variant of `framework`.
#' @export
variantChain <- function(framework, variant, frameworks = registry("frameworks")) {
  stopifnot(length(framework) == 1L, length(variant) == 1L)
  validateRegistry("frameworks", frameworks)
  # Logical index built outside `[`: inside `[.data.table`, `framework` would
  # be the column, not this argument.
  keep <- frameworks$framework == framework
  fw <- frameworks[keep, , drop = FALSE]
  if (!variant %in% fw$variant) {
    stop("variantChain: unknown variant ", variant, " of framework ", framework,
         call. = FALSE)
  }
  chain <- variant
  repeat {
    parent <- fw$parentVariant[fw$variant == chain[length(chain)]][1]
    if (is.na(parent)) break
    if (parent %in% chain) {
      stop("variantChain: variant chain loops: ",
           paste(c(chain, parent), collapse = " -> "),
           " (framework ", framework, ")", call. = FALSE)
    }
    if (!parent %in% fw$variant) {
      stop("variantChain: unknown parent variant ", parent, " of variant ",
           chain[length(chain)], " (framework ", framework, ")", call. = FALSE)
    }
    chain <- c(chain, parent)
  }
  chain
}

# Stops (via fail) unless types is a disturbanceTypes table with a declared,
# supported metricGroup for every type in `needed`. Shared by buildInfluence()
# and the percent branch of unitMetrics().
checkMetricGroups <- function(types, needed, fail) {
  if (!is.data.frame(types) || !all(c("type", "metricGroup") %in% names(types))) {
    fail("types must be a disturbanceTypes registry with columns type and metricGroup")
  }
  needed <- unique(as.character(needed))
  absent <- setdiff(needed, types$type)
  if (length(absent)) {
    fail("counting types not in disturbanceTypes: ", idList(absent),
         "; add them to the disturbanceTypes registry")
  }
  g <- types$metricGroup[match(needed, types$type)]
  bad <- is.na(g) | !g %in% metricGroupLevels()
  if (any(bad)) {
    fail("disturbanceTypes metricGroup must be one of ",
         paste(metricGroupLevels(), collapse = ", "), " for types: ", idList(needed[bad]))
  }
  invisible(TRUE)
}

# The groups a disturbance type can count in, for percent metrics, the fire
# window and precedence. Later: thaw, insect.
metricGroupLevels <- function() c("human", "fire")

# Longest fire window, in years, that merged:<N> accepts.
maxFireWindowYears <- 200L

#' Parse a fireTreatment
#'
#' The one parser of the `fireTreatment` field of the frameworks registry, used
#' by [validateRegistry()] and [buildInfluence()].
#'
#' @param fireTreatment A single string: `separate` or `merged:<N>`, N a whole
#'   number of years from 1 to 200, or `NA` (not stated by the variant or any
#'   ancestor).
#' @return A list: `treatment` (`"separate"`, `"merged"`, or `"unspecified"`
#'   for `NA`) and `windowYears` (`NA_integer_` unless `merged`, then N).
#'   Only an explicit `separate` removes fire in [buildInfluence()];
#'   `unspecified` applies no window and keeps fire.
#' @export
parseFireTreatment <- function(fireTreatment) {
  bad <- function() {
    stop("fireTreatment must be separate or merged:<N> (N whole years, 1 to ",
         maxFireWindowYears, "), not ", paste(format(fireTreatment), collapse = ", "),
         call. = FALSE)
  }
  if (length(fireTreatment) != 1L) bad()
  if (is.na(fireTreatment)) {
    return(list(treatment = "unspecified", windowYears = NA_integer_))
  }
  if (identical(fireTreatment, "separate")) {
    return(list(treatment = "separate", windowYears = NA_integer_))
  }
  if (!is.character(fireTreatment) || !grepl("^merged:[1-9][0-9]{0,2}$", fireTreatment)) bad()
  n <- as.integer(sub("^merged:", "", fireTreatment))
  if (n > maxFireWindowYears) bad()
  list(treatment = "merged", windowYears = n)
}

#' The method of a framework variant
#'
#' Reads the method fields of a variant, inherited along [variantChain()]:
#' `metric`, `bufferRule`, `mergeRule`, `fireTreatment`, `specialFun`,
#' `countsInventories` and `countsOrigins` come
#' from the most specific variant of the chain where they are not `NA`. A
#' child variant therefore lists only the fields it changes. `methodVerified`
#' is the variant's own, never inherited (an `NA` gives `FALSE`), and so is
#' `zoiScale` (an `NA` gives `1`): a child of a scaling variant is not scaled
#' unless it says so.
#'
#' @param framework A framework name.
#' @param variant A variant of `framework`.
#' @param frameworks A frameworks registry (see [registry()]).
#' @return A one-row `data.table` with `framework`, `variant`, the seven
#'   inherited fields, `methodVerified` and `zoiScale`. Stops on an unknown
#'   framework or variant.
#' @export
frameworkMethod <- function(framework, variant, frameworks = registry("frameworks")) {
  chain <- variantChain(framework, variant, frameworks)
  keep <- frameworks$framework == framework
  fw <- frameworks[keep, , drop = FALSE]
  fw <- fw[match(chain, fw$variant), , drop = FALSE]
  first <- function(col) {
    v <- fw[[col]]
    v <- v[!is.na(v)]
    if (length(v)) v[1L] else NA_character_
  }
  data.table::data.table(
    framework = framework, variant = variant,
    metric = first("metric"), bufferRule = first("bufferRule"),
    mergeRule = first("mergeRule"), fireTreatment = first("fireTreatment"),
    specialFun = first("specialFun"),
    countsInventories = first("countsInventories"),
    countsOrigins = first("countsOrigins"),
    methodVerified = isTRUE(fw$methodVerified[1L]),
    zoiScale = if (is.na(fw$zoiScale[1L])) 1 else as.double(fw$zoiScale[1L]))
}

#' Zone-of-influence rules for a framework variant
#'
#' Resolves the rules along [variantChain()]: for each type, the row of the
#' most specific variant wins. A user variant therefore lists only the rows
#' it changes.
#'
#' This holds for `countsStatus` `none` (the type never counts) too: a child
#' variant inherits it without a word. A variant that counts a type its parent
#' does not must list its own row for that type, with a `countsStatus` and, for
#' a zone above 0, a `priority`.
#'
#' @param framework A framework name.
#' @param variant A variant of `framework`.
#' @param rules A zoiRules registry (see [registry()]).
#' @param frameworks A frameworks registry.
#' @return A `data.table` with the columns of `rules`, one row per type,
#'   ordered by type. `variant` is the variant each row came from.
#' @export
resolveZoiRules <- function(framework, variant, rules = registry("zoiRules"),
                            frameworks = registry("frameworks")) {
  validateRegistry("zoiRules", rules)
  chain <- variantChain(framework, variant, frameworks = frameworks)
  r <- data.table::as.data.table(rules)
  # Logical index built outside `[` (see variantChain()).
  keep <- r$framework == framework & r$variant %in% chain
  r <- r[keep]
  rank <- match(r$variant, chain)
  r <- r[order(r$type, rank)]
  r[!duplicated(r$type)]
}

#' Sample zone-of-influence widths
#'
#' Rules with a range (`zoiMaxM` not `NA`) get a width drawn uniformly
#' between `zoiM` and `zoiMaxM`; the others keep `zoiM`. The global random
#' number stream is left exactly as it was (`.Random.seed` is restored, or
#' removed if it did not exist).
#'
#' @param rules A `data.frame` with numeric columns `zoiM` and `zoiMaxM`,
#'   such as the result of [resolveZoiRules()].
#' @param seed A single integer seed for [set.seed()].
#' @return A copy of `rules` as a `data.table` with a numeric column
#'   `zoiUsedM`.
#' @export
sampleZoi <- function(rules, seed) {
  stopifnot(is.data.frame(rules), all(c("zoiM", "zoiMaxM") %in% names(rules)),
            length(seed) == 1L, !is.na(seed))
  env <- globalenv()
  had <- exists(".Random.seed", envir = env, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = env, inherits = FALSE)
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  }, add = TRUE)
  set.seed(seed)
  out <- data.table::copy(data.table::as.data.table(rules))
  used <- as.double(out$zoiM)
  ranged <- !is.na(out$zoiMaxM)
  # Vectorised runif draws the same values as one runif(1, ...) per row.
  used[ranged] <- stats::runif(sum(ranged), out$zoiM[ranged], out$zoiMaxM[ranged])
  data.table::set(out, j = "zoiUsedM", value = used)
  out
}

#' Zone-of-influence rules of a variant, sampled and scaled
#'
#' The rules [buildInfluence()] uses: [resolveZoiRules()], then [sampleZoi()]
#' with `seed`, then every width times the variant's `zoiScale` (see
#' [frameworkMethod()]). `zoiM`, `zoiMaxM` and `zoiUsedM` are all scaled, so a
#' ranged rule from 1000 to 2000 m under a `zoiScale` of 2 reads 2000 to 4000 m
#' and its draw is exactly twice the draw of an unscaled variant with the same
#' rules and seed (the draw is made on the unscaled range, then scaled). The
#' call stops if a scaled draw falls outside its scaled range.
#'
#' @param framework,variant The framework variant.
#' @param seed A single integer seed for [sampleZoi()]: one per replicate, the
#'   same for every variant, so the variants of a replicate share its draw.
#' @param rules A zoiRules registry.
#' @param frameworks A frameworks registry.
#' @return The result of [sampleZoi()] with `zoiM`, `zoiMaxM` and `zoiUsedM`
#'   scaled and a column `zoiScale`.
#' @export
variantZoiRules <- function(framework, variant, seed = 1L, rules = registry("zoiRules"),
                            frameworks = registry("frameworks")) {
  s <- frameworkMethod(framework, variant, frameworks)$zoiScale
  r <- sampleZoi(resolveZoiRules(framework, variant, rules, frameworks), seed)
  for (col in c("zoiM", "zoiMaxM", "zoiUsedM")) {
    data.table::set(r, j = col, value = as.double(r[[col]]) * s)
  }
  data.table::set(r, j = "zoiScale", value = rep(s, nrow(r)))
  ranged <- !is.na(r$zoiMaxM)
  bad <- ranged & (r$zoiUsedM < r$zoiM | r$zoiUsedM > r$zoiMaxM)
  if (any(bad)) {
    stop("variantZoiRules: scaled draws outside their scaled range for types: ",
         idList(r$type[bad]), " (framework ", framework, ", variant ", variant, ")",
         call. = FALSE)
  }
  r
}

#' Check a list of registry overrides
#'
#' Modules take `registryOverrides`: a named list of data tables, named by
#' registry, passed to [registry()] as `overrides`. This checks the shape
#' only; [registry()] checks each table.
#'
#' @param ov `NULL`, or a named list whose names are in
#'   `names(registryKeys())`.
#' @param caller Name used to prefix error messages (usually the module).
#' @return `ov`, unchanged. Stops if `ov` is not `NULL` or a named list (a
#'   `data.frame` is not accepted), or has an empty, `NA`, duplicate or
#'   unknown registry name.
#' @export
checkRegistryOverrides <- function(ov, caller = "module") {
  if (is.null(ov)) return(NULL)
  known <- names(registryKeys())
  nms <- names(ov)
  if (!is.list(ov) || is.data.frame(ov) || is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    stop(caller, ": registryOverrides must be a named list of data.tables, named by ",
         "registry (", paste(known, collapse = ", "), "), with no empty or NA name",
         call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop(caller, ": registryOverrides has a duplicate registry name: ",
         paste(unique(nms[duplicated(nms)]), collapse = ", "),
         "; put all overrides of a registry in one table", call. = FALSE)
  }
  bad <- setdiff(names(ov), known)
  if (length(bad)) {
    stop(caller, ": registryOverrides has unknown registry name(s): ",
         paste(bad, collapse = ", "), "; one of ", paste(known, collapse = ", "),
         call. = FALSE)
  }
  ov
}

# The shipped fire sources: key, adapter and fireKind move together (see
# validateRegistry()).
fireSourceTriples <- data.frame(
  sourceKey = c("ecccFire40", "ecccFireHistory"),
  adapter = c("adaptECCC:fire", "adaptECCCFireHistory:fire"),
  fireKind = c("snapshot", "annual"), stringsAsFactors = FALSE)

# The inventory of each shipped disturbance source. The inventories of one set
# describe the same ground (human) or the same fire, so only one may count.
shippedInventories <- list(
  human = c(cldfFootprint = "cldf2019", ilcLines = "ilc", ilcAreas = "ilc",
            ecccHumanLines = "ecccHuman2020", ecccHumanPolys = "ecccHuman2020"),
  supplement = c(ilcLinesAfterECCC = "ilcAfterECCC", ilcAreasAfterECCC = "ilcAfterECCC"),
  fire = c(ecccFire40 = "ecccFireSnapshot", ecccFireHistory = "ecccFireAnnual"))

# NULL, or why a shipped source (of those present) is not in its inventory, or
# the sources of one set are not in one coverage group. si: sourceInventories().
shippedInventoryProblem <- function(si) {
  for (set in names(shippedInventories)) {
    want <- shippedInventories[[set]]
    d <- si[si$sourceKey %in% names(want), , drop = FALSE]
    if (any(d$inventory != want[d$sourceKey]) || length(unique(d$coverageGroup)) > 1L) {
      return(paste0("the shipped ", set, " sources must keep their inventories (",
                    paste0(names(want), " = ", want, collapse = ", "),
                    ") and stay in one coverageGroup, so that alternatives never count together: ",
                    paste0(d$sourceKey, " = ", d$inventory, " / ", d$coverageGroup, collapse = ", ")))
    }
  }
  NULL
}
