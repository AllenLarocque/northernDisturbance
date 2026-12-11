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
    thresholds = c("framework", "unit", "metric", "tier")
  )
}

#' Registry columns
#'
#' The columns of a registry, in order, with the R class of each. Every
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
    sources = c(sourceKey = chr, url = chr, geometry = chr, licence = chr,
                jurisdiction = chr, adapter = chr),
    # defersToCodeClass: for a label that can sit on a coded feature (a bridge),
    # the disturbanceTypes class(es), "|"-separated, whose code type wins over
    # the label's type (see adaptILC()).
    typeMaps = c(sourceFamily = chr, sourceType = chr, type = chr,
                 defersToCodeClass = chr),
    disturbanceTypes = c(type = chr, class = chr, defaultWidthM = num,
                         recoveryRule = chr, vegSeverity = num,
                         vegSeverityBasis = chr, vegPrescription = chr),
    zoiRules = c(type = chr, framework = chr, variant = chr, zoiM = num,
                 zoiMaxM = num, priority = num, countsStatus = chr),
    frameworks = c(framework = chr, variant = chr, parentVariant = chr,
                   metric = chr, bufferRule = chr, mergeRule = chr, fireTreatment = chr,
                   specialFun = chr, calibrated = "logical"),
    # A tier holds lower <= value < upper, or value <= upper when
    # upperInclusive is TRUE; the next tier's lower is then exclusive (see
    # assignTier()).
    # metric: the frameworkMetrics metric the thresholds apply to (a unit has
    # one ladder, for one metric).
    thresholds = c(framework = chr, unit = chr, metric = chr, tier = chr,
                   tierOrder = num, lower = num, upper = num,
                   upperInclusive = "logical", units = chr)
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
#' @param name A registry name, one of `names(registryKeys())`.
#' @param overrides Optional `data.frame` with the registry's columns (any
#'   order). All-`NA` logical columns and integer columns are converted to
#'   the registry's class.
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

# Replaces rows of dt that share a key with a row of ov; appends the rest.
applyOverrides <- function(name, dt, ov, unitSets = NULL) {
  stopifnot(is.data.frame(ov))
  cols <- registryColumns(name)
  ov <- data.table::as.data.table(ov)
  if (!setequal(names(ov), names(cols)) || anyDuplicated(names(ov))) {
    stop("registry: ", name, " overrides columns must be: ",
         paste(names(cols), collapse = ", "), call. = FALSE)
  }
  data.table::setcolorder(ov, names(cols))
  for (nm in names(cols)) {
    data.table::set(ov, j = nm, value = asColumnClass(ov[[nm]], cols[[nm]]))
  }
  validateRegistry(name, ov, unitSets = unitSets)
  keys <- registryKeys()[[name]]
  rbind(dt[!ov, on = keys], ov)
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
#'   that is not `<function>:<argument>` or is used by two sources, for
#'   `typeMaps`, a `defersToCodeClass` that is not a class of the shipped
#'   disturbanceTypes registry, and, for `zoiRules`, a
#'   negative `zoiM`, `zoiMaxM < zoiM`, or a `countsStatus` entry
#'   (pipe-separated) that is empty or not in [statusLevels()], and, for
#'   `unitSets`, a missing `unitsSource` or not exactly one of `unitField` and
#'   `unitConst`, and, for `frameworkUnits`, a missing `tiered` or a `unitFilter` on
#'   an untiered row, and, for `thresholds`, a missing `upperInclusive`, `tierOrder` or `metric`, and, for
#'   `frameworks`, a `bufferRule` that is not `byType` or `uniform:<M>`, a `mergeRule` that is
#'   not `unionPrecedence` or `unionFire`, a `fireTreatment` that is not `separate` or `merged:<N>`
#'   (N a whole number of years, 1 or more), and, for
#'   `disturbanceTypes`, a `recoveryRule` that [parseRecoveryRule()] rejects.
#' @export
validateRegistry <- function(name, dt, unitSets = NULL) {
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
    known <- if (is.null(unitSets)) registry("unitSets")$unitSet else unitSets$unitSet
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
    known <- if (is.null(unitSets)) registry("unitSets")$unitSet else unitSets$unitSet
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
    ft <- dt$fireTreatment
    bad <- !is.na(ft) & ft != "separate" & !grepl("^merged:[1-9][0-9]*$", ft)
    if (any(bad)) {
      fail("fireTreatment must be separate or merged:<N> (N whole years): ",
           idList(paste0(key[bad], " = ", ft[bad])))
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
    entries <- unlist(strsplit(cs, "|", fixed = TRUE))
    unknown <- setdiff(entries, statusLevels())
    if (length(unknown)) {
      fail("countsStatus entries must be in statusLevels(): ", idList(unknown))
    }
  }
  invisible(dt)
}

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

#' Zone-of-influence rules for a framework variant
#'
#' Resolves the rules along [variantChain()]: for each type, the row of the
#' most specific variant wins. A user variant therefore lists only the rows
#' it changes.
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
#'   `data.frame` is not accepted), or has an unknown registry name.
#' @export
checkRegistryOverrides <- function(ov, caller = "module") {
  if (is.null(ov)) return(NULL)
  known <- names(registryKeys())
  if (!is.list(ov) || is.data.frame(ov) || is.null(names(ov)) || any(!nzchar(names(ov)))) {
    stop(caller, ": registryOverrides must be a named list of data.tables, named by ",
         "registry (", paste(known, collapse = ", "), ")", call. = FALSE)
  }
  bad <- setdiff(names(ov), known)
  if (length(bad)) {
    stop(caller, ": registryOverrides has unknown registry name(s): ",
         paste(bad, collapse = ", "), "; one of ", paste(known, collapse = ", "),
         call. = FALSE)
  }
  ov
}
