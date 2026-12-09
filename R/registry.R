# Package-level registries. Filled at load time with the built-in onset rule and the Boudewyn
# family (see .onLoad in onset.R and boudewyn.R).
.registry <- new.env(parent = emptyenv())
.registry$onset <- list()
.registry$stem <- list()
.registry$merch <- list()
.registry$volume <- list()
.registry$method <- list()

.stages <- c("stem", "merch", "volume")
.directions <- c("toVolume", "toBiomass")

.addMember <- function(kind, name, value, overwrite) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name))
    stop("`name` must be a single non-empty string.", call. = FALSE)
  if (!overwrite && name %in% names(.registry[[kind]]))
    stop(sprintf("A %s named '%s' is already registered; use `overwrite = TRUE` to replace it.",
                 kind, name), call. = FALSE)
  members <- .registry[[kind]]
  members[[name]] <- value
  .registry[[kind]] <- members
  invisible(name)
}

# Remove a registered member (internal; used by tests). Does nothing when `name` is not registered.
unregisterMerchVolumeMember <- function(kind = c("onset", "stem", "merch", "volume", "method"), name) {
  kind <- match.arg(kind)
  members <- .registry[[kind]]
  members[[name]] <- NULL
  .registry[[kind]] <- members
  invisible(NULL)
}

#' Register a stage model
#'
#' A stage model is a function with a fixed signature per stage:
#' * `stem`: `function(x, tables)` returning total stemwood biomass (t/ha), numeric, one value per row;
#' * `merch`: `function(stem, x, tables)` returning merchantable stemwood biomass (t/ha);
#' * `volume`: `function(merchStem, x, tables)` returning a `data.table` with `vol` (m3/ha) and
#'   `lowConfidence` (logical).
#'
#' A `stem` or `merch` function may attach `attr(result, "lowConfidence")`, a logical per row; the
#' flags are combined (logical OR) with the `lowConfidence` of the volume stage.
#' Stage functions are called only for rows that have merchantable volume (onset `TRUE`, `AGB` > 0),
#' in input order, and **must return one value per received row, in the received order** (row `i`
#' of the output corresponds to row `i` of `x`). A function that merges or sorts by key must restore
#' that order; a `volume` stage may return its table with the hidden `.mvRow` column it received
#' to have the order checked and restored (see the *Row alignment* section of [merchVolume()]). The
#' `lowConfidence` attribute may sit on the result of any stage (on the table or on `vol` for the
#' volume stage); `NA` flags count as `FALSE`.
#'
#' @param stage One of `"stem"`, `"merch"`, `"volume"`.
#' @param name Name to register the function under.
#' @param fun The stage function.
#' @param tables Character vector: names of the table sets the stage uses. They are used to fill
#'   `paramVersion` (see [merchVolume()]).
#' @param overwrite Replace an existing member of the same name? Default `FALSE` gives an error;
#'   code that registers at run time (for example a module's `Init`) should pass `TRUE` or check
#'   first, so a second run in one session does not fail.
#' @return `name`, invisibly.
#' @export
registerMerchVolumeStage <- function(stage, name, fun, tables = character(), overwrite = FALSE) {
  if (!is.character(stage) || length(stage) != 1L || !stage %in% .stages)
    stop("`stage` must be one of ", paste0("'", .stages, "'", collapse = ", "), ".", call. = FALSE)
  if (!is.function(fun)) stop("`fun` must be a function.", call. = FALSE)
  attr(fun, "tables") <- as.character(tables)
  .addMember(stage, name, fun, overwrite)
}

#' Register an onset rule
#'
#' An onset rule decides which rows have any merchantable volume. Signature
#' `function(x, tables, minMerchAge)` returning a logical, one value per row. Rows where it is
#' `FALSE` get volume 0 and the stage functions are not called for them; `NA` also gives 0, with a
#' warning. The built-in rule is `ageThreshold`: `x$age >= minMerchAge & x$age > 0`.
#'
#' @param name Name to register the function under.
#' @param fun The onset function.
#' @param overwrite Replace an existing rule of the same name? Default `FALSE` gives an error.
#' @return `name`, invisibly.
#' @export
registerMerchVolumeOnset <- function(name, fun, overwrite = FALSE) {
  if (!is.function(fun)) stop("`fun` must be a function.", call. = FALSE)
  .addMember("onset", name, fun, overwrite)
}

# List registered onset rules (internal).
merchVolumeOnsets <- function() .registry$onset

#' Register a method
#'
#' A method is a list with either
#' * `onset` (a registered onset name or function; default `"ageThreshold"`), `stages` (a list with
#'   `stem`, `merch` and `volume`, each a registered stage name or a function) and `label`; or
#' * `onset`, `chain` (a whole-chain function `function(x, tables)` returning a `data.table` with
#'   `vol`, `lowConfidence`, `stem`, `merchStem` for a method whose stages are coupled), `tables`
#'   (names of the table sets it uses) and `label`.
#'
#' Every method also carries `direction`: `"toVolume"` (the default; used by [merchVolume()]) or
#' `"toBiomass"` (used by [standBiomass()]; a whole-chain function
#' `function(x, tables)` returning a `data.table` with `AGB`, `stem`, `merchStem`, `bark`,
#' `branches`, `foliage`; no onset and no stages).
#'
#' Whole-chain functions receive the rows that have volume in input order and **must return their
#' rows in that order** (row `i` of the output is row `i` of `x`); see the *Row alignment* section of
#' [merchVolume()] for the hidden `.mvRow` guard.
#'
#' @param name Name to register the method under.
#' @param method The method list.
#' @param overwrite Replace an existing method of the same name? Default `FALSE` gives an error.
#' @return `name`, invisibly.
#' @export
registerMerchVolumeMethod <- function(name, method, overwrite = FALSE) {
  method <- .normaliseMethod(method, name = name)
  method$name <- name
  .addMember("method", name, method, overwrite)
}

#' List registered methods
#'
#' @param direction `NULL` (all), `"toVolume"` or `"toBiomass"`.
#' @return A named list of method objects.
#' @export
merchVolumeMethods <- function(direction = NULL) {
  methods <- .registry$method
  if (is.null(direction)) return(methods)
  if (!is.character(direction) || length(direction) != 1L || !direction %in% .directions)
    stop("`direction` must be NULL, 'toVolume' or 'toBiomass'.", call. = FALSE)
  Filter(function(m) identical(m$direction, direction), methods)
}

.methodFields <- c("onset", "stages", "chain", "tables", "label", "direction", "name")

.isString <- function(v) is.character(v) && length(v) == 1L && !is.na(v)

# Validates a method list (every field, naming the field in the error), checks that the onset and
# stage names it refers to are registered (naming the method and the member), fills defaults, and
# returns an "mvMethod" object.
.normaliseMethod <- function(method, name = NULL) {
  who <- if (!is.null(name)) sprintf("method '%s'", name)
  else if (.isString(method[["name"]])) sprintf("method '%s'", method[["name"]])
  else if (.isString(method[["label"]])) sprintf("method '%s'", method[["label"]])
  else "method"
  if (!is.list(method)) stop(who, " must be a list.", call. = FALSE)
  for (f in c("label", "name"))
    if (!is.null(method[[f]]) && !.isString(method[[f]]))
      stop(who, ": `", f, "` must be a single non-NA character string.", call. = FALSE)
  direction <- if (is.null(method[["direction"]])) "toVolume" else method[["direction"]]
  if (!.isString(direction) || !direction %in% .directions)
    stop(who, ": `direction` must be 'toVolume' or 'toBiomass'.", call. = FALSE)
  method[["direction"]] <- direction
  if (!is.null(method[["tables"]]) && (!is.character(method[["tables"]]) || anyNA(method[["tables"]])))
    stop(who, ": `tables` must be a character vector of table-set names.", call. = FALSE)
  hasChain <- !is.null(method[["chain"]])
  hasStages <- !is.null(method[["stages"]])
  if (hasChain && hasStages)
    stop(who, " must have either `chain` or `stages`, not both.", call. = FALSE)
  if (!hasChain && !hasStages)
    stop(who, " needs `stages` or `chain`.", call. = FALSE)
  if (direction == "toBiomass" && hasStages)
    stop(who, ": a 'toBiomass' method is whole-chain only (`chain`).", call. = FALSE)
  if (hasChain && !is.function(method[["chain"]]))
    stop(who, ": `chain` must be a function.", call. = FALSE)
  if (direction == "toVolume" || !is.null(method[["onset"]])) {
    if (is.null(method[["onset"]])) method[["onset"]] <- "ageThreshold"
    on <- method[["onset"]]
    if (is.function(on)) {
      # fine
    } else if (.isString(on)) {
      if (!on %in% names(.registry$onset))
        stop(who, ": onset rule '", on, "' is not registered.", call. = FALSE)
    } else {
      stop(who, ": `onset` must be a single registered name or a function.", call. = FALSE)
    }
  }
  if (hasStages) {
    sg <- method[["stages"]]
    if (!is.list(sg) || length(sg) != length(.stages) || !setequal(names(sg), .stages))
      stop(who, ": `stages` must be a list with exactly `stem`, `merch` and `volume`.", call. = FALSE)
    for (s in .stages) {
      st <- sg[[s]]
      if (is.function(st)) next
      if (!.isString(st))
        stop(who, ": `stages$", s, "` must be a single registered name or a function.", call. = FALSE)
      if (!st %in% names(.registry[[s]]))
        stop(who, ": ", s, " stage '", st, "' is not registered.", call. = FALSE)
    }
  }
  if (is.null(method[["label"]])) method[["label"]] <- if (is.null(name)) "custom" else name
  class(method) <- "mvMethod"
  method
}

#' Resolve a method
#'
#' Resolves one method; the fields are validated and the stage and onset names it uses must be
#' registered, else the error names the method, the field or the missing member.
#'
#' @param method One method: a registered name, a method list (it must have `stages` or `chain`; see
#'   [registerMerchVolumeMethod()]), an `"mvMethod"` object, or a bare function. A bare function is a
#'   whole-chain method labelled `attr(fun, "label")`, or `"custom"` when it has none; its direction
#'   is `attr(fun, "direction")` when set, else `"toVolume"`.
#' @return A method object (class `"mvMethod"`): a list with `name`, `direction`, `onset`, `stages` or `chain`, `tables`
#'   and `label`. `name` is the registered name, or the label for an unregistered method.
#' @export
merchVolumeMethod <- function(method) {
  if (is.character(method)) {
    if (length(method) != 1L) stop("`method` must be a single name here.", call. = FALSE)
    m <- .registry$method[[method]]
    if (is.null(m))
      stop(sprintf("No method named '%s' is registered (see merchVolumeMethods()).", method),
           call. = FALSE)
    m <- .normaliseMethod(m, name = method)
    m$name <- method
    return(m)
  }
  if (is.function(method)) {
    lab <- attr(method, "label")
    if (is.null(lab)) lab <- "custom"
    dir <- attr(method, "direction")
    if (is.null(dir)) dir <- "toVolume"
    m <- .normaliseMethod(list(chain = method, label = lab, direction = dir,
                               tables = attr(method, "tables")))
    m$name <- lab
    return(m)
  }
  if (is.list(method)) {
    m <- .normaliseMethod(method)
    if (is.null(m$name)) m$name <- m$label
    return(m)
  }
  stop("`method` must be a registered name, a method list or a function.", call. = FALSE)
}

# Is `method` one method (bare function, "mvMethod" object, or a plain list with `stages` or
# `chain` whose names are all method fields) rather than a vector or list of methods? Any other
# list is a comparison list and its element names are ignored.
.isSingleMethod <- function(method) {
  if (is.function(method) || inherits(method, "mvMethod")) return(TRUE)
  if (!is.list(method)) return(FALSE)
  nms <- names(method)
  !is.null(nms) && all(nzchar(nms)) && any(c("stages", "chain") %in% nms) &&
    all(nms %in% .methodFields)
}

# method argument -> list of resolved methods (comparison mode when length > 1)
.resolveMethods <- function(method) {
  if (.isSingleMethod(method)) return(list(merchVolumeMethod(method)))
  if (is.character(method) || is.list(method)) {
    if (length(method) == 0L) stop("`method` is empty.", call. = FALSE)
    return(lapply(unname(as.list(method)), merchVolumeMethod))
  }
  stop("`method` must be a registered name, a method list, a function or a list of them.",
       call. = FALSE)
}

# Looks up a stage or onset reference (registered name or function) for method `m`.
.resolveMember <- function(kind, ref, m) {
  if (is.function(ref)) return(ref)
  fun <- .registry[[kind]][[ref]]
  if (is.null(fun))
    stop(sprintf("Method '%s': the %s '%s' is not registered.", m$name, kind, ref), call. = FALSE)
  fun
}

# Table sets a method declares: its own `tables` plus those of registered stages.
.methodTableSets <- function(m) {
  sets <- m$tables
  for (s in names(m$stages)) {
    st <- m$stages[[s]]
    fun <- if (is.character(st)) .registry[[s]][[st]] else st
    sets <- c(sets, attr(fun, "tables"))
  }
  unique(as.character(sets))
}

# paramVersion hook: attr(tables, "paramVersion") is a named list or named character vector, one
# version per table set (Task 3 builds it when loading tables). The declared sets that are present
# and not NA are joined with ";" in declared order; NA_character_ when none is available.
.paramVersionOf <- function(m, tables) {
  pv <- attr(tables, "paramVersion")
  sets <- .methodTableSets(m)
  if (is.null(pv) || length(sets) == 0L) return(NA_character_)
  have <- sets[sets %in% names(pv)]
  vals <- unlist(lapply(have, function(s) pv[[s]]))
  vals <- as.character(vals[!is.na(vals)])
  if (length(vals) == 0L) NA_character_ else paste(vals, collapse = ";")
}
