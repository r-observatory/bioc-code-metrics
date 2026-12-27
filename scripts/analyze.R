# scripts/analyze.R: metric dispatcher + per-package analysis orchestration.
#
# Load order: config.R -> git.R -> context.R -> metrics/structure.R -> analyze.R
# This file does NOT auto-source its dependencies so the caller controls order.

# The fingerprint algorithm's generation. It is part of the uniqueness key on
# bioc_dataset_contents, beside the digest of the whole recorded profile, and
# the table is written with INSERT OR IGNORE. A change in how a fingerprint is
# computed leaves the digest of an unchanged dataset looking like a profile
# already in the table, so it has to be a new generation or it never reaches
# it. Superseded rows are left unreferenced and reclaimed by the contents GC.
#
# The number is shared with the CRAN pipeline rather than counted per origin: a
# Bioconductor package and a CRAN package that ship identical bytes only match
# when both were profiled under the same generation.
#
# 1: the original record, being the class, the shape, the columns array and the
#    fingerprints.
# 3: everything the current reader describes about a dataset, which is most of
#    what .DATASET_CONTENT_COLS declares. Generation 2 was CRAN's alone and is
#    skipped here so both origins land on the same number.
FP_ALGO_VERSION <- 3L

#' Registry of metric group functions.
#' Each value is a function(ctx) -> named list of scalar metric values.
#' Add more groups here when new metric modules are implemented.
METRIC_GROUPS <- list(
  structure   = metrics_structure,
  functions   = metrics_functions,
  docs        = metrics_docs,
  tests       = metrics_tests,
  security    = metrics_security,
  health      = metrics_health,
  portability = metrics_portability,
  legal       = metrics_legal,
  meta        = metrics_meta
)

#' Compute all registered metrics for one package version.
#'
#' Iterates over METRIC_GROUPS.  A group that throws an error:
#'   - emits a warning naming the group, the package, and the error message
#'   - contributes a sentinel NA entry (.error.<group>) to the result
#'   - does NOT abort the call
#'
#' @param ctx  A context environment from build_context().
#' @return Named list of scalars (metric name -> value).  Failed groups add
#'   `.error.<group_name> = NA` entries so callers can detect them.
analyze_version <- function(ctx) {
  result <- list()
  for (nm in names(METRIC_GROUPS)) {
    fn <- METRIC_GROUPS[[nm]]
    group_out <- .retry_after_time_limit(
      fn(ctx),
      error = function(e) {
        warning(sprintf(
          "metric group '%s' failed for %s %s: %s",
          nm,
          ctx$package %||% "?",
          ctx$version %||% "?",
          conditionMessage(e)
        ))
        NULL
      }
    )
    if (is.null(group_out)) {
      # Record failure with a sentinel; column names are not known without success
      result[[paste0(".error.", nm)]] <- NA
    } else {
      result <- c(result, group_out)
    }
  }
  result
}

# ---- Cross-version helpers -----------------------------------------------

# The calls that say a function is going, of base R and of lifecycle.
.BASE_DEPRECATIONS      <- c(".Deprecated", ".Defunct")
.LIFECYCLE_DEPRECATIONS <- c("deprecate_soft", "deprecate_warn", "deprecate_stop")

.is_function_code <- function(e) is.call(e) && identical(e[[1L]], quote(`function`))

# The function a call names, without pkg::, or "" where another expression stands there.
.called_fn <- function(e) {
  f <- e[[1L]]
  if (is.call(f) && (identical(f[[1L]], quote(`::`)) || identical(f[[1L]], quote(`:::`)))) f <- f[[3L]]
  if (is.name(f) || is.character(f)) as.character(f) else ""
}

# The name `e` gives to what it defines: that of `name <- value` and assign(), and
# the generic of setGeneric(), setMethod() and setReplaceMethod(), wherever it
# stands in the call. NULL when it gives none.
.defined_name <- function(e) {
  fn <- .called_fn(e)
  takes <- switch(fn, "<-" = , "=" = , "<<-" = "", assign = "x", setGeneric = "name",
                  setMethod = , setReplaceMethod = "f")
  if (is.null(takes) || length(e) < 3L) return(NULL)
  given <- as.list(e)[-1L]
  labels <- names(given) %||% rep("", length(given))
  name <- given[c(which(labels == takes), which(labels == ""))[1L]][[1L]]
  # A symbol in assign() is a variable that holds the name.
  if (!is.character(name) && (fn == "assign" || !is.name(name))) return(NULL)
  paste0(name, if (fn == "setReplaceMethod") "<-")
}

#' The deprecation calls in a piece of parsed code.
#'
#' @param e     An expression from parse().
#' @param owner The outermost function with a name whose body `e` stands in, or
#'   NULL. A method in a list or a class goes by both names, as in Class$method.
#' @param object The name being given to the value `e` stands in, or NULL. A
#'   function wrapped where it is defined, as in f <- memoise(function() ...),
#'   goes by it.
#' @return A list of list(fn, call, owner), one per call.
.deprecation_calls <- function(e, owner = NULL, object = NULL) {
  # all.names() is quick, so only the branches with such a call are walked.
  if (!is.call(e) ||
      !any(c(.BASE_DEPRECATIONS, .LIFECYCLE_DEPRECATIONS) %in% all.names(e))) return(NULL)
  fn <- .called_fn(e)
  parts <- if (.is_function_code(e)) list(e[[3L]]) else Filter(is.call, as.list(e))
  if (is.null(owner)) {
    name <- .defined_name(e)
    if (startsWith(fn, "set") || any(vapply(parts, .is_function_code, NA))) owner <- name
    else object <- name %||% object
  }
  labels <- names(parts) %||% rep("", length(parts))
  inner <- lapply(seq_along(parts), function(i) {
    is_function <- .is_function_code(parts[[i]])
    if (!is.null(object) && nzchar(labels[[i]]) && (is_function || fn == "list")) {
      object <- paste0(object, "$", labels[[i]])
    }
    .deprecation_calls(parts[[i]], owner %||% if (is_function) object, object)
  })
  c(if (fn %in% c(.BASE_DEPRECATIONS, .LIFECYCLE_DEPRECATIONS))
      list(list(fn = fn, call = e, owner = owner)),
    unlist(inner, recursive = FALSE))
}

# The function one deprecation call says is going, or NULL. For base R it is `old`
# where that is a string and names one, else the function the call stands in: the
# first argument is the replacement. For lifecycle it is `what`, unless that names
# an argument; made from sys.call(), it names the function the call stands in.
.deprecated_fn <- function(d) {
  base <- d$fn %in% .BASE_DEPRECATIONS
  takes <- if (base) function(new, package, msg, old) NULL else function(when, what, ...) NULL
  given <- d$call[!as.character(d$call) %in% "..."]
  args <- .retry_after_time_limit(as.list(match.call(takes, given)), error = function(e) list())
  bare <- function(x) gsub("^[[:alnum:].]+:::?|`|\\s*\\(\\)$", "", x)
  if (base) {
    old <- if (is.character(args[["old"]])) bare(args[["old"]]) else ""
    return(if (nzchar(old) && !grepl("[[:space:]()='\"]", old)) old else d$owner)
  }
  what <- args[["what"]]
  if ("sys.call" %in% all.names(what)) return(d$owner)
  if (is.character(what) && grepl("^[^(]+\\(\\)$", what)) bare(what)
}

#' The functions the R code of a package version marks as going.
#'
#' Reads the calls of .Deprecated(), .Defunct() and lifecycle's deprecate_soft(),
#' deprecate_warn() and deprecate_stop() in the files R reads as code
#' (R_SOURCE_RE), with R's own parser, so nothing in a comment or a string counts.
#' A lifecycle call counts with lifecycle:: before it, or where NAMESPACE imports
#' from lifecycle.
#'
#' This is NOT a per-version metric; it is called inside the analyze_package
#' loop and its results kept in a parallel series for add_cross_version_metrics.
#'
#' @param ctx A context environment from build_context().
#' @return Named list:
#'   $symbols      character vector of the deprecated functions (.deprecated_fn)
#'   $uses_lifecycle logical; TRUE when any of lifecycle's calls is found
deprecation_signals <- function(ctx) {
  marks <- paste0("\\Q", c(.BASE_DEPRECATIONS, .LIFECYCLE_DEPRECATIONS), "\\E", collapse = "|")
  calls <- unlist(lapply(ctx$find(R_SOURCE_RE), function(f) {
    content <- ctx$read(f)
    if (!grepl(marks, content, perl = TRUE, useBytes = TRUE)) return(NULL)
    if (!validUTF8(content)) content <- iconv(content, "latin1", "UTF-8")
    .retry_after_time_limit(
      unlist(lapply(parse(text = content, keep.source = FALSE, encoding = "UTF-8"),
                    .deprecation_calls), recursive = FALSE),
      error = function(e) {
        cat(sprintf("  %s %s: %s cannot be parsed, so its deprecation calls are not read\n",
                    ctx$package, ctx$version, f))
        NULL
      })
  }), recursive = FALSE)
  if (!grepl("lifecycle", ctx$read("NAMESPACE"), fixed = TRUE, useBytes = TRUE)) {
    calls <- Filter(function(d) d$fn %in% .BASE_DEPRECATIONS || is.call(d$call[[1L]]), calls)
  }
  list(symbols = unique(as.character(unlist(lapply(calls, .deprecated_fn)))),
       uses_lifecycle = any(vapply(calls, `[[`, "", "fn") %in% .LIFECYCLE_DEPRECATIONS))
}


# Parse a version string into an integer triple (major, minor, patch).
# Separators accepted: '.', '-', '_'.  Fewer-than-three parts are padded with 0.
# Returns rep(NA_integer_, 3L) for NULL/NA/empty input.
.xv_parse_ver <- function(v) {
  if (is.null(v) || length(v) == 0L || is.na(v) || !nzchar(trimws(v))) {
    return(rep(NA_integer_, 3L))
  }
  parts <- strsplit(v, "[._-]", perl = TRUE)[[1L]]
  parts <- suppressWarnings(as.integer(parts))
  length(parts) <- 3L                              # pad shorter versions with NA
  ifelse(is.na(parts), 0L, parts)                  # treat missing component as 0
}


# Classify the bump type between two consecutive version strings.
# Returns one of "major", "minor", "patch", "other".
.xv_classify_bump <- function(prev, curr) {
  pv <- .retry_after_time_limit(.xv_parse_ver(prev), error = function(e) rep(NA_integer_, 3L))
  cv <- .retry_after_time_limit(.xv_parse_ver(curr), error = function(e) rep(NA_integer_, 3L))
  if (any(is.na(pv)) || any(is.na(cv))) return("other")
  if (cv[1L] > pv[1L]) return("major")
  if (cv[2L] > pv[2L]) return("minor")
  if (cv[3L] > pv[3L]) return("patch")
  "other"
}


# Parse a JSON array string into a character vector; returns character(0) on error/NA.
.xv_json_to_chr <- function(json_str) {
  if (is.null(json_str) || length(json_str) == 0L) return(character(0L))
  if (is.na(json_str)   || !nzchar(json_str))       return(character(0L))
  .retry_after_time_limit(
    as.character(jsonlite::fromJSON(json_str, simplifyVector = TRUE)),
    error = function(e) character(0L)
  )
}


# Parse a JSON author array into lowercase "given family" identity strings.
.xv_author_identities <- function(json_str) {
  if (is.null(json_str) || length(json_str) == 0L) return(character(0L))
  if (is.na(json_str)   || !nzchar(json_str))       return(character(0L))
  parsed <- .retry_after_time_limit(
    jsonlite::fromJSON(json_str, simplifyDataFrame = TRUE, simplifyVector = TRUE),
    error = function(e) NULL
  )
  if (is.null(parsed) || length(parsed) == 0L) return(character(0L))
  if (is.data.frame(parsed)) {
    g <- ifelse(is.na(parsed$given),  "", tolower(trimws(parsed$given)))
    f <- ifelse(is.na(parsed$family), "", tolower(trimws(parsed$family)))
    paste(g, f)
  } else if (is.list(parsed)) {
    vapply(parsed, function(p) {
      paste(tolower(trimws(p[["given"]]  %||% "")),
            tolower(trimws(p[["family"]] %||% "")))
    }, character(1L))
  } else {
    character(0L)
  }
}


#' Add cross-version (temporal) derived metrics to a package summary data.frame.
#'
#' Called once per package after all per-version metrics have been assembled
#' into summary_df and api_df by analyze_package().
#'
#' Per-version columns added to every row:
#'   bump_type           character "initial"/"major"/"minor"/"patch"/"other"
#'   exports_added_n     integer count of exports added vs. prior version
#'   exports_removed_n   integer count of exports removed vs. prior version
#'   is_breaking         logical exports_removed_n > 0
#'   bump_fidelity_ok    logical bump is at least as large as the change implies;
#'                       NA for the first version
#'   assessed_at         character Sys.Date() ISO string
#'   assessed_with       character version string: "bioc-code-metrics; R <version>"
#'
#' Package-level columns placed only on the LATEST version row (NA elsewhere):
#'   n_versions                          integer
#'   first_release_date                  character min(released)
#'   latest_release_date                 character max(released)
#'   release_cadence_days                numeric median inter-release days;
#'                                       NA when fewer than 2 versions
#'   dependency_drift                    integer total dep additions + removals
#'                                       across all consecutive-version transitions
#'   authors_added_later                 integer distinct author identities
#'                                       present in a later version but not the first
#'   cold_removal_rate                   numeric fraction of the exports removed by
#'                                       name that the version just before did not
#'                                       mark as deprecated; NA if none was removed
#'   deprecation_infrastructure_maturity integer 0/1/2 (0=none, 1=base, 2=lifecycle)
#'
#' @param summary_df       data.frame; one row per version, oldest first.
#'   Expected columns: version, released (or date), dep_list, authors.
#' @param api_df           data.frame; columns version, exports_added,
#'   exports_removed (JSON strings), n_exports.
#' @param deprecation_series  list of length nrow(summary_df); each element
#'   is list(symbols = character, uses_lifecycle = logical) from
#'   deprecation_signals(ctx).
#' @param datasets_read  logical; whether the dataset reader actually ran on the
#'   latest version. It gates datasets_scanned, which is a statement about what
#'   is in bioc_datasets rather than about what this function was asked to do.
#'   The default is FALSE because a caller that cannot say the reader ran must
#'   not claim it did: the marker retires a package from the backfill pool, so
#'   claiming it wrongly is permanent.
#' @return Augmented summary_df with cross-version columns appended.
add_cross_version_metrics <- function(summary_df, api_df, deprecation_series,
                                      datasets_read = FALSE) {
  n <- nrow(summary_df)

  # Normalise a possibly-missing deprecation_series entry to safe defaults.
  dep_sig_at <- function(i) {
    sig <- if (i >= 1L && i <= length(deprecation_series)) deprecation_series[[i]] else NULL
    list(
      symbols        = sig$symbols       %||% character(0L),
      uses_lifecycle = isTRUE(sig$uses_lifecycle)
    )
  }

  # Zero-row fast path: add all expected columns as correctly-typed empty vectors.
  if (n == 0L) {
    summary_df$bump_type            <- character(0L)
    summary_df$exports_added_n      <- integer(0L)
    summary_df$exports_removed_n    <- integer(0L)
    summary_df$is_breaking          <- logical(0L)
    summary_df$bump_fidelity_ok     <- logical(0L)
    summary_df$assessed_at          <- character(0L)
    summary_df$assessed_with        <- character(0L)
    summary_df$n_versions           <- integer(0L)
    summary_df$first_release_date   <- character(0L)
    summary_df$latest_release_date  <- character(0L)
    summary_df$release_cadence_days <- numeric(0L)
    summary_df$dependency_drift     <- integer(0L)
    summary_df$authors_added_later  <- integer(0L)
    summary_df$cold_removal_rate    <- numeric(0L)
    summary_df$deprecation_infrastructure_maturity <- integer(0L)
    summary_df$detail_scanned       <- logical(0L)
    summary_df$datasets_scanned     <- logical(0L)
    return(summary_df)
  }

  versions  <- summary_df$version %||% rep(NA_character_, n)
  rel_dates <- if ("released" %in% names(summary_df)) {
    summary_df$released
  } else if ("date" %in% names(summary_df)) {
    summary_df$date
  } else {
    rep(NA_character_, n)
  }

  # ---------- per-version: bump_type ----------
  bump_type     <- character(n)
  bump_type[1L] <- "initial"
  if (n >= 2L) {
    for (i in 2L:n) {
      bump_type[i] <- .retry_after_time_limit(
        .xv_classify_bump(versions[i - 1L], versions[i]),
        error = function(e) "other"
      )
    }
  }

  # ---------- per-version: export counts from api_df ----------
  api_count <- function(ver, col) {
    if (is.null(api_df) || nrow(api_df) == 0L) return(NA_integer_)
    idx <- match(ver, api_df$version)
    if (is.na(idx)) return(NA_integer_)
    v <- api_df[[col]][idx]
    as.integer(length(.xv_json_to_chr(v %||% "[]")))
  }
  exports_added_n   <- vapply(versions, api_count, integer(1L), col = "exports_added")
  exports_removed_n <- vapply(versions, api_count, integer(1L), col = "exports_removed")
  is_breaking       <- !is.na(exports_removed_n) & exports_removed_n > 0L

  # ---------- per-version: bump_fidelity_ok ----------
  # A removal requires a major bump; an addition requires at least minor.
  bump_fidelity_ok <- vector("logical", n)
  if (n >= 2L) {
    for (i in 2L:n) {
      bt  <- bump_type[i]
      add <- if (is.na(exports_added_n[i]))   0L else exports_added_n[i]
      rem <- if (is.na(exports_removed_n[i])) 0L else exports_removed_n[i]
      bump_fidelity_ok[i] <- if (rem > 0L) {
        identical(bt, "major")
      } else if (add > 0L) {
        bt %in% c("major", "minor")
      } else {
        TRUE
      }
    }
  }
  bump_fidelity_ok[1L] <- NA   # first version has no prior to compare against

  # ---------- per-version: stamp columns ----------
  assessed_at   <- rep(as.character(Sys.Date()), n)
  assessed_with <- rep(paste0("bioc-code-metrics; R ", as.character(getRversion())), n)

  # ---------- package-level: release cadence ----------
  parsed_dates <- suppressWarnings(as.Date(rel_dates, format = "%Y-%m-%d"))
  valid_dates  <- sort(parsed_dates[!is.na(parsed_dates)])
  first_date   <- if (length(valid_dates) >= 1L) as.character(min(valid_dates)) else NA_character_
  latest_date  <- if (length(valid_dates) >= 1L) as.character(max(valid_dates)) else NA_character_
  cadence_days <- if (length(valid_dates) >= 2L) {
    median(as.numeric(diff(valid_dates)))
  } else {
    NA_real_
  }

  # ---------- package-level: dependency_drift ----------
  dep_list_col <- if ("dep_list" %in% names(summary_df)) {
    summary_df$dep_list
  } else {
    rep(NA_character_, n)
  }
  dep_drift <- 0L
  if (n >= 2L) {
    for (i in 2L:n) {
      prev_deps <- .xv_json_to_chr(dep_list_col[i - 1L])
      curr_deps <- .xv_json_to_chr(dep_list_col[i])
      dep_drift <- dep_drift +
        length(setdiff(curr_deps, prev_deps)) +
        length(setdiff(prev_deps, curr_deps))
    }
  }

  # ---------- package-level: authors_added_later ----------
  authors_col <- if ("authors" %in% names(summary_df)) {
    summary_df$authors
  } else {
    rep(NA_character_, n)
  }
  first_ids <- .xv_author_identities(authors_col[1L])
  later_ids <- character(0L)
  if (n >= 2L) {
    later_ids <- unique(unlist(lapply(authors_col[2L:n], .xv_author_identities)))
  }
  authors_added_later_val <- length(setdiff(later_ids, first_ids))

  # ---------- package-level: cold_removal_rate ----------
  total_removals <- 0L
  cold_removals  <- 0L
  if (!is.null(api_df) && nrow(api_df) > 0L && n >= 2L) {
    for (i in 2L:n) {
      idx          <- match(versions[i], api_df$version)
      removed_json <- if (!is.na(idx)) api_df$exports_removed[idx] else "[]"
      removed      <- .xv_json_to_chr(removed_json)
      # A pattern names no function, so none can have been marked.
      removed      <- removed[!startsWith(removed, "pattern:")]
      if (length(removed) > 0L) {
        prior_syms     <- dep_sig_at(i - 1L)$symbols
        total_removals <- total_removals + length(removed)
        cold_removals  <- cold_removals  + sum(!removed %in% prior_syms)
      }
    }
  }
  cold_removal_rate_val <- if (total_removals > 0L) {
    cold_removals / total_removals
  } else {
    NA_real_
  }

  # ---------- package-level: deprecation_infrastructure_maturity ----------
  any_lifecycle <- any(vapply(seq_len(n),
                              function(i) dep_sig_at(i)$uses_lifecycle,
                              logical(1L)))
  any_dep_syms  <- any(vapply(seq_len(n),
                              function(i) length(dep_sig_at(i)$symbols) > 0L,
                              logical(1L)))
  dep_maturity  <- if (any_lifecycle) 2L else if (any_dep_syms) 1L else 0L

  # ---------- assemble per-version columns ----------
  summary_df$bump_type         <- bump_type
  summary_df$exports_added_n   <- exports_added_n
  summary_df$exports_removed_n <- exports_removed_n
  summary_df$is_breaking       <- is_breaking
  summary_df$bump_fidelity_ok  <- bump_fidelity_ok
  summary_df$assessed_at       <- assessed_at
  summary_df$assessed_with     <- assessed_with

  # Package-level: NA on all rows, then overwrite the latest row only.
  summary_df$n_versions           <- NA_integer_
  summary_df$first_release_date   <- NA_character_
  summary_df$latest_release_date  <- NA_character_
  summary_df$release_cadence_days <- NA_real_
  summary_df$dependency_drift     <- NA_integer_
  summary_df$authors_added_later  <- NA_integer_
  summary_df$cold_removal_rate    <- NA_real_
  summary_df$deprecation_infrastructure_maturity <- NA_integer_
  # detail_scanned: convergence marker for the all-versions detail backfill. Set
  # on EVERY row (detail is now stored per version), so the .recollect_todo NULL
  # check re-flags a package while any row is unscanned and converges once a
  # re-analysis marks them all.
  summary_df$detail_scanned       <- NA
  # datasets_scanned: convergence marker for the dataset backfill, distinct from
  # detail_scanned so packages scanned before the dataset reader existed (their
  # latest row has detail_scanned set but no dataset rows) still get re-flagged.
  summary_df$datasets_scanned     <- NA

  summary_df$n_versions[n]           <- n
  summary_df$first_release_date[n]   <- first_date
  summary_df$latest_release_date[n]  <- latest_date
  summary_df$release_cadence_days[n] <- cadence_days
  summary_df$dependency_drift[n]     <- dep_drift
  summary_df$authors_added_later[n]  <- authors_added_later_val
  summary_df$cold_removal_rate[n]    <- cold_removal_rate_val
  summary_df$deprecation_infrastructure_maturity[n] <- dep_maturity
  # detail_scanned on EVERY row (set unconditionally, even for data-only
  # packages with zero functions) so the all-versions backfill converges.
  # datasets_scanned stays latest-row-only (its backfill is latest-scoped), and
  # unlike detail_scanned it is only written when the dataset reader ran. Every
  # dataset row comes from the analyzer binary, so a run that fell back to the
  # pure-R path collected nothing; marking those packages scanned would retire
  # them from the backfill pool with an empty bioc_datasets and no later run
  # would ever pick them up again.
  summary_df$detail_scanned          <- TRUE
  if (isTRUE(datasets_read)) summary_df$datasets_scanned[n] <- TRUE

  summary_df
}


# Zero-row detail frames, used for non-latest versions, the binary-less path,
# and as the empty shard fallback. Column order matches the stamped detail rows
# so do.call(rbind, ...) binds cleanly.
.empty_functions_df <- function() {
  data.frame(
    package = character(0L), version = character(0L),
    lang = character(0L), name = character(0L), exported = logical(0L),
    file = character(0L), line = integer(0L), loc = integer(0L),
    n_params = integer(0L), cyclocomp = integer(0L),
    stringsAsFactors = FALSE
  )
}

.empty_edges_df <- function() {
  data.frame(
    package = character(0L), version = character(0L),
    graph = character(0L), from = character(0L), to = character(0L),
    stringsAsFactors = FALSE
  )
}

.empty_external_calls_df <- function() {
  data.frame(
    package = character(0L), version = character(0L),
    called_package = character(0L), `function` = character(0L), calls = integer(0L),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# Zero-row dataset frame. Column order matches the stamped dataset rows (and the
# order emitted by parse_analyzer_records' dataset frame) so rbind binds cleanly.
.empty_datasets_df <- function() {
  data.frame(
    package = character(0L), version = character(0L),
    is_current = integer(0L), fp_algo_version = integer(0L),
    name = character(0L), file = character(0L), internal = logical(0L),
    format = character(0L), format_version = integer(0L),
    compression = character(0L), class = character(0L), kind = character(0L),
    nrow = integer(0L), ncol = integer(0L), length = integer(0L),
    n_cols = integer(0L), n_missing_total = integer(0L),
    schema_fp = character(0L), shape_fp = character(0L),
    content_fp = character(0L), s4_package = character(0L),
    confidence = character(0L), notes = character(0L),
    columns = character(0L), row_sketch = character(0L),
    stringsAsFactors = FALSE
  )
}

# Zero-row version state frame, typed as the table.
.empty_version_state <- function() {
  data.frame(package = character(0L), version = character(0L),
             commit_sha = character(0L), tree_sha = character(0L),
             prev_version = character(0L), prev_commit = character(0L),
             deprecated = character(0L), uses_lifecycle = integer(0L),
             read_at = character(0L), rows_generation = integer(0L),
             stringsAsFactors = FALSE)
}

#' The tree of each commit, NA where git cannot say.
#'
#' One `git rev-parse` per chunk of commits. Nothing here can fail a package:
#' a call that does not answer every commit leaves its chunk NA.
.version_trees <- function(repo, commits, chunk = 500L) {
  out <- rep(NA_character_, length(commits))
  todo <- which(!is.na(commits) & nzchar(commits))
  starts <- if (length(todo)) seq(1L, length(todo), by = chunk) else integer(0L)
  for (s in starts) {
    i <- todo[s:min(s + chunk - 1L, length(todo))]
    got <- suppressWarnings(
      system2("git", c("-C", shQuote(repo), "rev-parse",
                       shQuote(paste0(commits[i], "^{tree}"))),
              stdout = TRUE, stderr = FALSE, timeout = GIT_TIMEOUT))
    if (is.null(attr(got, "status")) && length(got) == length(i)) {
      out[i] <- ifelse(grepl("^[0-9a-f]{40,64}$", got), got, NA_character_)
    }
  }
  out
}

#' The version state rows of one walk, built after it from what it holds.
#'
#' One row per listed version: the commit it was read from and that commit's
#' tree, the version and commit before it in the walk (NA for the first), and
#' its deprecation signals, the symbols as a JSON array and uses_lifecycle as
#' 0 or 1.
#'
#' @param versions_df        list_versions() of the clone, in walk order.
#' @param trees              The tree of each version's commit, from .version_trees().
#' @param deprecation_series The walk's deprecation_signals(), one per version;
#'   a shorter series is padded with empty signals.
#' @param read_at            UTC timestamp of the walk.
#' @param generation         The ROWS_GENERATION the rows were written under.
#' @return A data.frame with .VERSION_STATE_COLS.
.version_state_rows <- function(package, versions_df, trees, deprecation_series,
                                read_at, generation = ROWS_GENERATION) {
  n <- nrow(versions_df)
  if (n == 0L) return(.empty_version_state())
  versions <- as.character(versions_df$version)
  commits  <- as.character(versions_df$commit)
  sig <- lapply(seq_len(n), function(i) {
    if (i <= length(deprecation_series)) deprecation_series[[i]]
  })
  data.frame(
    package        = rep(package, n),
    version        = versions,
    commit_sha     = commits,
    tree_sha       = as.character(trees),
    prev_version   = c(NA_character_, versions[-n]),
    prev_commit    = c(NA_character_, commits[-n]),
    deprecated     = vapply(sig, function(s) {
      as.character(jsonlite::toJSON(as.character(s$symbols %||% character(0L))))
    }, character(1L)),
    uses_lifecycle = vapply(sig, function(s) as.integer(isTRUE(s$uses_lifecycle)), integer(1L)),
    read_at        = rep(read_at, n),
    rows_generation = rep(as.integer(generation), n),
    stringsAsFactors = FALSE
  )
}

# The columns of the cross-version summary, and what they are computed from.
.CROSS_VERSION_COLS <- c("bump_type", "exports_added_n", "exports_removed_n", "is_breaking",
                         "bump_fidelity_ok", "n_versions", "first_release_date",
                         "latest_release_date", "release_cadence_days", "dependency_drift",
                         "authors_added_later", "cold_removal_rate",
                         "deprecation_infrastructure_maturity", "detail_scanned",
                         "datasets_scanned")
.CROSS_VERSION_INPUTS <- c("package", "version", "released", "dep_list", "authors")

#' Decide which versions of a package a walk reads.
#'
#' @param versions_df list_versions() of the package, oldest first.
#' @param trees The tree of each version's commit, from .version_trees().
#' @param prior The package's stored rows (stored, api, state, text_ok, class),
#'   or NULL when there are none.
#' @param generation The ROWS_GENERATION the stored rows must have been written under.
#' @param detail_all_rows TRUE (the bcm default) when every version's row carries a detail marker.
#' @return A data.frame with version, read, reason (NA for a skipped version)
#'   and pred_changed (TRUE on a skipped version whose export diff must be redone).
.read_plan <- function(versions_df, trees, prior, generation = ROWS_GENERATION,
                       detail_all_rows = TRUE) {
  n <- nrow(versions_df)
  v <- as.character(versions_df$version)
  out <- data.frame(version = v, read = rep(TRUE, n), reason = rep(NA_character_, n),
                    pred_changed = rep(FALSE, n), stringsAsFactors = FALSE)
  if (is.null(prior)) {
    out$reason <- rep("all", n)
    return(out)
  }
  same <- function(a, b) (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && a == b)
  st <- prior$stored
  ss <- prior$state
  for (i in seq_len(n)) {
    k <- match(v[[i]], st$version)
    s <- match(v[[i]], ss$version)
    newest <- i == n
    build <- if (is.na(k)) NA_character_ else as.character(st$analyzer_version[[k]])
    gen <- if (is.na(s) || is.na(ss$rows_generation[[s]])) 1L else as.integer(ss$rows_generation[[s]])
    # The first rule a version fails is its reason.
    out$reason[[i]] <-
      if (is.na(k)) "new"
      else if (is.na(s) || is.na(ss$commit_sha[[s]])) "unrecorded"
      else if (!same(ss$commit_sha[[s]], versions_df$commit[[i]])) "moved"
      else if (!is.na(ss$tree_sha[[s]]) && !is.na(trees[[i]]) && ss$tree_sha[[s]] != trees[[i]]) "tree"
      else if (!isTRUE(build %in% prior$class)) "class"
      else if (gen != as.integer(generation)) "generation"
      else if (isTRUE(as.logical(st$n_fns_r_null[[k]]))) "metrics"
      else if (is.na(st$detail_scanned[[k]]) && (detail_all_rows || newest)) "detail"
      else if (newest && (!isTRUE(as.logical(st$latest[[k]])) || is.na(st$datasets_scanned[[k]]))) "newest"
      else if (isTRUE(analyzer_at_least(build, "0.5.0")) && !v[[i]] %in% prior$text_ok) "text"
      else NA_character_
    if (is.na(out$reason[[i]])) {
      # This version's diff is against the exports of the one before it, and
      # reading that one again may give it others.
      out$pred_changed[[i]] <- !v[[i]] %in% prior$api$version ||
        (i > 1L && !is.na(out$reason[[i - 1L]])) ||
        !same(ss$prev_version[[s]], if (i > 1L) v[[i - 1L]] else NA_character_) ||
        !same(ss$prev_commit[[s]], if (i > 1L) versions_df$commit[[i - 1L]] else NA_character_)
    }
  }
  out$read <- !is.na(out$reason)
  out
}

# One version's API row: its exports added and removed against the version before.
.api_row <- function(package, version, curr_exports, prev_exports) {
  added_exp   <- setdiff(curr_exports, prev_exports %||% character(0L))
  removed_exp <- setdiff(prev_exports %||% character(0L), curr_exports)
  data.frame(
    package         = package,
    version         = version,
    exports_added   = as.character(jsonlite::toJSON(added_exp,   auto_unbox = FALSE)),
    exports_removed = as.character(jsonlite::toJSON(removed_exp, auto_unbox = FALSE)),
    n_exports       = length(curr_exports),
    stringsAsFactors = FALSE
  )
}

# A version's exports, read from its NAMESPACE alone, as the walk reads them.
.exports_at <- function(repo, ref, package, version) {
  err_file <- tempfile("git_ls_tree_", fileext = ".err")
  on.exit(unlink(err_file), add = TRUE)
  out <- suppressWarnings(system2("git", c("-C", repo, "ls-tree", "--name-only", ref, "--",
                                           "DESCRIPTION", "NAMESPACE"),
                                  stdout = TRUE, stderr = err_file, timeout = GIT_TIMEOUT))
  status <- attr(out, "status") %||% 0L
  if (!identical(as.integer(status), 0L)) {
    l <- if (file.exists(err_file)) readLines(err_file, warn = FALSE) else character(0L)
    l <- l[grepl("[^[:space:]]", l, useBytes = TRUE)]
    stop(.extract_failure("archive", ref, as.integer(status), if (length(l)) l[[1L]] else ""))
  }
  # git archive exits 128 on a pathspec that matches nothing. DESCRIPTION gives
  # the encoding of a NAMESPACE that is not UTF-8.
  if (!"NAMESPACE" %in% out) return(character(0L))
  tmp <- tempfile("exports_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- extract_version(repo, ref, tmp, paths = as.character(out))
  read_fn <- function(path) {
    full <- file.path(tmp, path)
    if (!file.exists(full)) return("")
    paste(readLines(full, warn = FALSE), collapse = "\n")
  }
  ctx <- build_context(package = package, version = version, ref = ref, date = NA_character_,
                       files = files, read_fn = read_fn)
  .retry_after_time_limit(ctx$namespace$exports,
                          error = function(e) character(0L)) %||% character(0L)
}

#' Analyze all versions of a cloned package repository.
#'
#' For each version (oldest first):
#'   1. Extracts the version tree via git archive.
#'   2. Builds a read_fn over the extracted files.
#'   3. Subsets the full-history churn to this version's commit.
#'   4. Builds a context with prev_exports from the preceding version.
#'   5. Calls analyze_version() to compute metrics.
#'   6. Records the per-version API diff (exports added/removed).
#'   7. Cleans up the extraction directory.
#'
#' Returns a list with three data.frames:
#'   $summary  one row per version, all metric columns + package/version/released
#'   $churn    package-stamped churn (package, version, file, added, deleted)
#'   $api      per-version export diff (package, version, exports_added,
#'             exports_removed, n_exports as JSON strings)
#'   $functions per-function detail (package, version, lang, name, exported,
#'             file, line, loc, n_params, cyclocomp), every version
#'   $edges    per-call-edge detail (package, version, graph, from, to), every
#'             version
#'   $external_calls calls to other packages (package, version, called_package,
#'             function, calls), latest version only
#'
#' This detail is emitted only by the analyzer binary: the binary-less R
#' fallback contributes zero detail rows. The latest version is the last row of
#' versions_df, which is ordered oldest-first.
#'
#' @param repo_dir  Path to the cloned git repository.
#' @param package   Package name string.
#' @param stamped   The package's versions whose stored row names an analyzer
#'   build. An analyzer that gives no usable result on one of them fails the
#'   package, so the R fallback never replaces that row.
#' @param limit     The address-space limit each analyzer runs under, an
#'   .analyzer_limit().
#' @param prior     The package's stored rows from .prior_state(). The walk then
#'   reads only the versions .read_plan() names; NULL reads every version.
#' @return Named list: $summary, $churn, $api, $functions, $edges,
#'   $external_calls, $datasets,
#'   $binary_versions: the versions whose metrics the analyzer binary
#'   produced, as opposed to the pure-R fallback, and $state, the version
#'   state rows (.version_state_rows), none for a version whose churn diff
#'   git did not finish. With a prior, also $skip: the plan, the
#'   newest version and whether it was read, its dataset marker, whether the
#'   package is unchanged or partly read, the derived columns of the versions
#'   skipped, and the versions whose rows (row_keys) and API, churn and state
#'   rows (api_keys) the write replaces. A partly read package's frames hold
#'   only what the write needs: the versions read and the diffs redone. An
#'   unchanged package's frames are empty.
analyze_package <- function(repo_dir, package, stamped = character(0L),
                            limit = .analyzer_limit(), prior = NULL) {
  versions_df <- list_versions(repo_dir)
  churn_all   <- package_churn(repo_dir)
  # The version state's read_at: the walk reads the commits listed just now.
  read_at     <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  t_plan      <- proc.time()[["elapsed"]]
  trees       <- .version_trees(repo_dir, versions_df$commit)
  plan        <- .read_plan(versions_df, trees, prior)
  .tally_add("skip_s", .secs_since(t_plan))

  summary_rows       <- vector("list", nrow(versions_df))
  api_rows           <- vector("list", nrow(versions_df))
  functions_rows     <- vector("list", nrow(versions_df))
  edges_rows         <- vector("list", nrow(versions_df))
  external_calls_rows <- vector("list", nrow(versions_df))
  datasets_rows      <- vector("list", nrow(versions_df))
  text_rows          <- vector("list", nrow(versions_df))
  # Whether the dataset reader ran on each version, which a zero-row dataset
  # frame cannot tell you: a package that ships no data and a package nothing
  # looked at both produce none.
  datasets_read      <- logical(nrow(versions_df))
  # Whether the analyzer binary produced each version's metrics, or the pure-R
  # fallback did. The caller stamps the running build on the rows collected by
  # the analyzer and must not stamp the others, and once the summary rows are
  # in one frame nothing about a row says which path wrote it.
  from_binary        <- logical(nrow(versions_df))
  prev_exports       <- NULL
  # FALSE after a version skipped with its stored diff, until a later version
  # needs its exports.
  prev_loaded        <- TRUE
  deprecation_series <- vector("list", nrow(versions_df))
  # Time-gated per-version heartbeat. A single package with thousands of versions
  # would otherwise grind silently after its worker's siblings have finished; this
  # emits at most one line per 30s of that package's runtime (zero for packages
  # under 30s), from the same fork, so live progress covers the long tail too.
  .hb_t0   <- Sys.time()
  .hb_last <- .hb_t0
  # Dataset records shared by this package's releases, two releases at a time.
  memo <- .record_memo()

  for (i in seq_len(nrow(versions_df))) {
    v      <- versions_df$version[i]
    ref    <- versions_df$ref[i]
    date   <- versions_df$date[i]
    commit <- versions_df$commit[i]
    if (as.numeric(difftime(Sys.time(), .hb_last, units = "secs")) >= 30) {
      .hb_last <- Sys.time()
      try({
        cat(sprintf("  %s: analyzing version %d/%d (pkg elapsed %.0fs)\n",
                    package, i, nrow(versions_df),
                    as.numeric(difftime(Sys.time(), .hb_t0, units = "secs"))),
            file = stdout())
        flush(stdout())
      }, silent = TRUE)
    }

    if (!plan$read[[i]]) {
      # Skipped: the stored row stands, and the walk carries what the versions
      # after it and the cross-version columns need from it.
      t_skip <- proc.time()[["elapsed"]]
      st <- prior$stored[match(v, prior$stored$version), , drop = FALSE]
      ss <- prior$state[match(v, prior$state$version), , drop = FALSE]
      if (plan$pred_changed[[i]]) {
        if (!prev_loaded) {
          prev_exports <- .exports_at(repo_dir, versions_df$ref[[i - 1L]], package,
                                      versions_df$version[[i - 1L]])
        }
        curr          <- .exports_at(repo_dir, ref, package, v)
        api_rows[[i]] <- .api_row(package, v, curr, prev_exports)
        prev_exports  <- curr
        prev_loaded   <- TRUE
      } else {
        a <- prior$api[match(v, prior$api$version), , drop = FALSE]
        api_rows[[i]] <- data.frame(package = package, version = v,
                                    exports_added = as.character(a$exports_added),
                                    exports_removed = as.character(a$exports_removed),
                                    n_exports = as.integer(a$n_exports),
                                    stringsAsFactors = FALSE)
        prev_loaded <- FALSE
      }
      summary_rows[[i]] <- stats::setNames(lapply(.CROSS_VERSION_INPUTS, function(cn) {
        x <- switch(cn, package = package, version = v, st[[cn]])
        if (is.null(x) || length(x) != 1L) NA else x
      }), .CROSS_VERSION_INPUTS)
      functions_rows[[i]] <- .empty_functions_df()
      edges_rows[[i]]     <- .empty_edges_df()
      external_calls_rows[[i]] <- .empty_external_calls_df()
      datasets_rows[[i]]  <- .empty_datasets_df()
      datasets_read[[i]]  <- isTRUE(as.logical(st$datasets_scanned))
      deprecation_series[[i]] <- list(symbols = .xv_json_to_chr(ss$deprecated),
                                      uses_lifecycle = isTRUE(as.logical(ss$uses_lifecycle)))
      .tally_add("skip_s", .secs_since(t_skip))
      next
    }
    if (!prev_loaded) {
      t_skip <- proc.time()[["elapsed"]]
      prev_exports <- .exports_at(repo_dir, versions_df$ref[[i - 1L]], package,
                                  versions_df$version[[i - 1L]])
      prev_loaded  <- TRUE
      .tally_add("skip_s", .secs_since(t_skip))
    }
    .tally_add("versions_read", 1)

    # Per-version work is wrapped in local() so on.exit fires per iteration
    # rather than accumulating in the outer function's exit handlers.
    # This ensures temp-dir cleanup even when the loop body throws.
    t_version <- proc.time()[["elapsed"]]
    iter <- local({
      tmp <- tempfile(pattern = paste0("ccm_", package, "_"))
      dir.create(tmp, recursive = TRUE)
      on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

      # A version that cannot be extracted fails the whole package, so every
      # stored row stays as it was. A cap that fires here extracts again into
      # an emptied directory.
      t_extract <- proc.time()[["elapsed"]]
      files <- .retry_after_time_limit({
        unlink(list.files(tmp, all.files = TRUE, no.. = TRUE, full.names = TRUE),
               recursive = TRUE, force = TRUE)
        extract_version(repo_dir, ref, tmp)
      }, error = function(e) stop(e))
      .tally_add("extract_s", .secs_since(t_extract))

      # Build a read_fn closed over this iteration's extraction directory
      read_fn <- local({
        .d <- tmp
        function(path) {
          full <- file.path(.d, path)
          if (!file.exists(full)) return("")
          paste(readLines(full, warn = FALSE), collapse = "\n")
        }
      })

      # Subset churn_all to this version's commit
      churn_v <- if (nrow(churn_all) > 0L && !is.na(commit)) {
        # Commit SHAs from list_versions may be full or abbreviated;
        # match on startsWith to handle both
        mask <- startsWith(churn_all$commit, commit) |
                startsWith(commit, churn_all$commit)
        ch <- churn_all[mask, c("file", "added", "deleted"), drop = FALSE]
        rownames(ch) <- NULL
        ch
      } else {
        data.frame(file = character(0L), added = integer(0L),
                   deleted = integer(0L), stringsAsFactors = FALSE)
      }

      ctx <- build_context(
        package      = package,
        version      = v,
        ref          = ref,
        date         = date,
        files        = files,
        read_fn      = read_fn,
        churn_df     = churn_v,
        prev_exports = prev_exports
      )

      # Prefer the rpkg-analyzer binary (a superset of analyze_version, computed
      # from the same extracted source); fall back to the R groups when absent.
      metrics <- analyze_with_binary(tmp, memo = memo, protect = v %in% stamped,
                                     limit = limit)
      binary_ran <- !is.null(metrics)
      if (is.null(metrics)) {
        metrics <- analyze_version(ctx)
      } else if (is.null(metrics[["analyzer_version"]])) {
        # Which build produced this row is what lets a later run tell data it
        # already holds from data a newer build would describe differently.
        # Taken from the binary rather than from its output, so a build that
        # does not report itself still leaves the column behind and the
        # re-scan queue can still settle.
        #
        # The column says which analyzer build collected the row, and it is
        # written here and in the shard's own stamp, both on rows the binary
        # produced. It is empty on a row the pure-R fallback wrote, which is
        # not a gap to be filled: nothing named rpkg-analyzer was involved,
        # and a build named there would say the opposite.
        metrics[["analyzer_version"]] <- rpkg_analyzer_version()
      }

      # Capture the per-function and per-call detail before metrics is mutated.
      # Present only when the analyzer binary ran; NULL under the R fallback.
      detail_fns <- attr(metrics, "functions")
      detail_eg  <- attr(metrics, "edges")
      detail_ex  <- attr(metrics, "external_calls")
      detail_ds  <- attr(metrics, "datasets")
      text_row   <- if (binary_ran) {
        .release_text_rows(package, v, attr(metrics, "dcf"),
                           attr(metrics, "release_notes"),
                           metrics[["analyzer_version"]])
      }

      dep_sig <- .retry_after_time_limit(
        deprecation_signals(ctx),
        error = function(e) list(symbols = character(0L), uses_lifecycle = FALSE)
      )

      # Stamp identity columns
      metrics[["package"]]  <- package
      metrics[["version"]]  <- v
      metrics[["released"]] <- date %||% NA_character_

      # Coerce each metric to a length-1 scalar (guard against bad group output)
      safe_metrics <- lapply(metrics, function(x) {
        if (is.null(x) || length(x) != 1L) NA else x
      })

      # API diff
      curr_exports <- .retry_after_time_limit(ctx$namespace$exports,
                                              error = function(e) character(0L))
      curr_exports <- curr_exports %||% character(0L)
      api_row <- .api_row(package, v, curr_exports, prev_exports)

      # Detail is stored for EVERY version (the analyzer already computes it per
      # version above). Stamp with package + version; a version with no detail
      # contributes no rows.
      is_latest <- (i == nrow(versions_df))

      functions_row <- if (!is.null(detail_fns) && nrow(detail_fns) > 0L) {
        data.frame(
          package   = package,
          version   = v,
          lang      = detail_fns$lang,
          name      = detail_fns$name,
          exported  = detail_fns$exported,
          file      = detail_fns$file,
          line      = detail_fns$line,
          loc       = detail_fns$loc,
          n_params  = detail_fns$n_params,
          cyclocomp = detail_fns$cyclocomp,
          stringsAsFactors = FALSE
        )
      } else {
        .empty_functions_df()
      }

      edges_row <- if (!is.null(detail_eg) && nrow(detail_eg) > 0L) {
        data.frame(
          package = package,
          version = v,
          graph   = detail_eg$graph,
          from    = detail_eg$from,
          to      = detail_eg$to,
          stringsAsFactors = FALSE
        )
      } else {
        .empty_edges_df()
      }

      # The calls to other packages are kept for the latest version alone.
      external_calls_row <- if (is_latest && !is.null(detail_ex) && nrow(detail_ex) > 0L) {
        cbind(package = package, version = v, detail_ex, stringsAsFactors = FALSE)
      } else {
        .empty_external_calls_df()
      }

      # Datasets are kept for every version so the content fingerprint can reveal
      # when a dataset's data changed between releases; storage stays small
      # because the heavy profile is content-addressed and deduped downstream.
      # is_current marks the latest version's rows; fp_algo_version pins the
      # fingerprint canonicalization so a future change is a planned rebuild.
      datasets_row <- if (!is.null(detail_ds) && nrow(detail_ds) > 0L) {
        cbind(package = package, version = v,
              is_current = as.integer(is_latest), fp_algo_version = FP_ALGO_VERSION,
              detail_ds, stringsAsFactors = FALSE)
      } else {
        .empty_datasets_df()
      }

      list(safe_metrics = safe_metrics, api_row = api_row, prev_exports = curr_exports,
           dep_sig = dep_sig, functions_row = functions_row, edges_row = edges_row,
           external_calls_row = external_calls_row,
           datasets_row = datasets_row, datasets_read = !is.null(detail_ds),
           text_row = text_row, from_binary = binary_ran)
    })

    .tally_add("versions_s", .secs_since(t_version))
    summary_rows[[i]]       <- iter$safe_metrics
    api_rows[[i]]           <- iter$api_row
    functions_rows[[i]]     <- iter$functions_row
    edges_rows[[i]]         <- iter$edges_row
    external_calls_rows[[i]] <- iter$external_calls_row
    datasets_rows[[i]]      <- iter$datasets_row
    text_rows[i]            <- list(iter$text_row)
    datasets_read[[i]]      <- isTRUE(iter$datasets_read)
    from_binary[[i]]        <- isTRUE(iter$from_binary)
    prev_exports            <- iter$prev_exports
    deprecation_series[[i]] <- iter$dep_sig
  }

  # The columns of the versions read. They lead the frame, and a column only a
  # skipped version's inputs-only row carries is not written.
  read_cols <- unique(unlist(lapply(summary_rows[plan$read], names)))

  # Assemble summary data.frame from list of named lists
  summary_df <- if (length(summary_rows) > 0L) {
    # Collect all column names across rows (groups may differ if some fail)
    all_cols <- unique(c(read_cols, unlist(lapply(summary_rows, names))))
    rows_df  <- lapply(summary_rows, function(r) {
      row <- lapply(all_cols, function(cn) {
        v <- r[[cn]]
        if (is.null(v)) NA else v
      })
      names(row) <- all_cols
      as.data.frame(row, stringsAsFactors = FALSE)
    })
    do.call(rbind, rows_df)
  } else {
    data.frame()
  }

  # Stamp churn with package name
  churn_df <- if (nrow(churn_all) > 0L) {
    data.frame(
      package = package,
      version = churn_all$version,
      file    = churn_all$file,
      added   = churn_all$added,
      deleted = churn_all$deleted,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      package = character(0L), version = character(0L),
      file    = character(0L), added   = integer(0L),
      deleted = integer(0L),  stringsAsFactors = FALSE
    )
  }

  api_df <- if (length(api_rows) > 0L) {
    do.call(rbind, api_rows)
  } else {
    data.frame(
      package         = character(0L), version         = character(0L),
      exports_added   = character(0L), exports_removed = character(0L),
      n_exports       = integer(0L),
      stringsAsFactors = FALSE
    )
  }

  functions_df <- if (length(functions_rows) > 0L) {
    do.call(rbind, functions_rows)
  } else {
    .empty_functions_df()
  }

  edges_df <- if (length(edges_rows) > 0L) {
    do.call(rbind, edges_rows)
  } else {
    .empty_edges_df()
  }

  external_calls_df <- if (length(external_calls_rows) > 0L) {
    do.call(rbind, external_calls_rows)
  } else {
    .empty_external_calls_df()
  }

  datasets_df <- .rbind_datasets(datasets_rows) %||% .empty_datasets_df()

  # The marker lives on the latest row, so it is the latest version's scan that
  # decides it. Reaching for the last element of the vector rather than any() is
  # deliberate: an older version read while the newest one was not says nothing
  # about what the package's current row carries.
  summary_df <- add_cross_version_metrics(
    summary_df, api_df, deprecation_series,
    datasets_read = length(datasets_read) > 0L &&
      isTRUE(datasets_read[[length(datasets_read)]]))

  state_df <- .version_state_rows(package, versions_df, trees, deprecation_series, read_at)
  # A release whose churn diff git did not finish gets no state row, so the
  # next run reads it again rather than skipping it without its churn.
  no_churn <- attr(churn_all, "failed")
  if (length(no_churn)) state_df <- state_df[!state_df$version %in% no_churn, , drop = FALSE]

  out <- list(
    summary   = summary_df,
    churn     = churn_df,
    api       = api_df,
    functions = functions_df,
    edges     = edges_df,
    external_calls = external_calls_df,
    datasets  = datasets_df,
    # DESCRIPTION and release-notes text from the versions the analyzer read.
    text      = .release_text_collect(
      text_rows, if (nrow(versions_df)) versions_df$version[nrow(versions_df)] else NA_character_),
    # The versions the analyzer binary produced, which is the only thing that
    # tells those summary rows from the ones the pure-R fallback wrote once
    # they are in the same frame. The caller stamps the running build on these
    # and leaves the rest naming nobody.
    binary_versions = as.character(versions_df$version[from_binary]),
    state     = state_df
  )
  if (is.null(prior)) return(out)

  n    <- nrow(versions_df)
  read <- plan$version[plan$read]
  redo <- plan$version[plan$pred_changed]
  # An empty listing says more about the clone than about the package, so it
  # deletes nothing, as upsert_shard keeps a package that yields no rows.
  gone <- if (n > 0L) setdiff(as.character(prior$stored$version), plan$version) else character(0L)
  unchanged <- !length(read) && !length(redo) && !length(gone)
  partial   <- !unchanged && !all(plan$read)
  skipped   <- !plan$read
  if (partial || unchanged) {
    # What the write needs: the versions read and the diffs redone. A churn row
    # is a diff from the release before, so a redone diff's churn is new too.
    # Skipped versions added no detail, dataset or text rows.
    drop <- setdiff(.CROSS_VERSION_INPUTS, c("package", "version", read_cols))
    out$summary <- summary_df[plan$read, setdiff(names(summary_df), drop), drop = FALSE]
    out$api     <- api_df[api_df$version %in% c(read, redo), , drop = FALSE]
    out$churn   <- churn_df[churn_df$version %in% c(read, redo), , drop = FALSE]
    # A redone diff's state row keeps what its version was read from.
    state  <- state_df[state_df$version %in% c(read, redo), , drop = FALSE]
    redone <- state$version %in% redo
    k      <- match(state$version[redone], prior$state$version)
    for (cn in c("commit_sha", "tree_sha", "deprecated", "uses_lifecycle", "read_at",
                 "rows_generation")) {
      state[[cn]][redone] <- prior$state[[cn]][k]
    }
    out$state <- state
    for (f in c("summary", "api", "churn", "state")) rownames(out[[f]]) <- NULL
  }
  out$skip <- list(
    plan        = plan,
    newest      = if (n > 0L) versions_df$version[[n]] else NA_character_,
    newest_read = n > 0L && isTRUE(plan$read[[n]]),
    read_marker = n > 0L && isTRUE(as.logical(summary_df$datasets_scanned[[n]])),
    unchanged   = unchanged,
    partial     = partial,
    derived     = data.frame(package = rep(package, sum(skipped)),
                             version = plan$version[skipped],
                             summary_df[skipped, .CROSS_VERSION_COLS, drop = FALSE],
                             stringsAsFactors = FALSE, row.names = NULL),
    row_keys    = unique(c(read, gone)),
    api_keys    = unique(c(read, redo, gone)))
  out
}
