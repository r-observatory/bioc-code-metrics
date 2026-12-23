# scripts/config.R: pipeline-wide constants and base helpers.
# Source this first; all other scripts assume these are defined.

BIOC_GIT_BASE <- "https://github.com/bioc"
# Bioconductor's own git server, tried when a clone from github.com/bioc fails
# for any reason but its time limit. Most packages github.com/bioc lacks hold a
# file over 100 MiB or more than 2 GB of history, which GitHub refuses.
BIOC_GIT_FALLBACK_BASE <- "https://git.bioconductor.org/packages"
# Too big for a runner even from there: 3.3 GB of history and a 2.8 GB file
# the analyzer reads whole.
BIOC_GIT_FALLBACK_SKIP <- c("ChIPXpressData")
PUBLISH_REPO  <- "r-observatory/bioc-code-metrics"
DB_FILENAME   <- "bioc-code-metrics.db"
DATA_DB_FILENAME <- "bioc-data-metrics.db"
# Backoff between attempts at the bioconductor.org release lookup, in seconds;
# one more attempt is made than there are waits. The first wait is small because
# most failures are a one-off blip; the tail covers a real outage, of the kind
# that served 504 for at least eight minutes on 2026-07-26.
RELEASE_RETRY_WAITS_S <- c(5, 15, 30, 60, 120, 300, 600)

SHARD_SIZE         <- 100L
MAX_CLONE_FAILURES <- 5L
WORK_DIR           <- "work"

# How many times a package may be handed to the analyzer without being read
# before the backfill queues stop asking for it. The same shape as
# MAX_CLONE_FAILURES, for the same reason: a package with no way of leaving a
# queue keeps the pipeline reporting a change forever and publishing a dated
# release for a database that has not moved.
#
# The queues it governs are the ones only the analyzer can satisfy. n_fns_r and
# the dataset rows come from the binary and from nowhere else, so a package the
# pure-R fallback analysed carries neither, and both queues hand it straight
# back. Nothing about the package changes between one such run and the next.
#
# Lower than the clone cap because the two failures are not alike. A clone
# fails on the network, so the next attempt is a genuinely different one and
# five of them are worth making. A read fails on what the package contains, and
# one build's answer is the same every time it is asked: the second attempt is
# there for a run that failed for a reason other than the package, a killed
# worker or a timeout, and a third would only collect the same answer again.
#
# Not a permanent verdict. The record carries the build that could not read the
# package, and a later build clears it, so the retirement lasts exactly as long
# as the reader it was measured against.
MAX_ANALYZER_READ_ATTEMPTS <- 2L

# Builds whose output the pinned build reproduces record for record, as the
# analyzer gate report quoted in the pin PR shows, but for the rows
# ANALYZER_REREAD names. A build not listed stands alone, so leaving one out
# costs a rescan and never skips one.
ANALYZER_SAME_OUTPUT <- c("0.5.0", "0.5.1", "0.5.2", "0.5.3")

# Rows of those builds that are read again all the same. A row that one of
# `builds` wrote is read again when any of these holds:
#
# - `column` is above 0. 0.5.3 counts a function as exported when an
#   exportPattern() in the NAMESPACE matches its name, and the builds before it
#   did not. export_patterns is the number of patterns.
# - ANALYZER_REREAD_FILE lists its package. 0.5.3 also reads names in quotes or
#   backticks, and a NAMESPACE that is not UTF-8. No column shows either, so the
#   packages were found by reading the NAMESPACE of every version.
# - It was written on or after `since`, the day that list was made. A version
#   that came out later may need to be on it.
#
# Every other row is the same. A row with no count or no day is read again too,
# since it may be one of these. All of this happens once, because the row
# written in its place names the new build.
#
# The rule rests while one of `builds` is running: that build would write the
# same row again, and the package would never leave the queue. A build after
# 0.5.3 that changes nothing needs only its place in the list above. For one
# that changes other rows, replace this rule only when no row it names is left,
# and otherwise keep both conditions: a row it no longer names counts as
# current. NULL means there is no rule.
ANALYZER_REREAD <- list(builds = c("0.5.0", "0.5.1", "0.5.2"), column = "export_patterns",
                        since = "2026-12-22")
ANALYZER_REREAD_FILE <- file.path("scripts", "analyzer-reread-packages.txt")

# Timeouts, crashes and git timeouts a package may take under one analyzer
# build and one WORKER_TIMEOUT before it is parked. A timeout costs a worker
# at least WORKER_TIMEOUT, and three in three runs is not one slow runner.
MAX_TIMEOUT_FAILURES <- 3L

# Days after which a fetch-parked package with no stored rows is tried once
# more, for a repository that appears later on github.com/bioc or the fallback.
FETCH_RECHECK_DAYS <- 7L

SUMMARY_TABLE <- "bioc_code_summary"
CHURN_TABLE   <- "bioc_code_churn"
API_TABLE     <- "bioc_api_history"
# The commit, tree and deprecation signals each stored version was read from.
# Pipeline state: the merger does not copy it, and the code manifest counts the
# summary rows it lacks.
VERSION_STATE_TABLE <- "bioc_version_state"

# A pull request that changes the rows R writes for one version bumps this and
# regenerates tests/testthat/fixtures/rows-golden.json.
ROWS_GENERATION <- 1L

# Read only the stored releases whose rows are not current, unless VERSION_SKIP is
# 0, false, off or no, in any case. Any other value, empty included, leaves it on.
.version_skip_on <- function(value = Sys.getenv("VERSION_SKIP", unset = "")) {
  !tolower(trimws(value)) %in% c("0", "false", "off", "no")
}
VERSION_SKIP <- .version_skip_on()

# Per-git-subprocess timeout in seconds. A hard cap so a pathological repo
# cannot stall a parallel shard. Overridable via GIT_TIMEOUT env var.
GIT_TIMEOUT <- as.integer(Sys.getenv("GIT_TIMEOUT", unset = "300"))

# The cap on a clone from BIOC_GIT_FALLBACK_BASE, whose repositories are the
# big ones: ELMER.data (2.4 GB) took 371 s on a home connection. Overridable via
# FALLBACK_GIT_TIMEOUT.
FALLBACK_GIT_TIMEOUT <- as.integer(Sys.getenv("FALLBACK_GIT_TIMEOUT", unset = "900"))

# Number of parallel workers for the per-package clone+analyze step.
# Default: all logical cores (overridable via ANALYSIS_CORES env var).
ANALYSIS_CORES <- {
  dc <- suppressWarnings(parallel::detectCores(logical = TRUE))
  max(1L, as.integer(Sys.getenv("ANALYSIS_CORES",
    unset = as.character(if (is.na(dc)) 1L else dc))))
}

# Per-package analysis timeout in seconds. A hard cap so a pathological
# file in a metric group (e.g. a catastrophic regex) cannot stall a shard.
# Overridable via WORKER_TIMEOUT env var. The default is 2,400 s because
# packages that finish have taken more than 1,500 s.
WORKER_TIMEOUT <- as.integer(Sys.getenv("WORKER_TIMEOUT", unset = "2400"))

# The address space one analyzer process may take, in MiB, set with prlimit
# where the runner has it. An analyzer past it aborts, which fails its package
# and leaves the stored rows as they were. 0 is no limit. Overridable via the
# ANALYZER_MEMORY_LIMIT_MB env var: after its spaces are trimmed, a value of
# decimal digits alone, at most 2147483647, names the limit, and any other
# value, an empty one included, leaves the default. as.integer would read
# "0.5" and "NaN" as 0 and "1e3" as 1000.
ANALYZER_MEMORY_LIMIT_MB <- {
  mb <- trimws(Sys.getenv("ANALYZER_MEMORY_LIMIT_MB", unset = ""))
  if (grepl("^[0-9]+$", mb) && as.numeric(mb) <= .Machine$integer.max) as.integer(mb) else 3072L
}

# The most one worker's progress line may be, in bytes. The forks share fd 1,
# and a write within PIPE_BUF (at least 512 bytes by POSIX) arrives whole, so
# a line that now carries a failure's reason cannot be split by another fork's.
WORKER_LINE_MAX_BYTES <- 512L

# The largest column profile a single dataset row may carry, in bytes.
#
# Nothing bounded this. The profile is a JSON array with one entry per column,
# so its size follows the width of what was read, and a file read as something
# it is not can be read as having millions of columns: three such values in the
# sibling CRAN pipeline's published data measure 321 MB, 117 MB and 63 MB, from
# an analyzer that mistook a file with only carriage returns for one very long
# line. Nothing about that misparse is specific to CRAN, and both pipelines'
# dataset tables load into the same viewer database.
#
# A value that size is not merely large, it is unservable. The viewer's MySQL
# refuses any single value over max_allowed_packet, whose 32 MiB ceiling is a
# hard one that cannot be raised, and a write over it fails the load of the
# whole table rather than of the one row. That has already cost this org three
# days of cold loads.
#
# 4 MiB is an eighth of that ceiling, so a refused row still leaves the rest of
# the profile room inside a packet, and it is far above what a real schema
# costs: one column's entry runs to a few hundred bytes, so this is thousands
# of columns before anything is refused. The bound is aimed at the misparse,
# not at wide data.
MAX_DATASET_COLUMNS_BYTES <- 4 * 1024^2

#' Null/empty coalescing operator.
#' Returns b when a is NULL, length-0, or a scalar NA.
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0L || (length(a) == 1L && is.na(a))) b else a
}

# The message R raises when the elapsed limit set by setTimeLimit fires.
.time_limit_msg <- function() gettext("reached elapsed time limit", domain = "R")

.is_time_limit <- function(e) {
  grepl(.time_limit_msg(), conditionMessage(e), fixed = TRUE)
}

# tryCatch(expr, error = error), except that the elapsed limit firing inside
# expr evaluates expr once more. R clears the limit when it fires, so a handler
# that swallowed it would store its fallback as data. expr runs in the caller's
# frame, as it does under tryCatch.
.retry_after_time_limit <- function(expr, error) {
  ex  <- substitute(expr)
  env <- parent.frame()
  tryCatch(eval(ex, env), error = function(e) {
    if (.is_time_limit(e)) tryCatch(eval(ex, env), error = error) else error(e)
  })
}

# A failure reason safe to print or store: tokens replaced by ***, bytes that
# are not UTF-8 written as <xx>, one line, at most max_bytes.
.redact_reason <- function(x, max_bytes = 512L) {
  s <- paste(as.character(x[!is.na(x)]), collapse = "\n")
  s <- iconv(s, from = "UTF-8", to = "UTF-8", sub = "byte")
  s <- gsub("x-access-token:[^@]*@", "***", s, perl = TRUE)
  s <- gsub("gh[pousr]_[A-Za-z0-9]+", "***", s, perl = TRUE)
  s <- gsub("github_pat_[A-Za-z0-9_]+", "***", s, perl = TRUE)
  s <- gsub("[[:space:]]+", " ", trimws(s))
  if (nchar(s, type = "bytes") <= max_bytes) return(s)
  chars <- strsplit(s, "")[[1L]]
  keep  <- cumsum(nchar(chars, type = "bytes")) <= max_bytes - 3L
  paste0(paste(chars[keep], collapse = ""), "...")
}

# Bioconductor rows describe the release branch as git holds it, before R CMD build.
ANALYZER_INPUT_KIND <- "git"

# DESCRIPTION and NEWS text for every analysed release, kept inside the code database.
RELEASE_TEXT_DB_FILENAME    <- DB_FILENAME
DESCRIPTION_HISTORY_TABLE   <- "bioc_description_history"
RELEASE_NOTES_HISTORY_TABLE <- "bioc_release_notes_history"
RELEASE_TEXT_VERSIONS_TABLE <- "bioc_release_text_versions"
# The package version of each analysed release, the one field of the per-release text history the merger copies.
RELEASE_VERSIONS_TABLE      <- "bioc_release_versions"
DESCRIPTION_FIELDS_TABLE    <- "bioc_description_fields"
RELEASE_NOTES_TABLE         <- "bioc_release_notes"

# The merged latest-only tables cap each value here, far under MySQL's 32 MiB packet.
RELEASE_TEXT_FIELD_MAX_BYTES <- 16384L

# More missing history than this means the text tables are the wrong copy.
RELEASE_TEXT_REQUEUE_MAX <- 2000L
