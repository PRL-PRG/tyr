#!/usr/bin/env Rscript
# Types a package after its dependencies (`tyr --recursive` runs this script).
#
# The dependencies are the packages the package imports or depends on, and
# theirs, recursively, but for R's base packages (the prelude has their
# signatures). Each one is downloaded as source and typed by tyr, in strict
# mode, a package after its own dependencies, several at a time. Their
# signatures go to a cache in r-typeshed's layout (`--typedecl-dir`), given to
# the next runs after the hand-written r-typeshed (`--typeshed`, merged per
# function). The package itself is typed last, with the same signatures.
#
# Usage:
#   Rscript recursive.R [--tyr EXE] [--typeshed DIR]... [--cache DIR]
#                       [--jobs N] [--mem-per-job GB] [--mem-limit GB]
#                       [--package-timeout SECONDS]
#                       [--source PKG=REF]... [--lib DIR]... [--refresh]
#                       [--] [tyr options] <package-dir>
#   Rscript recursive.R --deps-only [same options] <package-dir>...
#
#   --tyr EXE                tyr's binary (default: $TYR, or tyr on the PATH).
#   --typeshed DIR           hand-written signatures (r-typeshed), before the
#                            cache (repeatable; default: $TYR_TYPESHED).
#   --cache DIR              the cache (default: ~/.cache/tyr/typeshed). Also
#                            holds the sources, the logs and the reports.
#   --jobs N                 tyr runs at a time (default: the cores, as many as
#                            fit in the memory at --mem-per-job each).
#   --mem-per-job GB         the memory a tyr run may need (default: 4).
#   --mem-limit GB           the address-space limit of a dependency's run
#                            (default: the memory divided by --jobs, at least
#                            --mem-per-job; 0 for none). A run over it fails
#                            with the status "memory".
#   --package-timeout S      kill the run of a dependency after S seconds.
#   --source PKG=REF         where to get PKG: a pak reference (cran::PKG@1.0,
#                            github::user/repo, bioc::PKG, local::/path...).
#   --lib DIR                a library where the installed packages are
#                            looked up (repeatable; before .libPaths()).
#   --refresh                type the dependencies again even if cached.
#   --deps-only              type the dependencies, not the packages: then
#                            several packages may be given, and their
#                            dependencies are typed together, each once (the
#                            r-typing dashboard does this before its runs).
#                            A given package that another one depends on is
#                            typed as a dependency, from its directory.
#
# The tyr options go to the run of the package. The runs of the dependencies
# only get those that do not write anything nor change what is checked:
# --prelude, --timeout, --memory-limit, -I, --fallback-c-signature,
# --fallback-mode, --allow-charsxp, --lambda-rec.
#
# Where a dependency comes from: --source if given, otherwise its installed
# DESCRIPTION (GitHub for a package installed from GitHub, Bioconductor for
# one with biocViews, CRAN otherwise), at its installed version. A dependency
# that is not installed is taken from CRAN at its latest version.
#
# A dependency is not typed again if the cache has it at that version
# (METADATA's Version), unless --refresh. A dependency that cannot be
# downloaded or typed is reported, and the packages that depend on it are
# typed all the same (its names are then unknown to them).
#
# The packages are the last arguments, the directories with a DESCRIPTION.
#
# At the end, a summary of the dependencies goes to the standard error. The
# exit code is tyr's on the package (0 with --deps-only).

# ===== Options =====

args <- commandArgs(trailingOnly = TRUE)
opt <- list(tyr = Sys.getenv("TYR", "tyr"), typeshed = character(), cache = NULL,
            jobs = NA_integer_, mem_per_job = 4, mem_limit = NA_real_, package_timeout = NA_real_,
            source = character(), lib = character(), refresh = FALSE, deps_only = FALSE)
env_ts <- Sys.getenv("TYR_TYPESHED", "")
forwarded <- character()
pkg_dir <- NULL
i <- 1
value <- function() {
  if (i + 1 > length(args)) stop("missing value after ", args[i], call. = FALSE)
  args[i + 1]
}
while (i <= length(args)) {
  a <- args[i]
  step <- 2
  switch(a,
    "--tyr" = opt$tyr <- value(),
    "--typeshed" = opt$typeshed <- c(opt$typeshed, value()),
    "--cache" = opt$cache <- value(),
    "--jobs" = opt$jobs <- as.integer(value()),
    "--mem-per-job" = opt$mem_per_job <- as.numeric(value()),
    "--mem-limit" = opt$mem_limit <- as.numeric(value()),
    "--package-timeout" = opt$package_timeout <- as.numeric(value()),
    "--source" = {
      kv <- value(); eq <- regexpr("=", kv, fixed = TRUE)
      if (eq < 2) stop("--source wants PKG=REF, not ", kv, call. = FALSE)
      opt$source[substr(kv, 1, eq - 1)] <- substr(kv, eq + 1, nchar(kv))
    },
    "--lib" = opt$lib <- c(opt$lib, value()),
    "--refresh" = { opt$refresh <- TRUE; step <- 1 },
    "--deps-only" = { opt$deps_only <- TRUE; step <- 1 },
    "--" = { forwarded <- c(forwarded, args[-seq_len(i)]); i <- length(args); step <- 1 },
    { forwarded <- c(forwarded, a); step <- 1 })
  i <- i + step
}
# The packages: the last arguments that are directories with a DESCRIPTION
# (tyr's usage puts the package last).
is_pkg <- function(a) file.exists(file.path(a, "DESCRIPTION"))
n_pkgs <- 0
while (n_pkgs < length(forwarded) && is_pkg(forwarded[length(forwarded) - n_pkgs])) n_pkgs <- n_pkgs + 1
if (!n_pkgs) stop("no package directory given", call. = FALSE)
if (n_pkgs > 1 && !opt$deps_only) stop("several packages need --deps-only", call. = FALSE)
pkg_dirs <- normalizePath(forwarded[(length(forwarded) - n_pkgs + 1):length(forwarded)])
forwarded <- forwarded[seq_len(length(forwarded) - n_pkgs)]
pkg_dir <- pkg_dirs[1]
if (!length(opt$typeshed) && nzchar(env_ts))
  opt$typeshed <- strsplit(env_ts, ":", fixed = TRUE)[[1]]
opt$typeshed <- normalizePath(opt$typeshed[nzchar(opt$typeshed)], mustWork = TRUE)
if (is.null(opt$cache)) opt$cache <- file.path(path.expand("~"), ".cache", "tyr", "typeshed")
dir.create(opt$cache, recursive = TRUE, showWarnings = FALSE)
opt$cache <- normalizePath(opt$cache)
for (d in c("packages", "sources", "downloads", "logs", "staging"))
  dir.create(file.path(opt$cache, d), showWarnings = FALSE)
lib <- c(opt$lib, .libPaths())

# The tyr options a dependency's run gets: (flag, takes a value).
dep_flags <- c("--prelude" = TRUE, "--timeout" = TRUE, "--memory-limit" = TRUE, "-I" = TRUE,
               "--fallback-c-signature" = FALSE, "--fallback-mode" = TRUE,
               "--allow-charsxp" = FALSE, "--lambda-rec" = TRUE)
dep_options <- local({
  out <- character(); j <- 1
  while (j <= length(forwarded)) {
    f <- forwarded[j]
    if (f %in% names(dep_flags)) {
      n <- if (dep_flags[[f]]) 1 else 0
      out <- c(out, forwarded[j:(j + n)]); j <- j + n + 1
    } else j <- j + 1
  }
  # A relative path (a prelude) is relative to where tyr was started.
  out
})

say <- function(...) message("tyr --recursive: ", ...)
`%||%` <- function(x, y) if (is.null(x)) y else x

# ===== The dependencies =====

# The package names of a DESCRIPTION dependency field ("a (>= 1.0), b").
dep_names <- function(field) {
  if (is.null(field) || is.na(field) || !nzchar(field)) return(character())
  x <- trimws(sub("\\(.*\\)", "", strsplit(gsub("\n", " ", field), ",")[[1]]))
  setdiff(x[nzchar(x)], "R")
}
base_pkgs <- rownames(installed.packages(priority = "base"))
cran_db <- NULL
cran <- function() {
  if (is.null(cran_db)) {
    repos <- getOption("repos")
    if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@"))
      repos <- c(CRAN = "https://cloud.r-project.org")
    cran_db <<- available.packages(repos = repos)
  }
  cran_db
}

# What is known of a package: its version, its dependencies, where to get it.
describe <- function(p) {
  if (p %in% names(given)) {
    # One of the packages given (--deps-only): from its directory.
    dd <- read.dcf(file.path(given[[p]], "DESCRIPTION"))[1, ]
    g <- function(k) if (k %in% names(dd)) dd[[k]] else NA_character_
    return(list(version = g("Version"), deps = c(dep_names(g("Depends")), dep_names(g("Imports"))),
                ref = paste0("local::", given[[p]]), installed = FALSE))
  }
  d <- suppressWarnings(packageDescription(p, lib.loc = lib))
  if (is.list(d) || inherits(d, "packageDescription")) {
    f <- function(k) { v <- d[[k]]; if (is.null(v)) NA_character_ else v }
    ref <- if (p %in% names(opt$source)) opt$source[[p]]
      else if (identical(tolower(f("RemoteType")), "github"))
        sprintf("github::%s/%s@%s", f("RemoteUsername"), f("RemoteRepo"), f("RemoteSha"))
      else if (!is.na(f("biocViews"))) paste0("bioc::", p)
      else sprintf("cran::%s@%s", p, f("Version"))
    list(version = f("Version"), deps = c(dep_names(f("Depends")), dep_names(f("Imports"))),
         ref = ref, installed = TRUE)
  } else {
    if (p %in% names(opt$source) && grepl("^local::", opt$source[[p]])) {
      # Not installed, but given as a local directory: its own DESCRIPTION.
      dd <- read.dcf(file.path(sub("^local::", "", opt$source[[p]]), "DESCRIPTION"))[1, ]
      g <- function(k) if (k %in% names(dd)) dd[[k]] else NA_character_
      return(list(version = g("Version"), deps = c(dep_names(g("Depends")), dep_names(g("Imports"))),
                  ref = opt$source[[p]], installed = FALSE))
    }
    db <- tryCatch(cran(), error = function(e) NULL)
    if (is.null(db) || !(p %in% rownames(db))) return(NULL)
    say(p, " is not installed: CRAN's latest version, ", db[p, "Version"])
    list(version = db[p, "Version"],
         deps = c(dep_names(db[p, "Depends"]), dep_names(db[p, "Imports"])),
         ref = if (p %in% names(opt$source)) opt$source[[p]] else paste0("cran::", p),
         installed = FALSE)
  }
}

# The packages given, by name.
given <- list()
for (d in pkg_dirs) given[[read.dcf(file.path(d, "DESCRIPTION"))[1, "Package"]]] <- d
target_name <- names(given)[1]
pkgs <- list()      # name -> describe(), for every dependency
unknown <- character()
queue <- setdiff(unlist(lapply(names(given), function(p) describe(p)$deps)), base_pkgs)
while (length(queue)) {
  p <- queue[1]; queue <- queue[-1]
  if (p %in% c(names(pkgs), unknown)) next
  d <- describe(p)
  if (is.null(d)) { unknown <- c(unknown, p); say(p, ": not installed, and not on CRAN"); next }
  d$deps <- setdiff(d$deps, base_pkgs)
  pkgs[[p]] <- d
  queue <- c(queue, d$deps)
}

# ===== What is left to type =====

cached_version <- function(p) {
  f <- file.path(opt$cache, "packages", p, "METADATA")
  if (!file.exists(f)) return(NA_character_)
  m <- read.dcf(f)[1, ]
  if ("Version" %in% names(m)) m[["Version"]] else NA_character_
}
status <- setNames(rep("pending", length(pkgs)), names(pkgs))
for (p in names(pkgs))
  if (!opt$refresh && identical(cached_version(p), pkgs[[p]]$version)) status[[p]] <- "cached"

# ===== One dependency =====

# Its sources: a local directory as it is, otherwise pak's download, unpacked.
fetch <- function(p, d) {
  if (grepl("^local::", d$ref)) {
    path <- sub("^local::", "", d$ref)
    if (dir.exists(path)) return(normalizePath(path))
  }
  dl <- file.path(opt$cache, "downloads", p)
  unlink(dl, recursive = TRUE); dir.create(dl)
  r <- pak::pkg_download(d$ref, dest_dir = dl, dependencies = FALSE, platforms = "source")
  tarball <- r$fulltarget[r$package == p][1]
  if (is.na(tarball) || !file.exists(tarball)) stop("pak downloaded no source tarball of ", p)
  src <- file.path(opt$cache, "sources", paste0(p, "_", d$version))
  unlink(src, recursive = TRUE); dir.create(src)
  utils::untar(tarball, exdir = src)
  file.path(src, p)
}

typeshed_args <- function() c(rbind("--typeshed", c(opt$typeshed, opt$cache)))

# One line of an error message.
one_line <- function(e) gsub("\\s+", " ", trimws(paste(conditionMessage(e), collapse = " ")))

# Whether the run whose standard error is [err] ran out of memory: OCaml's
# message when an allocation fails (under --mem-limit).
out_of_memory <- function(err) {
  tail <- tryCatch(utils::tail(readLines(err, warn = FALSE), 20), error = function(e) character())
  any(grepl("Fatal error: (allocation failure|out of memory)|Out_of_memory", tail))
}

# Runs in a child process: types [p] from its sources [src], and moves its
# signatures into the cache if tyr succeeded. Returns the outcome. The
# download is the parent's (cf. the scheduling): pak's runs share its cache of
# metadata, which two of them cannot update at once.
work <- function(p, src) {
  d <- pkgs[[p]]
  started <- Sys.time()
  out <- list(package = p, version = d$version, ref = d$ref)
  staging <- file.path(opt$cache, "staging", p)
  unlink(staging, recursive = TRUE)
  log <- file.path(opt$cache, "logs", p)
  report <- paste0(log, ".jsonl")
  tyr_args <- c(dep_options, typeshed_args(), "--typedecl-dir", staging, "--report", report, src)
  cmd <- c(opt$tyr, tyr_args)
  if (opt$mem_limit > 0)
    cmd <- c("prlimit", sprintf("--as=%.0f", opt$mem_limit * 1024^3), "--", cmd)
  if (!is.na(opt$package_timeout)) cmd <- c("timeout", opt$package_timeout, cmd)
  code <- system2(cmd[1], cmd[-1], stdout = paste0(log, ".out"), stderr = paste0(log, ".err"))
  written <- file.path(staging, "packages", p)
  st <- if (code == 0 && dir.exists(written)) {
    dest <- file.path(opt$cache, "packages", p)
    unlink(dest, recursive = TRUE)
    if (file.rename(written, dest)) "typed" else "failed"
  } else if (code == 124 && !is.na(opt$package_timeout)) "timeout"
  else if (out_of_memory(paste0(log, ".err"))) "memory" else "failed"
  unlink(staging, recursive = TRUE)
  # The counts of tyr's typedecl_dir record.
  rec <- if (file.exists(report)) grep('"name":"typedecl_dir"', readLines(report, warn = FALSE), value = TRUE) else character()
  num <- function(k) {
    m <- regmatches(rec, regexpr(sprintf('"%s":[0-9]+', k), rec))
    if (length(m)) as.integer(sub(".*:", "", m[1])) else NA_integer_
  }
  c(out, status = st, detail = if (st == "typed") "" else sprintf("exit code %d, see %s.err", code, log),
    written = num("count"), exports = num("n_exports"),
    elapsed = as.numeric(Sys.time() - started, units = "secs"))
}

# ===== Scheduling =====

# The memory of the machine, in GB (NA if unknown).
total_memory <- function() tryCatch({
  l <- grep("^MemTotal:", readLines("/proc/meminfo"), value = TRUE)
  as.numeric(gsub("[^0-9]", "", l)) / 1024^2
}, error = function(e) NA)

if (is.na(opt$jobs)) {
  cores <- parallel::detectCores()
  mem <- total_memory()
  opt$jobs <- max(1L, min(cores, if (is.na(mem)) cores else floor(mem / opt$mem_per_job)))
}
# A share of the memory for each run, so that a runaway one fails alone rather
# than make the system kill whichever process.
if (is.na(opt$mem_limit)) {
  mem <- total_memory()
  opt$mem_limit <- if (is.na(mem)) 0 else max(opt$mem_per_job, floor(mem / opt$jobs))
}
if (opt$mem_limit > 0 && !nzchar(Sys.which("prlimit"))) {
  say("prlimit not found: the runs of the dependencies have no memory limit")
  opt$mem_limit <- 0
}
todo <- names(status)[status == "pending"]
say(length(pkgs), " dependencies, ", sum(status == "cached"), " cached, ",
    length(todo), " to type, ", opt$jobs, " at a time",
    if (opt$mem_limit > 0) sprintf(", %g GB each at most", opt$mem_limit) else "")

outcomes <- list()
running <- list()   # pid (as a string) -> list(package, job)
done <- function(p) status[[p]] %in% c("cached", "typed", "failed", "timeout", "memory", "download failed")
while (any(status == "pending") || length(running)) {
  # The ready ones: every dependency done (typed or not).
  ready <- Filter(function(p) status[[p]] == "pending" &&
                    all(vapply(intersect(pkgs[[p]]$deps, names(pkgs)), done, TRUE)),
                  names(status))
  # A cycle (CRAN forbids them): its packages in any order.
  if (!length(ready) && !length(running)) {
    ready <- names(status)[status == "pending"][1]
    say("a dependency cycle through ", ready, ": typed without the rest of the cycle")
  }
  while (length(ready) && length(running) < opt$jobs) {
    p <- ready[1]; ready <- ready[-1]
    src <- tryCatch(fetch(p, pkgs[[p]]), error = function(e) e)
    if (inherits(src, "error")) {
      o <- list(package = p, version = pkgs[[p]]$version, ref = pkgs[[p]]$ref,
                status = "download failed", detail = one_line(src))
      outcomes[[p]] <- o; status[[p]] <- o$status
      say(p, ": download failed (", o$detail, ")")
      next
    }
    say("typing ", p, " ", pkgs[[p]]$version, " (", pkgs[[p]]$ref, ")")
    job <- parallel::mcparallel(work(p, src), name = p)
    running[[as.character(job$pid)]] <- list(package = p, job = job)
    status[[p]] <- "running"
  }
  res <- if (length(running))
    parallel::mccollect(lapply(running, `[[`, "job"), wait = FALSE, timeout = 1)
  for (k in names(res)) {
    # mccollect names a result after its job's name (the package) or pid.
    pid <- if (k %in% names(running)) k
      else names(running)[vapply(running, function(r) r$package == k, TRUE)][1]
    p <- running[[pid]]$package
    o <- res[[k]]
    if (inherits(o, "try-error") || is.null(o))
      o <- list(package = p, version = pkgs[[p]]$version, ref = pkgs[[p]]$ref,
                status = "failed", detail = paste("the R process failed:", gsub("\\s+", " ", as.character(o))))
    outcomes[[p]] <- o
    status[[p]] <- o$status
    say(p, ": ", o$status, if (nzchar(o$detail %||% "")) paste0(" (", o$detail, ")") else "")
    running[[pid]] <- NULL
  }
}

# ===== The package =====

code <- 0
if (!opt$deps_only) {
  say("typing ", target_name)
  code <- system2(opt$tyr, c(forwarded, typeshed_args(), pkg_dir))
}

# ===== Summary =====

line <- function(p) {
  o <- outcomes[[p]]
  d <- pkgs[[p]]
  if (is.null(o)) o <- list(status = status[[p]])
  sprintf("  %-20s %-12s %-16s %s%s", p, d$version, o$status,
          if (!is.null(o$written) && !is.na(o$written)) sprintf("%d signatures, %d exports, %.0f s  ", o$written, o$exports, o$elapsed) else "",
          if (!is.null(o$detail) && nzchar(o$detail)) o$detail else "")
}
message("\nDependencies of ", paste(names(given), collapse = ", "), " (cache: ", opt$cache, "):")
for (p in sort(names(pkgs))) message(line(p))
for (p in unknown) message(sprintf("  %-20s %-12s %s", p, "", "not found"))
quit(status = code)
