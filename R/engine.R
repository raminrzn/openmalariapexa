# The OpenMalaria engine: the schema-49.0 Ubuntu 24.04 release binary
# (GPL-2.0-or-later) and the three shared libraries it needs that the
# executor lacks (GSL 2.7.1, GPL-3; Xerces-C 3.2.4, Apache-2.0), taken from
# the Ubuntu 24.04 packages. Each file is pinned by SHA-256: the release
# tarball against GitHub's asset digest, the packages against Launchpad's
# published records for noble (Release pocket).
#
# The executor refuses a second level of child processes (fork fails with
# EAGAIN; www-data is limited to 500 processes host-wide), so the packages
# are unpacked in R (ar archive, zstd tarball) rather than with dpkg-deb, and
# the engine runs as a single child process.

.om_engine_files <- list(
  release = list(
    file = "openMalaria-ubuntu-24.04.tar.gz",
    url = "https://github.com/OpenMalaria-Org/openmalaria/releases/download/schema-49.0/openMalaria-ubuntu-24.04.tar.gz",
    sha256 = "dad61523125fe4a5ae4584277b2a266a3c92d38e0cabf100219d133928e743ee"),
  libs = list(
    list(file = "libgsl27_2.7.1+dfsg-6ubuntu2_amd64.deb",
         path = "universe/g/gsl/",
         sha256 = "a633774cf0eb1e5cd9fa7671da18ce503ef4d31585d52e27c56de7effcdb321e"),
    list(file = "libgslcblas0_2.7.1+dfsg-6ubuntu2_amd64.deb",
         path = "universe/g/gsl/",
         sha256 = "34ba0c31dd59224734a8cfba704ac381a11bcdb2ba91ff09888e8eda173617d4"),
    list(file = "libxerces-c3.2t64_3.2.4+debian-1.2ubuntu2_amd64.deb",
         path = "universe/x/xerces-c/",
         sha256 = "ad067537a0589df229f4ed4122d781f3e869121cef38062e3b271f4b7dd8a7b4")))

.om_engine_info <- list(
  version = "schema-49.0",
  commit = "2d76fffad2432f35229f03e4cb6aee3bdc705ef6",
  source = "https://github.com/OpenMalaria-Org/openmalaria",
  licence = "GPL-2.0-or-later")

.om_sha256 <- function(path) digest::digest(file = path, algo = "sha256")

.om_download <- function(urls, dest, sha256) {
  old <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old))
  notes <- character(0)
  for (u in urls) {
    unlink(dest)
    msg <- tryCatch({
      withCallingHandlers(utils::download.file(u, dest, mode = "wb", quiet = TRUE, method = "libcurl"),
                          warning = function(w) {
                            notes <<- c(notes, paste0(u, ": ", conditionMessage(w)))
                            invokeRestart("muffleWarning")
                          })
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(msg)) {
      notes <- c(notes, paste0(u, ": ", msg))
    } else if (!file.exists(dest)) {
      notes <- c(notes, paste0(u, ": no file written"))
    } else {
      got <- .om_sha256(dest)
      if (identical(got, sha256)) return(invisible(dest))
      notes <- c(notes, paste0(u, ": ", file.size(dest), " bytes, SHA-256 ", got))
    }
  }
  stop("Could not download ", basename(dest), " with the expected SHA-256 (",
       paste(notes, collapse = "; "), ").", call. = FALSE)
}

# Uses the copy fetched at install time (inst/engine, see ./configure) when
# it is present and matches the SHA-256; otherwise downloads.
.om_fetch <- function(file, urls, dest, sha256) {
  local <- system.file("engine", file, package = "openmalariapexa")
  if (nzchar(local) && identical(.om_sha256(local), sha256)) {
    file.copy(local, dest, overwrite = TRUE)
    return("installed copy")
  }
  .om_download(urls, dest, sha256)
  "downloaded"
}

# Returns the raw bytes of the data.tar.* member of a .deb (an ar archive).
.om_deb_data <- function(deb) {
  con <- file(deb, "rb")
  on.exit(close(con))
  if (!identical(readChar(con, 8, useBytes = TRUE), "!<arch>\n")) stop("not an ar archive: ", deb)
  repeat {
    h <- readBin(con, "raw", 60)
    if (length(h) < 60) stop("no data.tar member in ", deb)
    name <- sub("/$", "", trimws(rawToChar(h[1:16])))
    size <- as.numeric(trimws(rawToChar(h[49:58])))
    body <- readBin(con, "raw", size)
    if (size %% 2 == 1) readBin(con, "raw", 1)
    if (startsWith(name, "data.tar")) return(list(name = name, body = body))
  }
}

.om_unpack_deb <- function(deb, exdir) {
  m <- .om_deb_data(deb)
  tarf <- tempfile(fileext = ".tar")
  on.exit(unlink(tarf))
  if (grepl("\\.zst$", m$name)) {
    writeBin(memDecompress(m$body, "zstd"), tarf)
  } else if (grepl("\\.xz$", m$name)) {
    writeBin(memDecompress(m$body, "xz"), tarf)
  } else if (grepl("\\.gz$", m$name)) {
    writeBin(memDecompress(m$body, "gzip"), tarf)
  } else {
    writeBin(m$body, tarf)
  }
  utils::untar(tarf, exdir = exdir, tar = "internal")
}

.om_cache_dir <- function() {
  getOption("openmalariapexa.cache", file.path("/tmp", "openmalariapexa", .om_engine_info$version))
}

#' Install or locate the OpenMalaria engine
#'
#' Unpacks the pinned OpenMalaria schema-49.0 Linux x86-64 release and the
#' GSL and Xerces-C libraries from the Ubuntu 24.04 packages into a cache
#' folder (by default `/tmp/openmalariapexa/schema-49.0`). The files are
#' fetched when the package is installed (`./configure`), or downloaded here
#' if that failed; each is checked against its SHA-256. Later calls reuse the
#' cache.
#'
#' @param dir Cache folder.
#' @return A list with the paths of the binary, its folder (resource files and
#'   schema) and the library folder.
#' @export
openmalaria_engine <- function(dir = .om_cache_dir()) {
  if (!identical(Sys.info()[["sysname"]], "Linux") || !grepl("x86_64|amd64", R.version$arch))
    stop("The OpenMalaria engine used here is the Linux x86-64 build; this is ",
         Sys.info()[["sysname"]], " ", R.version$arch, ".", call. = FALSE)
  ready <- file.path(dir, "READY")
  paths <- function(d) {
    bindir <- file.path(d, "openMalaria-ubuntu-24.04")
    list(bin = file.path(bindir, "openMalaria"), bindir = bindir,
         libdir = file.path(d, "libroot", "usr", "lib", "x86_64-linux-gnu"))
  }
  if (file.exists(ready) && identical(readLines(ready, warn = FALSE)[1], .om_engine_files$release$sha256))
    return(paths(dir))
  # Build in a private folder, then move it into place, so concurrent calls
  # never see a half-installed engine.
  dir.create(dirname(dir), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(paste0(basename(dir), ".tmp-"), tmpdir = dirname(dir))
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  rel <- .om_engine_files$release
  tgz <- file.path(tmp, rel$file)
  .om_fetch(rel$file, rel$url, tgz, rel$sha256)
  utils::untar(tgz, exdir = tmp, tar = "internal")
  unlink(tgz)
  for (lib in .om_engine_files$libs) {
    deb <- file.path(tmp, lib$file)
    .om_fetch(lib$file, c(paste0("https://launchpad.net/ubuntu/+archive/primary/+files/", lib$file),
                          paste0("http://archive.ubuntu.com/ubuntu/pool/", lib$path, lib$file)),
              deb, lib$sha256)
    .om_unpack_deb(deb, file.path(tmp, "libroot"))
    unlink(deb)
  }
  p <- paths(tmp)
  if (!file.exists(p$bin)) stop("The release does not contain the openMalaria binary.", call. = FALSE)
  Sys.chmod(p$bin, "755")
  writeLines(c(rel$sha256, format(Sys.time(), tz = "UTC", usetz = TRUE)), file.path(tmp, "READY"))
  is_ready <- function() file.exists(ready) &&
    identical(readLines(ready, warn = FALSE)[1], rel$sha256)
  if (is_ready()) return(paths(dir))   # another call finished first
  if (file.exists(dir)) unlink(dir, recursive = TRUE)
  if (!file.rename(tmp, dir) && !is_ready())
    stop("Could not install the engine in ", dir, call. = FALSE)
  paths(dir)
}

# Runs the engine once in `wd` as a single child process. Output goes to
# run.log in `wd`. A failed fork (the process limit) is retried, since in
# that case the engine never started.
.om_exec <- function(engine, wd, args, timeout) {
  sc <- file.path(wd, "run.sh")
  log <- file.path(wd, "run.log")
  writeLines(c(paste("cd", shQuote(wd)),
               paste0("export LD_LIBRARY_PATH=", shQuote(engine$libdir)),
               paste("exec", shQuote(engine$bin), paste(shQuote(args), collapse = " "),
                     ">", shQuote(log), "2>&1")), sc)
  notes <- character(0)
  for (attempt in 1:5) {
    unlink(log)
    st <- tryCatch(withCallingHandlers(system(paste("sh", shQuote(sc)), timeout = timeout),
                                       warning = function(w) {
                                         notes <<- c(notes, conditionMessage(w))
                                         invokeRestart("muffleWarning")
                                       }),
                   error = function(e) { notes <<- c(notes, conditionMessage(e)); -1L })
    started <- file.exists(log)
    if (started || attempt == 5) break
    Sys.sleep(2^attempt)
  }
  why <- NULL
  if (!started) {
    # popen() reports the operating system's reason (strerror) when it fails.
    why <- tryCatch({ system("true", intern = TRUE); "a later test command did start" },
                    error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w))
    lim <- tryCatch(grep("Max processes", readLines("/proc/self/limits", warn = FALSE), value = TRUE),
                    error = function(e) character(0))
    why <- paste(c(unique(notes), why, gsub("\\s+", " ", lim)), collapse = "; ")
  }
  list(status = as.integer(st), started = started, why = why,
       log = if (file.exists(log)) readLines(log, warn = FALSE) else character(0))
}
