# Run by ./configure at install time on Linux x86-64: downloads the pinned
# OpenMalaria release and the three Ubuntu packages into inst/engine/ so the
# installed package carries them, and a run never needs the network. Each
# file is checked against its SHA-256. If a download fails, the package
# still installs and openmalaria_engine() downloads at run time instead.
files <- list(
  c("openMalaria-ubuntu-24.04.tar.gz",
    "https://github.com/OpenMalaria-Org/openmalaria/releases/download/schema-49.0/openMalaria-ubuntu-24.04.tar.gz",
    "dad61523125fe4a5ae4584277b2a266a3c92d38e0cabf100219d133928e743ee"),
  c("libgsl27_2.7.1+dfsg-6ubuntu2_amd64.deb",
    "https://launchpad.net/ubuntu/+archive/primary/+files/libgsl27_2.7.1+dfsg-6ubuntu2_amd64.deb",
    "a633774cf0eb1e5cd9fa7671da18ce503ef4d31585d52e27c56de7effcdb321e"),
  c("libgslcblas0_2.7.1+dfsg-6ubuntu2_amd64.deb",
    "https://launchpad.net/ubuntu/+archive/primary/+files/libgslcblas0_2.7.1+dfsg-6ubuntu2_amd64.deb",
    "34ba0c31dd59224734a8cfba704ac381a11bcdb2ba91ff09888e8eda173617d4"),
  c("libxerces-c3.2t64_3.2.4+debian-1.2ubuntu2_amd64.deb",
    "https://launchpad.net/ubuntu/+archive/primary/+files/libxerces-c3.2t64_3.2.4+debian-1.2ubuntu2_amd64.deb",
    "ad067537a0589df229f4ed4122d781f3e869121cef38062e3b271f4b7dd8a7b4"))
dir.create("inst/engine", recursive = TRUE, showWarnings = FALSE)
options(timeout = 600)
sha <- function(f) if (requireNamespace("digest", quietly = TRUE)) digest::digest(file = f, algo = "sha256") else
  if (exists("sha256sum", asNamespace("tools"))) unname(tools::sha256sum(f)) else NA
ok <- TRUE
for (x in files) {
  dest <- file.path("inst/engine", x[1])
  r <- tryCatch({ utils::download.file(x[2], dest, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE)
  if (!r || !identical(sha(dest), x[3])) { unlink(dest); ok <- FALSE; message("openmalariapexa: could not fetch ", x[1]) }
}
if (ok) message("openmalariapexa: OpenMalaria engine files fetched and verified")
