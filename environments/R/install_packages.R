# Install every R package used by the R scripts in this repository.
#
# Target: R 3.6.1 (the version the sleep features were computed with).
# CRAN packages come from a dated Posit Package Manager snapshot so that
# versions are frozen (e.g. ggplot2 3.3.6, purrr 0.3.5, cpp11 0.4.3,
# tzdb 0.3.0, rjson 0.2.21). GitHub packages are pinned to exact commits.
#
# Usage (outside Docker):  Rscript environments/R/install_packages.R

CRAN_SNAPSHOT <- Sys.getenv(
  "CRAN_SNAPSHOT",
  "https://packagemanager.posit.co/cran/__linux__/focal/2022-10-14"
)
options(
  repos = c(CRAN = CRAN_SNAPSHOT),
  Ncpus = max(1L, parallel::detectCores() - 1L),
  # Lets Posit Package Manager serve pre-compiled Linux binaries
  HTTPUserAgent = sprintf(
    "R/%s R (%s)", getRversion(),
    paste(getRversion(), R.version$platform, R.version$arch, R.version$os)
  )
)

cran_packages <- c(
  # rethomics dependencies + analysis
  "data.table", "readr", "RSQLite", "magrittr", "memoise", "zoo", "purrr",
  "rlang", "rjson", "tzdb", "digest", "stringr", "scales", "labeling", "cli",
  # plotting
  "ggplot2", "patchwork", "ggprism", "colorspace", "svglite",
  # Figure 2: hierarchical clustering and PCA
  "pheatmap", "writexl", "corrplot", "plyr",
  # misc
  "dplyr", "remotes"
)
install.packages(setdiff(cran_packages, "rjson"))

# rjson >= 0.2.21 requires R >= 4.0; 0.2.20 is the last release supporting R 3.6
remotes::install_version("rjson", version = "0.2.20", upgrade = "never")

# GitHub packages, pinned to exact commits. They are cloned with git and
# installed from the local copy (no GitHub API calls -> no rate limits).
# Order matters: behavr must be installed before scopr/sleepr/ggetho.
github_packages <- list(
  c("shaliulab/behavr", "0d33beefab00c4a79f5d67823e199f3743bbc156"), # branch deployment
  c("shaliulab/scopr",  "5a28ced71f6f49258e60b596d59c236f9cbe12c2"), # branch pd_paper
  c("shaliulab/sleepr", "3ae40e4180041fa0ed898f615567dfe57b0caea2"), # branch deployment
  c("rethomics/ggetho", "16dcbf579df016279065d28c37dff27812e6a430"), # v0.3.7
  c("vqv/ggbiplot",     "f7ea76da44ee68cc0ab68c35202e1dab06aaa027")
)
for (pkg in github_packages) {
  repo <- pkg[1]; sha <- pkg[2]
  dir <- file.path(tempdir(), basename(repo))
  status <- system2("git", c("clone", "--quiet", paste0("https://github.com/", repo, ".git"), dir))
  if (status != 0) stop("git clone failed for ", repo)
  status <- system2("git", c("-C", dir, "checkout", "--quiet", sha))
  if (status != 0) stop("git checkout ", sha, " failed for ", repo)
  remotes::install_deps(dir, dependencies = NA, upgrade = "never")
  install.packages(dir, repos = NULL, type = "source")
}

# Fail loudly if anything is missing
needed <- c(cran_packages, "behavr", "scopr", "sleepr", "ggetho", "ggbiplot")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) stop("Failed to install: ", paste(missing, collapse = ", "))

ip <- installed.packages()[needed, "Version"]
print(ip)
