# Install the packages of the R environment that are not on conda-forge, into the
# active R library: the rethomics packages used by extract-sleep-features and
# sleep-trace-plot (GitHub, pinned commits) and ggbiplot (CRAN, pinned version).
#   mamba run -n pd-subgroups-r Rscript envs/r-github.R
#
# TODO(owner): the R environment in which the published sleep features were computed
# was built from local working copies of scopr and sleepr with edits that are not yet on
# GitHub (scopr: R/read-single-roi.R `time_system` argument, which main.R relies on
# because it passes reference_hour = NA; sleepr: R/velocity_detector.R). The scopr and
# sleepr commits below are PLACEHOLDERS (last pushed commit of the deployment branch):
# replace them with the commits that contain those edits once they are pushed.
pkgs <- list(
  c("shaliulab/behavr", "0272386cd83535278d7d15c735853c2f88dae7c0"), # pd_paper / deployment
  c("shaliulab/scopr",  "43f432ebb7d6889780fe10b32921bcce07502927"), # TODO(owner) placeholder, see above
  c("shaliulab/sleepr", "3ae40e4180041fa0ed898f615567dfe57b0caea2"), # TODO(owner) placeholder, see above
  c("shaliulab/ggetho", "cde1edb9617f7f2773bf6447f7f83f7f9d952f19")  # deployment (as in R42)
)
for (p in pkgs) {
  pkg <- basename(p[1])
  if (requireNamespace(pkg, quietly = TRUE) && Sys.getenv("FORCE") == "") {
    message(pkg, " already installed"); next
  }
  dir <- file.path(tempdir(), pkg)
  unlink(dir, recursive = TRUE)
  if (system2("git", c("clone", "--quiet", paste0("https://github.com/", p[1], ".git"), dir)) != 0) stop("git clone failed: ", p[1])
  if (system2("git", c("-C", dir, "checkout", "--quiet", p[2])) != 0) stop("git checkout failed: ", p[1], "@", p[2])
  # dependencies come from conda (envs/r.yml); do not let remotes upgrade them
  install.packages(dir, repos = NULL, type = "source")
}
# ggbiplot is not on conda-forge; 0.6.2 is the version in the reference R environment
if (!requireNamespace("ggbiplot", quietly = TRUE)) {
  remotes::install_version("ggbiplot", version = "0.6.2", repos = "https://cloud.r-project.org", upgrade = "never")
}
needed <- c("behavr", "scopr", "sleepr", "ggetho", "ggbiplot")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) stop("Failed to install: ", paste(missing, collapse = ", "))
print(installed.packages()[needed, "Version"])
