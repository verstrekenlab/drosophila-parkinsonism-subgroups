# Install the packages of the R environment that are not on conda-forge, into the
# active R library: the rethomics packages used by extract-sleep-features and
# sleep-trace-plot (GitHub, pinned commits) and ggbiplot (CRAN, pinned version).
#   mamba run -n pd-subgroups-r Rscript envs/r-github.R
#
# scopr and sleepr: deployment branch with the edits used for the published sleep features
# (scopr: R/read-single-roi.R `time_system` argument, which main.R relies on because it passes
# reference_hour = NA; sleepr: R/velocity_detector.R).
# Installed with remotes::install_git so that packageDescription(pkg)$RemoteSha records the commit.
pkgs <- list(
  c("shaliulab/behavr", "0272386cd83535278d7d15c735853c2f88dae7c0"), # pd_paper / deployment
  c("shaliulab/scopr",  "583204b263a3a02f680e64cd529c89433671ea9b"), # deployment
  c("shaliulab/sleepr", "d9ca4628b05bd01fe644ae69950e7943557e7714"), # deployment
  c("shaliulab/ggetho", "cde1edb9617f7f2773bf6447f7f83f7f9d952f19")  # deployment (as in R42)
)
for (p in pkgs) {
  pkg <- basename(p[1])
  if (requireNamespace(pkg, quietly = TRUE) && Sys.getenv("FORCE") == "") {
    message(pkg, " already installed"); next
  }
  # plain git clone (no GitHub API, so no rate limit or token needed); dependencies come
  # from conda (envs/r.yml), so do not let remotes install or upgrade them
  remotes::install_git(paste0("https://github.com/", p[1], ".git"), ref = p[2], git = "external",
                       dependencies = FALSE, upgrade = "never", force = TRUE)
}
# ggbiplot is not on conda-forge; 0.6.2 is the version in the reference R environment
if (!requireNamespace("ggbiplot", quietly = TRUE)) {
  remotes::install_version("ggbiplot", version = "0.6.2", repos = "https://cloud.r-project.org", upgrade = "never")
}
needed <- c("behavr", "scopr", "sleepr", "ggetho", "ggbiplot")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) stop("Failed to install: ", paste(missing, collapse = ", "))
for (p in pkgs) {
  sha <- packageDescription(basename(p[1]))$RemoteSha
  if (!identical(sha, p[2])) stop(basename(p[1]), ": installed commit ", sha, ", expected ", p[2])
}
print(installed.packages()[needed, "Version"])
