# Re-knits the precomputed vignette: vignettes/boudewyn-family.Rmd.orig -> vignettes/boudewyn-family.Rmd,
# with its figures in vignettes/figures/ (bf-*.png; the diagram onset-three-stages.svg is drawn by
# hand and kept). The knitted .Rmd holds results only, so R CMD build and check run offline.
#
# Run from the package root, with network access:
#   Rscript data-raw/knit-vignette.R
#
# Needs knitr, ggplot2, patchwork and the package's own dependencies. tableMerch is downloaded from
# Google Drive, which may need googledrive credentials (googledrive::drive_auth()).
#
# Steps:
# 1. load this package from source with pkgload::load_all(), so the vignette uses this version
#    (if pkgload is not available, it is installed into a throwaway library in tempdir(): a
#    departure from the rule of no ad hoc installs, limited to the package under development and
#    deleted with the session);
# 2. download every table set into tempdir() with merchVolumeTables(), retrying, since
#    nfi.nfis.org is sometimes unreachable (files already downloaded are reused on a retry);
# 3. compute the summaries over all keys (data-raw/familySummary.R; about 15-20 minutes);
# 4. knit, passing `tb`, `cov` and `bc` to the vignette source.

pkgRoot <- normalizePath(".")
if (!file.exists(file.path(pkgRoot, "vignettes", "boudewyn-family.Rmd.orig")))
  stop("Run this script from the root of the biomassVolumeConversion package.")

# Download into tempdir(), never into a shared input folder: no shared input lookup, and
# prepInputs()' scratch folder inside this session's tempdir() too (a site profile may point
# reproducible.tempPath at a shared folder).
options(reproducible.inputPaths = NULL,
        reproducible.tempPath = file.path(tempdir(), "reproducibleTemp"))

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(pkgRoot, export_all = FALSE, helpers = FALSE, quiet = TRUE)
  message("biomassVolumeConversion loaded from source (pkgload) at ", pkgRoot)
} else {
  tmpLib <- file.path(tempdir(), "lib")
  dir.create(tmpLib, showWarnings = FALSE)
  utils::install.packages(pkgRoot, repos = NULL, type = "source", lib = tmpLib, quiet = TRUE)
  .libPaths(c(tmpLib, .libPaths()))
  library(biomassVolumeConversion)
  message("biomassVolumeConversion installed into ", tmpLib)
}

tb <- NULL
for (attempt in 1:30) {
  tb <- tryCatch(merchVolumeTables(dir = tempdir()), error = function(e) {
    message("Attempt ", attempt, ": ", conditionMessage(e))
    NULL
  })
  if (!is.null(tb)) break
  Sys.sleep(60)
}
if (is.null(tb)) stop("Could not download the parameter tables after 30 attempts.")
print(tb$versions)

source(file.path(pkgRoot, "data-raw", "familySummary.R"))
t0 <- Sys.time()
cov <- familyCoverage(tb)
bc <- familyBCSummary(tb)
message("Summaries computed in ", format(round(Sys.time() - t0, 1)))
print(cov$overall)

owd <- setwd(file.path(pkgRoot, "vignettes"))
unlink(Sys.glob("figures/bf-*"))
env <- new.env()
assign("tb", tb, envir = env)
assign("cov", cov, envir = env)
assign("bc", bc, envir = env)
knitr::knit("boudewyn-family.Rmd.orig", "boudewyn-family.Rmd", envir = env, quiet = TRUE)
setwd(owd)
message("Knitted vignettes/boudewyn-family.Rmd")
