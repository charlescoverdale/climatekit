# Pre-render the pkgdown-only showcase articles, which fetch NOAA data.
#
# Run from the package root, with the development version of climatekit
# installed:
#   Rscript vignettes/articles/precompute.R
#
# Each .Rmd.orig is knitted into the .Rmd that pkgdown renders, from its own
# folder so the figures land in vignettes/articles/figures/. The whole folder
# is .Rbuildignored, so none of this reaches CRAN. Needs readnoaa, ggplot2,
# ragg, htmltools and the Lato font.

library(knitr)

orig_files <- list.files("vignettes/articles", pattern = "\\.Rmd\\.orig$",
                         full.names = TRUE)

for (orig in orig_files) {
  message("Rendering ", orig)
  withr::with_dir(dirname(orig), {
    dir.create("figures", showWarnings = FALSE)
    knit(basename(orig), output = sub("\\.orig$", "", basename(orig)))
  })
}

message("Done. Commit the .Rmd files and the figures/ directory.")
