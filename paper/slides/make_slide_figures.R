# make_slide_figures.R (climatekit)
# Prepare slide-ready figures:
#  1. Copy the paper's Central Park figures (hero, EHF, precipitation, SPI)
#  2. Generate a QR code pointing to the paper PDF
#
# Usage:  Rscript make_slide_figures.R

suppressPackageStartupMessages({
  if (!requireNamespace("qrcode", quietly = TRUE)) {
    install.packages("qrcode", repos = "https://cloud.r-project.org")
  }
  library(qrcode)
})

fig_dir <- "figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

# ------------------------------------------------------------------
# 1. Copy the paper's real-data figures (all NOAA Central Park)
# ------------------------------------------------------------------
copies <- c(
  "fig6_central_park.pdf"     = "hero_figure.pdf",
  "fig4_ehf_central_park.pdf" = "fig_ehf.pdf",
  "fig2_precip.pdf"           = "fig_precip.pdf",
  "fig5_spi_central_park.pdf" = "fig_spi.pdf"
)
for (src_name in names(copies)) {
  src <- file.path("..", "figures", src_name)
  dst <- file.path(fig_dir, copies[[src_name]])
  if (!file.exists(src)) {
    stop("Source figure not found: ", src,
         ". Run the paper's make_figures.R first.")
  }
  file.copy(src, dst, overwrite = TRUE)
  cat("Copied", src, "to", dst, "\n")
}

# ------------------------------------------------------------------
# 2. QR code to the paper PDF on the publications page
# ------------------------------------------------------------------
paper_url <- "https://charlescoverdale.github.io/files/coverdale_climatekit_2026.pdf"

qr <- qr_code(paper_url, ecl = "M")
png(
  filename = file.path(fig_dir, "qrcode_paper.png"),
  width = 800, height = 800, res = 300, bg = "white"
)
par(mar = rep(0, 4))
plot(qr)
dev.off()

cat("QR code written to", file.path(fig_dir, "qrcode_paper.png"), "\n")
