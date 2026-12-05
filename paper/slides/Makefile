# Makefile for climatekit conference slides
QUARTO      := RSTUDIO_PANDOC="/Applications/quarto/bin/tools" quarto
RSCRIPT     := Rscript

SLIDES_QMD  := slides.qmd
SLIDES_PDF  := slides.pdf
FIGURE_DIR  := figures
FIGURE_SCRIPT := make_slide_figures.R
FIGURES     := $(addprefix $(FIGURE_DIR)/,hero_figure.pdf fig_ehf.pdf fig_precip.pdf fig_spi.pdf qrcode_paper.png)

.PHONY: all figures clean open

all: $(SLIDES_PDF)

$(SLIDES_PDF): $(SLIDES_QMD) header.tex $(FIGURES)
	$(QUARTO) render $(SLIDES_QMD) --to beamer

figures: $(FIGURES)

$(FIGURES): $(FIGURE_SCRIPT) $(wildcard ../figures/*.pdf)
	$(RSCRIPT) $(FIGURE_SCRIPT)

open: $(SLIDES_PDF)
	open $(SLIDES_PDF)

clean:
	rm -f slides.tex slides.log slides.aux slides.nav slides.out \
	      slides.snm slides.toc slides.vrb slides.bbl slides.blg
