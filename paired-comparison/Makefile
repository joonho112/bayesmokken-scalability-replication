#==============================================================================
# Makefile --- Paper A, v7 (amsart preprint builds)
#
#   make            main.pdf + supplement.pdf (cross-referenced pair) + combined.pdf
#   make pair       main.pdf + supplement.pdf only
#   make combined   combined.pdf only
#   make figures    regenerate figures from data/ (R)
#   make tables     regenerate table floats from data/ (Python)
#   make check      ledger + manuscript number audit + preflight
#   make source     submission/ source bundles
#   make clean      remove build artifacts, keep PDFs
#==============================================================================

TEXBIN  := /Library/TeX/texbin
export PATH := $(TEXBIN):$(PATH)

LATEXMK := latexmk -pdf -interaction=nonstopmode -halt-on-error
PYTHON  ?= python3
RSCRIPT ?= Rscript

SOURCES := main.sty references.bib \
           $(wildcard frontmatter/*.tex) $(wildcard sections/*.tex) \
           $(wildcard appendices/*.tex) $(wildcard floats/*.tex) \
           $(wildcard figures/*.pdf) $(wildcard figures/historical/*.pdf)

.PHONY: all pair combined figures tables check source clean distclean

all: pair combined

# The pair exchanges labels through filtered .aux files; the final passes are
# forced (-g) because latexmk does not track the companion aux as a dependency.
pair: main.tex supplement.tex $(SOURCES)
	$(LATEXMK) supplement.tex
	$(PYTHON) -I tools/filter_aux.py supplement
	$(LATEXMK) -g main.tex
	$(PYTHON) -I tools/filter_aux.py main
	$(LATEXMK) -g supplement.tex
	$(PYTHON) -I tools/filter_aux.py supplement
	$(LATEXMK) main.tex
	$(PYTHON) -I tools/filter_aux.py main
	$(LATEXMK) supplement.tex

combined: combined.tex $(SOURCES)
	$(LATEXMK) combined.tex

figures:
	$(PYTHON) -I tools/build_key_numbers.py
	$(RSCRIPT) tools/02_fig2_design.R
	$(RSCRIPT) tools/03_fig3_coverage.R
	$(RSCRIPT) tools/04_fig4_cells.R
	$(RSCRIPT) tools/05_fig5_stress.R
	$(RSCRIPT) tools/06_fig6_srs.R
	$(RSCRIPT) tools/07_supp_figures.R
	$(RSCRIPT) tools/08_historical_cells.R

tables:
	$(PYTHON) -I tools/build_tables.py

check:
	$(PYTHON) -I tools/verify_numbers.py
	$(PYTHON) -I tools/preflight.py

source: check
	$(PYTHON) -I tools/bundle_source.py

clean:
	latexmk -c main.tex supplement.tex combined.tex 2>/dev/null || true
	rm -f *.run.xml *.ptc *.bbl-SAVE-ERROR *.bcf-SAVE-ERROR *-xr.aux

distclean: clean
	rm -f main.pdf supplement.pdf combined.pdf
