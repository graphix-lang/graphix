# The paper: `make` builds bounds.pdf, `make clean` removes what it wrote,
# `make cases GRAPHIX=path/to/graphix` runs the programs behind the rules.
bounds.pdf: bounds.tex refs.bib $(wildcard sections/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error bounds.tex

cases:
	python3 tools/cases.py $(GRAPHIX) data/rules.cases

clean:
	latexmk -C bounds.tex

.PHONY: cases clean
