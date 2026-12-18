# The paper: `make` builds bounds.pdf, `make clean` removes what it wrote,
# `make cases GRAPHIX=path/to/graphix` runs the programs behind the rules.
# The semantics paper: `make semantics.pdf`, and `make sem-cases GRAPHIX=path/to/graphix`
# runs the programs behind its rules.
bounds.pdf: bounds.tex refs.bib $(wildcard sections/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error bounds.tex

semantics.pdf: semantics.tex semantics.bib $(wildcard semantics/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error semantics.tex

cases:
	python3 tools/cases.py $(GRAPHIX) data/rules.cases

sem-cases:
	python3 tools/sem_cases.py $(GRAPHIX) data/sem.cases

clean:
	latexmk -C bounds.tex
	latexmk -C semantics.tex

.PHONY: cases sem-cases clean
