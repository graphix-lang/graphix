# The paper: `make` builds bounds.pdf, `make clean` removes what it wrote.
bounds.pdf: bounds.tex refs.bib $(wildcard sections/*.tex) $(wildcard figures/*)
	latexmk -pdf -interaction=nonstopmode -halt-on-error bounds.tex

clean:
	latexmk -C bounds.tex
