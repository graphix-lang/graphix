# The paper: `make` builds bounds.pdf, `make clean` removes what it wrote,
# `make cases GRAPHIX=path/to/graphix` runs the programs behind the rules.
# The semantics paper: `make semantics.pdf`, and `make sem-cases GRAPHIX=path/to/graphix`
# runs the programs behind its rules.
# The runtime paper: `make runtime.pdf`, `make rt-cases GRAPHIX=path/to/graphix`
# runs the programs behind its statements, and `make rt-counts` prints every count
# it states.
bounds.pdf: bounds.tex refs.bib $(wildcard sections/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error bounds.tex

semantics.pdf: semantics.tex semantics.bib $(wildcard semantics/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error semantics.tex

runtime.pdf: runtime.tex runtime.bib $(wildcard runtime/*.tex)
	latexmk -pdf -interaction=nonstopmode -halt-on-error runtime.tex

cases:
	python3 tools/cases.py $(GRAPHIX) data/rules.cases

select-oracle:
	python3 tools/select_oracle.py $(GRAPHIX)

sem-cases:
	python3 tools/sem_cases.py $(GRAPHIX) data/sem.cases

rt-cases:
	python3 tools/rt_cases.py $(GRAPHIX) data/rt.cases

rt-counts:
	python3 tools/rt_counts.py

publish: bounds.pdf semantics.pdf runtime.pdf
	mkdir -p ../docs/papers
	cp bounds.pdf semantics.pdf runtime.pdf ../docs/papers/

clean:
	latexmk -C bounds.tex
	latexmk -C semantics.tex
	latexmk -C runtime.tex

.PHONY: cases select-oracle sem-cases rt-cases rt-counts publish clean
