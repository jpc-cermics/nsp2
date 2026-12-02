# MINTED_VERBOSE=1 make : affiche les commandes lancées par mintednsp
# showinput.tex affiche le nom de chaque fichier .tex lu
MINTED_PRE=$(if $(MINTED_VERBOSE),\def\mintednspverbose{},)
LATEXARGS=-file-line-error -jobname=manual -shell-escape '$(MINTED_PRE)\input showinput.tex \input manual'


all: 
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -interaction=batchmode $(LATEXARGS)
	makeindex -s index.isty manual.idx
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -interaction=batchmode $(LATEXARGS)

all-debug:
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex $(LATEXARGS)
	makeindex -s index.isty manual.idx
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex $(LATEXARGS)

distclean::
	@$(RM) manual.aux  manual.dvi manual.ps manual.pdf 
	@$(RM) manual.ilg manual.out manual.ind
	@$(RM) manual.idx  manual.log manual.toc *.aux
	@$(RM) -fr _mintednsp-manual auto null.log TAGS

clean::

