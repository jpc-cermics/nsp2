
all: 
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -interaction=batchmode -shell-escape manual
	makeindex -s index.isty manual.idx
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -interaction=batchmode -shell-escape manual

all-debug:
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -shell-escape manual
	makeindex -s index.isty manual.idx
	export TEXINPUTS=::`pwd`/../src// ; \
	pdflatex -shell-escape manual

distclean::
	@$(RM) manual.aux  manual.dvi manual.ps manual.pdf 
	@$(RM) manual.ilg manual.out manual.ind
	@$(RM) manual.idx  manual.log manual.toc *.aux
	@$(RM) -fr _mintednsp-manual auto null.log TAGS

clean::

