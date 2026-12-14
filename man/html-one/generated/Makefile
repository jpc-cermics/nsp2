SHELL=/bin/sh

MANPAGE=model/model.tex
MAKE4HT=make4ht -f html5-common_domfilters -j manual
M4H_OPTS='manual,3,section+,next,notoc*,pic-align,mathml' ' -cunihtf -utf8' '' '-shell-escape \\def\\manname{$(MANPAGE)}'

all:: manual  

manual::
	@$(MAKE4HT) ../manual $(M4H_OPTS)
	@cat ../../html/manual.css >> manual.css

distclean:: clean
	@$(RM) manualch*.html manualli*.html manualse*.html manual.html manual.css

clean	::
	@$(RM) idxmake.dvi
	@$(RM) idxmake.log
	@$(RM) manual.4ct manual.4dx manual.4ix manual.4tc
	@$(RM) manual.aux manual.dvi
	@$(RM) manual.idv manual.idx manual.ilg manual.ind
	@$(RM) manual.lg manual.log manual.pyg manual.tmp
	@$(RM) manual.xref*
	@$(RM) *.aux
	@$(RM) manual*.png
	@$(RM) -fr _mintednsp-manual
