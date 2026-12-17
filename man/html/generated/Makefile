SHELL=/bin/bash

# voir http://john.regehr.org/latex/
# unicode.4hf is a copy of 
# /usr/share/texmf/tex4ht/ht-fonts/mozilla/charset/unicode.4hf
# with a few changes at the end to allow copy/paste to nsp 
# 

# I have changed 'manual,xhtml,...' to 'manual,html,...'
# Some closing tags are missing in the generated code
# and it blocks the display when using xhtml while html is more permissive.
# July 2022

# Since December 2026: make4ht + MathML (instead of htlatex + png images
# for formulas). -j manual is needed because of the '../manual' path.
# (-s of make4ht breaks the positional arguments: -shell-escape is passed as latex option)
# html5-common_domfilters: the DOM filters (mathmlfixes, fixinlines...) overflow the
# lua stack (copy_node) on this manual because the html is not valid xml.
MAKE4HT=make4ht -f html5-common_domfilters -j manual
# showinput.tex writes '>>> input: file.tex' in the latex log for each .tex file
# read (\\ because the command goes through sh).
M4H_OPTS='manual,3,section+,next,notoc*,pic-align,mathml' ' -cunihtf -utf8' '' '-shell-escape \\input showinput.tex'

# make4ht generates its own manual.css (dark mode, pre.fancyvrb...): our
# ../manual.css (grey boxes for examples, nsp colors) is appended to it.
# The '-' lets the css be appended even if make4ht returns an error status.

# ../mathml_fix.py wraps the bare text of the MathML in <mi>/<mn>/<mo> (needed by
# WebKit, i.e. the nsp help window, because the mathmlfixes DOM filter is disabled).

# make4ht hides the latex output: 'make manual' follows manual.log to
# display the input files; tail stops when the recipe shell exits.

all:: manual-silent index-silent manual2-silent  manualindex

manual-silent manual2-silent:
	@echo -n "running make4ht..."
	-@$(MAKE4HT) -a warning ../manual $(M4H_OPTS) >& /dev/null
	@cat ../manual.css >> manual.css
	@../mathml_fix.py manual*.html
	@echo "done"

index-silent: 
	@echo -n "make index..."
	@tex '\def\filename{{manual}{idx}{4dx}{ind}} \input  idxmake.4ht' >& /dev/null
	@makeindex -o manual.ind manual.4dx >& /dev/null
	@echo "done"

manual:
	@rm -f manual.log; touch manual.log
	@tail -n +1 --pid=$$$$ -F manual.log 2>/dev/null | grep --line-buffered '>>> input' & \
		$(MAKE4HT) ../manual $(M4H_OPTS)
	@cat ../manual.css >> manual.css
	@../mathml_fix.py manual*.html

index:
	@echo "make index"
	@tex '\def\filename{{manual}{idx}{4dx}{ind}} \input  idxmake.4ht' 
	@makeindex -o manual.ind manual.4dx >& /dev/null

# a link for the index.

manualindex:
	@echo "link for index"	
	@$(RM)  manualindex.html
	@ln -f -s `grep  -l '<title>Index</title>' *.html` manualindex.html


distclean:: clean
	@$(RM) manualch*.html manualli*.html manualse*.html manual.html manual.css manualindex.html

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

