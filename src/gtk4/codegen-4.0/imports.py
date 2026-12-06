#!/usr/bin/env python3
# Nsp
# Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
#
# imports.py mod known-types.defs ... : prints the import lines of
# mod.override (types of other modules used by mod-funcs.defs,
# mod-gen.override and mod-types.defs), e.g.
#   python3 imports.py gtksource gtk-types.defs gdk-types.defs ...
# The import section of an override cannot contain comments.
# glib types live in nsp/ (not nsp/gtk/): do not give glib-types.defs.

import re, sys

mod=sys.argv[1]
text=open(mod+'-funcs.defs').read()+open(mod+'-gen.override').read()+open(mod+'-types.defs').read()
own=set(re.findall(r'\(define-(?:object|boxed|interface) (\w+)',open(mod+'-types.defs').read()))
out=[]
for k in sys.argv[2:]:
    s=open(k).read()
    m=k.split('-')[0]
    for kind,name in re.findall(r'\(define-(object|boxed|interface) (\w+)',s):
        if name in own: continue
        if re.search(r'(nsp_type_%s\b|"(const-)?%s(\*|"))' % (name.lower(),name),text):
            out.append('import %s.%s as %s'%(m,name,name))
print('\n'.join(sorted(set(out))))
