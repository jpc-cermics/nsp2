#!/usr/bin/env python3
"""Post-traitement du MathML produit par make4ht.

Le filtre DOM mathmlfixes de make4ht est désactivé (voir Makefile) : le
MathML contient alors du texte nu (<math>m × n</math>, <mrow>∑</mrow>...)
au lieu de <mi>, <mn>, <mo>. Firefox/Chrome l'affichent quand même mais
WebKit (widget d'aide de nsp) non, conformément à MathML Core.
On enveloppe ici chaque texte nu : lettres -> <mi>, nombres -> <mn>,
le reste -> <mo>. Le script est idempotent.

usage : mathml_fix.py fichier.html ...
"""
import os, re, sys

TOKENS = {'mi', 'mo', 'mn', 'mtext', 'ms', 'annotation', 'annotation-xml'}
MATH = re.compile(r'<math\b.*?</math\s*>', re.S | re.I)
PIECES = re.compile(r'(<!--.*?-->|<[^>]*>)', re.S)
TAG = re.compile(r'<(/?)([A-Za-z][\w:-]*)')
UNIT = re.compile(r'&#?\w+;|[^\W\d_]+|\d+(?:\.\d+)?|\S', re.U)

def wrap(text):
    out = []
    pos = 0
    for m in UNIT.finditer(text):
        out.append(text[pos:m.start()])      # espaces : conservés
        pos = m.end()
        u = m.group(0)
        if u[0].isdigit():
            tag = 'mn'
        elif u[0].isalpha():
            tag = 'mi'
        else:
            tag = 'mo'
        out.append('<%s>%s</%s>' % (tag, u, tag))
    out.append(text[pos:])
    return ''.join(out)

# figure (\\includegraphics dans $$...$$) : tex4ht l'enveloppe dans
# <math><semantics><annotation-xml><img/></annotation-xml></semantics></math>,
# que WebKit n'affiche pas ; on sort l'image du bloc math.
FIGURE = re.compile(r'<math\b[^>]*>\s*<semantics>\s*<annotation-xml[^>]*>\s*'
                    r'(<img\b[^>]*>)\s*</annotation-xml>\s*</semantics>\s*</math\s*>', re.S | re.I)

FIXED_IMG = re.compile(r'(<div class="center"><img\b[^>]*?)\sheight="[^"]*"')

def fix_math(block):
    m = FIGURE.fullmatch(block)
    if m:
        # tex4ht donne width et height (parfois faux) : on garde la largeur
        img = re.sub(r'\sheight="[^"]*"', '', m.group(1))
        return '<div class="center">' + img + '</div>'
    depth = 0
    res = []
    for p in PIECES.split(block):
        if p.startswith('<!--'):
            res.append(p)
        elif p.startswith('<'):
            m = TAG.match(p)
            if m and m.group(2).lower() in TOKENS and not p.endswith('/>'):
                depth += -1 if m.group(1) else 1
            res.append(p)
        elif depth > 0 or not p.strip():
            res.append(p)
        else:
            res.append(wrap(p))
    return ''.join(res)

def main(files):
    for f in files:
        if os.path.islink(f):
            continue
        s = open(f, encoding='utf-8').read()
        if '<math' not in s and '<div class="center"><img' not in s:
            continue
        t = FIXED_IMG.sub(r'\1', s)   # pages déjà traitées sans la correction de height
        t = MATH.sub(lambda m: fix_math(m.group(0)), t)
        if t != s:
            open(f, 'w', encoding='utf-8').write(t)

if __name__ == '__main__':
    main(sys.argv[1:])
