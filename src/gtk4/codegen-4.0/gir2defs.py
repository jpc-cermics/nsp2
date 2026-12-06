#!/usr/bin/env python3
# Nsp
# Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
#
# gir2defs.py: writes the .defs files used by nspbind from a GObject
# introspection file (replaces h2def.py on the headers for gtk4: the gir
# gives the parents, interfaces, get_type functions, enum values,
# nullable parameters and transfer of returned values).
#
#   gir2defs.py [-p prefix] [-m oldfile.defs ...] [-o file.override] Gtk-4.0.gir
#
# writes prefix-types.defs (objects, interfaces, boxed), prefix-enums.defs
# (enums and flags) and prefix-funcs.defs (functions and methods, without the
# register/include lines, which are in the hand-written prefix.defs).
# With -m, (default ...) of the parameters of a function with the same
# c-name and the same parameter name in the given old defs are kept, so
# that optional arguments of the gtk3 bindings stay optional.

import os
import re
import sys
import xml.etree.ElementTree as ET

NS = {'core': 'http://www.gtk.org/introspection/core/1.0',
      'c': 'http://www.gtk.org/introspection/c/1.0',
      'glib': 'http://www.gtk.org/introspection/glib/1.0'}

def q(tag):
    pre, name = tag.split(':')
    return '{%s}%s' % (NS[pre], name)

C_TYPE = q('c:type')
C_ID = q('c:identifier')
GLIB_GET_TYPE = q('glib:get-type')
GLIB_NICK = q('glib:nick')
GLIB_TYPE_STRUCT_FOR = q('glib:is-gtype-struct-for')

GIR_DIRS = ['/usr/share/gir-1.0', '/usr/lib/x86_64-linux-gnu/gir-1.0']

# Namespace.Name -> c type for all the girs included (recursively)

c_types = {}
loaded = set()

# classes which are not GObjects (glib:fundamental, e.g. GdkEvent,
# GskRenderNode, GtkExpression) and their subclasses: nspbind wraps
# classes as GObjects, they are left out for now.
fundamentals = set()
class_parent = {}

def is_fundamental(name):
    seen = set()
    while name is not None and name not in seen:
        if name in fundamentals:
            return True
        seen.add(name)
        name = class_parent.get(name)
    return False

def gir_file(name, version):
    for d in GIR_DIRS:
        f = os.path.join(d, '%s-%s.gir' % (name, version))
        if os.path.exists(f):
            return f
    return None

def load_names(path):
    if path in loaded:
        return None
    loaded.add(path)
    root = ET.parse(path).getroot()
    for inc in root.findall('core:include', NS):
        f = gir_file(inc.get('name'), inc.get('version'))
        if f is not None:
            load_names(f)
    ns = root.find('core:namespace', NS)
    nsname = ns.get('name')
    for kind in ('class', 'interface', 'record', 'union', 'enumeration',
                 'bitfield', 'alias', 'callback'):
        for e in ns.findall('core:' + kind, NS):
            ct = e.get(C_TYPE) or e.get(q('glib:type-name'))
            if ct is not None:
                c_types[nsname + '.' + e.get('name')] = ct
            if kind == 'class':
                full = nsname + '.' + e.get('name')
                if e.get(q('glib:fundamental')) == '1':
                    fundamentals.add(full)
                parent = e.get('parent')
                if parent is not None:
                    class_parent[full] = parent if '.' in parent else nsname + '.' + parent
    return root

def resolve(name, nsname):
    if name is None:
        return None
    if '.' not in name:
        name = nsname + '.' + name
    return c_types.get(name)

# types

def defs_type(ctype):
    """c type as written in the defs (const char * -> const-char*)"""
    t = ctype.strip()
    t = re.sub(r'\s*\*', '*', t)
    t = re.sub(r'^const\s+', 'const-', t)
    t = re.sub(r'\s+const', '-const', t)
    t = re.sub(r'unsigned\s+', 'unsigned-', t)
    t = re.sub(r'\s+', '-', t)
    if t in ('const-char*-const*', 'const-gchar*-const*', 'const-char**'):
        t = 'const-gchar**'
    if t == 'char**':
        t = 'gchar**'
    if t in ('int', 'unsigned-int'):
        t = 'gint' if t == 'int' else 'guint'
    return t

def elt_ctype(elt, nsname):
    """c type of a parameter or return-value element"""
    t = elt.find('core:type', NS)
    a = elt.find('core:array', NS)
    if t is not None:
        ct = t.get(C_TYPE)
        if ct is None:
            name = t.get('name')
            r = resolve(name, nsname)
            if r is None:
                return None
            ct = r + '*' if not name.startswith('g') else r
        return ct
    if a is not None:
        return a.get(C_TYPE)
    return None

# macros defined in the C headers (to check the GTK_TYPE_XXX names)

INCLUDE_DIRS = ['/usr/include/gtk-4.0', '/usr/include/gdk-pixbuf-2.0',
                '/usr/include/graphene-1.0', '/usr/include/gtksourceview-5']
header_macros = None

def macro_exists(name):
    global header_macros
    if header_macros is None:
        header_macros = set()
        for d in INCLUDE_DIRS:
            for dirpath, _dirs, files in os.walk(d):
                for f in files:
                    if f.endswith('.h'):
                        for line in open(os.path.join(dirpath, f), errors='replace'):
                            m = re.match(r'\s*#\s*define\s+(\w+)', line)
                            if m:
                                header_macros.add(m.group(1))
    return name in header_macros

def cast_ok(e, prefix):
    """nspbind derives the cast macro of objects and interfaces from the
    gtype-id (GTK_TYPE_ENTRY -> GTK_ENTRY): it must be a macro"""
    tm = type_macro(e.get(GLIB_GET_TYPE), prefix)
    return tm is not None and not tm.endswith(')')

def type_macro(get_type, prefix):
    """gtk_entry_get_type -> GTK_TYPE_ENTRY when the macro exists, else
    the call gtk_entry_get_type ()"""
    if get_type is None or not get_type.endswith('_get_type'):
        return None
    body = get_type[:-len('_get_type')]
    for p in prefix:
        if body.startswith(p + '_'):
            m = (p + '_TYPE_' + body[len(p) + 1:]).upper()
            if macro_exists(m):
                return m
    return get_type + ' ()'

# output helpers

class Out:
    def __init__(self, path, header):
        self.f = open(path, 'w')
        self.f.write(';; -*- scheme -*-\n;; generated by gir2defs.py from %s, do not edit\n\n'
                     % header)
    def w(self, s):
        self.f.write(s)
    def close(self):
        self.f.close()

# old defs: c-name -> {param name: default}

old_defaults = {}

def load_old_defs(path):
    cname = None
    for line in open(path):
        m = re.match(r'\s*\(c-name "([^"]+)"\)', line)
        if m:
            cname = m.group(1)
            continue
        m = re.match(r"""\s*'\("[^"]+" "([^"]+)"(.*)""", line)
        if m and cname is not None:
            d = re.search(r'\(default "([^"]*)"\)', m.group(2))
            nullok = '(null-ok)' in m.group(2)
            if d or nullok:
                old_defaults.setdefault(cname, {})[m.group(1)] = (d.group(1) if d else None, nullok)

# declarations of headers which are not included by <gtk/gtk.h> (unix
# print: separate pkg-config gtk4-unix-print, not available on Windows)

EXCLUDED_HEADERS = {'gtkpagesetupunixdialog.h', 'gtkprinter.h', 'gtkprintjob.h',
                    'gtkprintunixdialog.h'}

def excluded(e):
    """declared in an excluded header (a type without source position is
    looked up through its methods)"""
    sp = e.find('core:source-position', NS)
    if sp is None:
        sp = e.find('core:doc', NS)
    if sp is not None and sp.get('filename') is None:
        sp = None
    if sp is None:
        for kind in ('constructor', 'method', 'function'):
            m = e.find('core:' + kind, NS)
            if m is not None:
                sp = m.find('core:source-position', NS)
                if sp is not None:
                    break
    if sp is None:
        return False
    stem = os.path.splitext(os.path.basename(sp.get('filename')))[0]
    return stem + '.h' in EXCLUDED_HEADERS

# nullable parameters of the gir are not marked (null-ok): for nspbind
# (null-ok) means an optional named argument (default NULL) and makes
# the following arguments optional too, which would change the calling
# convention of the gtk3 bindings (e.g. w.set_title["str"]); only the
# (null-ok) (default ..) of the gtk3 defs (-m) are kept.

# functions which have an override (-o file.override): written even with
# out parameters or varargs, the override gives their code

overridden = set()

def load_overrides(path):
    for line in open(path, encoding='latin-1'):
        m = re.match(r'override\s+(\w+)', line)
        if m:
            overridden.add(m.group(1))

# functions

skipped = []

def write_function(out, f, nsname, kind, of_object=None, constructor_of=None,
                   method_name=None):
    cname = f.get(C_ID)
    if cname is None:
        return
    if (f.get('moved-to') is not None or f.get('shadowed-by') is not None) \
       and cname not in overridden:
        return
    if excluded(f):
        skipped.append((cname, 'excluded header'))
        return
    params = f.find('core:parameters', NS)
    plist = []
    if params is not None:
        for p in params.findall('core:parameter', NS):
            if p.find('core:varargs', NS) is not None:
                if cname in overridden:
                    break    # the override gives the code: fixed arguments only
                skipped.append((cname, 'varargs'))
                return
            if p.get('direction') in ('out', 'inout') and cname not in overridden:
                # nspbind passes pointer arguments as inputs: these
                # functions need an override
                skipped.append((cname, 'out parameter ' + p.get('name')))
                return
            ct = elt_ctype(p, nsname)
            if ct is None:
                skipped.append((cname, 'unknown type for ' + p.get('name')))
                return
            plist.append((defs_type(ct), p.get('name'),
                          p.get('nullable') == '1' or p.get('allow-none') == '1'))
    if f.get('throws') == '1':
        plist.append(('GError**', 'error', False))
    rv = f.find('core:return-value', NS)
    ret = 'none'
    owns = None
    if rv is not None:
        ct = elt_ctype(rv, nsname)
        if ct is None:
            skipped.append((cname, 'unknown return type'))
            return
        ret = defs_type(ct)
        if ret == 'void':
            ret = 'none'
        transfer = rv.get('transfer-ownership')
        if constructor_of is None and ret != 'none':
            # nspbind guesses: non const char* owned, others not
            guess = ret in ('char*', 'gchar*')
            full = transfer == 'full'
            if ret.endswith('*') and not ret.startswith('const-') and full != guess:
                owns = full
    if constructor_of is not None:
        ret = constructor_of + '*'
    name = cname if kind == 'function' else (method_name or f.get('name'))
    out.w('(define-%s %s\n' % (kind, name))
    if of_object is not None:
        out.w('  (of-object "%s")\n' % of_object)
    out.w('  (c-name "%s")\n' % cname)
    if constructor_of is not None:
        out.w('  (is-constructor-of "%s")\n' % constructor_of)
    out.w('  (return-type "%s")\n' % ret)
    if owns is not None:
        out.w('  (caller-owns-return %s)\n' % ('#t' if owns else '#f'))
    if plist:
        dflt = old_defaults.get(cname, {})
        out.w('  (parameters\n')
        for t, n, nullable in plist:
            extra = ''
            if n in dflt:
                value, nullok = dflt[n]
                if nullok:
                    extra += ' (null-ok)'
                if value is not None:
                    extra += ' (default "%s")' % value
            out.w("    '(\"%s\" \"%s\"%s)\n" % (t, n, extra))
        out.w('  )\n')
    out.w(')\n\n')

# main

def main(argv):
    prefix = None
    gir = None
    i = 1
    while i < len(argv):
        if argv[i] == '-p':
            prefix = argv[i + 1]; i += 2
        elif argv[i] == '-o':
            load_overrides(argv[i + 1]); i += 2
        elif argv[i] == '-m':
            load_old_defs(argv[i + 1]); i += 2
        else:
            gir = argv[i]; i += 1
    root = load_names(gir)
    ns = root.find('core:namespace', NS)
    nsname = ns.get('name')
    symprefix = (ns.get(q('c:symbol-prefixes')) or nsname.lower()).split(',')
    if prefix is None:
        prefix = nsname.lower()
    src = os.path.basename(gir)

    types = Out(prefix + '-types.defs', src)
    enums = Out(prefix + '-enums.defs', src)
    funcs = Out(prefix + '-funcs.defs', src)

    # objects and interfaces
    for e in ns.findall('core:class', NS):
        ct = e.get(C_TYPE) or e.get(q('glib:type-name'))
        if ct is None:
            continue
        if is_fundamental(nsname + '.' + e.get('name')):
            skipped.append((ct, 'not a GObject (fundamental type)'))
            continue
        if excluded(e):
            skipped.append((ct, 'excluded header'))
            continue
        if not cast_ok(e, symprefix):
            skipped.append((ct, 'no TYPE macro (nspbind derives the cast macro from it)'))
            continue
        types.w('(define-object %s\n  (in-module "%s")\n' % (ct, nsname))
        parent = resolve(e.get('parent'), nsname)
        if parent == 'GInitiallyUnowned':
            parent = 'GObject'   # no nsp type for it (as in the gtk3 defs)
        if parent is not None:
            types.w('  (parent "%s")\n' % parent)
        types.w('  (c-name "%s")\n' % ct)
        tm = type_macro(e.get(GLIB_GET_TYPE), symprefix)
        if tm:
            types.w('  (gtype-id "%s")\n' % tm)
        for imp in e.findall('core:implements', NS):
            it = resolve(imp.get('name'), nsname)
            if it is not None:
                types.w('  (implements "%s")\n' % it)
        types.w(')\n\n')
    for e in ns.findall('core:interface', NS):
        if excluded(e):
            continue
        if not cast_ok(e, symprefix):
            skipped.append((e.get(C_TYPE), 'no TYPE macro (nspbind derives the cast macro from it)'))
            continue
        ct = e.get(C_TYPE) or e.get(q('glib:type-name'))
        if ct is None:
            continue
        types.w('(define-interface %s\n  (in-module "%s")\n  (c-name "%s")\n'
                % (ct, nsname, ct))
        tm = type_macro(e.get(GLIB_GET_TYPE), symprefix)
        if tm:
            types.w('  (gtype-id "%s")\n' % tm)
        for pre in e.findall('core:prerequisite', NS):
            pt = resolve(pre.get('name'), nsname)
            if pt is not None:
                types.w('  (prerequisite "%s")\n' % pt)
        types.w(')\n\n')
    # boxed: records and unions with a gtype
    for kind in ('record', 'union'):
        for e in ns.findall('core:' + kind, NS):
            if excluded(e):
                continue
            if e.get(GLIB_TYPE_STRUCT_FOR) is not None or e.get(GLIB_GET_TYPE) is None:
                continue
            ct = e.get(C_TYPE)
            if ct is None:
                continue
            tm = type_macro(e.get(GLIB_GET_TYPE), symprefix)
            if tm is None:
                continue
            types.w('(define-boxed %s\n  (in-module "%s")\n  (c-name "%s")\n  (gtype-id "%s")\n'
                    % (ct, nsname, ct, tm))
            meths = {m.get('name'): m.get(C_ID) for m in e.findall('core:method', NS)}
            copy = meths.get('copy') or meths.get('ref')
            free = meths.get('free') or meths.get('unref')
            if copy and free:
                types.w('  (copy-func "%s")\n  (release-func "%s")\n' % (copy, free))
            types.w(')\n\n')
    # enums and flags
    for kind, dkind in (('enumeration', 'enum'), ('bitfield', 'flags')):
        for e in ns.findall('core:' + kind, NS):
            if excluded(e):
                continue
            ct = e.get(C_TYPE)
            if ct is None:
                continue
            enums.w('(define-%s %s\n  (in-module "%s")\n  (c-name "%s")\n'
                    % (dkind, ct, nsname, ct))
            tm = type_macro(e.get(GLIB_GET_TYPE), symprefix)
            if tm:
                enums.w('  (gtype-id "%s")\n' % tm)
            enums.w('  (values\n')
            for m in e.findall('core:member', NS):
                nick = m.get(GLIB_NICK) or m.get('name').replace('_', '-')
                enums.w("    '(\"%s\" \"%s\")\n" % (nick, m.get(C_ID)))
            enums.w('  )\n)\n\n')

    # functions and methods
    for kind in ('class', 'interface', 'record', 'union'):
        for e in ns.findall('core:' + kind, NS):
            if e.get(GLIB_TYPE_STRUCT_FOR) is not None:
                continue
            ct = e.get(C_TYPE) or e.get(q('glib:type-name'))
            if ct is None:
                continue
            boxed = kind in ('record', 'union')
            if kind == 'class' and is_fundamental(nsname + '.' + e.get('name')):
                continue
            if excluded(e):
                continue
            if kind in ('class', 'interface') and not cast_ok(e, symprefix):
                continue
            if boxed and (e.get(GLIB_GET_TYPE) is None
                          or type_macro(e.get(GLIB_GET_TYPE), symprefix) is None):
                ct = None   # no nsp type: methods become functions
            funcs.w(';; %s\n\n' % (e.get(C_TYPE) or e.get('name')))
            for c in e.findall('core:constructor', NS):
                if ct is not None:
                    write_function(funcs, c, nsname, 'function', constructor_of=ct)
                else:
                    write_function(funcs, c, nsname, 'function',
                                   method_name=c.get(C_ID))
            for m in e.findall('core:method', NS):
                if ct is not None:
                    write_function(funcs, m, nsname, 'method', of_object=ct)
                else:
                    skipped.append((m.get(C_ID), 'method of a type without gtype'))
            for f in e.findall('core:function', NS):
                write_function(funcs, f, nsname, 'function', method_name=f.get(C_ID))
    funcs.w(';; functions\n\n')
    for f in ns.findall('core:function', NS):
        write_function(funcs, f, nsname, 'function', method_name=f.get(C_ID))

    types.close(); enums.close(); funcs.close()
    with open(prefix + '-skipped.txt', 'w') as s:
        for cname, why in skipped:
            s.write('%s: %s\n' % (cname, why))

if __name__ == '__main__':
    main(sys.argv)
