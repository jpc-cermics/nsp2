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
    if t == 'bool':
        t = 'gboolean'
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
                    'gtkprintunixdialog.h',
                    # broadway backend, not always built
                    'gskbroadwayrenderer.h'}

# c types of the fields of boxed types which are kept (as defs types)
FIELD_TYPES = {'int': 'gint', 'gint': 'gint', 'guint': 'guint', 'gint16': 'gint16',
               'float': 'gfloat', 'gfloat': 'gfloat', 'double': 'gdouble',
               'gdouble': 'gdouble', 'gboolean': 'gboolean'}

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
gen_enabled = False

def load_overrides(path):
    for line in open(path, encoding='latin-1'):
        m = re.match(r'override\s+(\w+)', line)
        if m:
            overridden.add(m.group(1))


# generated overrides for functions with out parameters (-g file): the
# types known by nsp are read in the defs of the module and in the defs
# given with -r (registered modules)

known_objects = set()     # c names of objects and interfaces
known_boxed = {}          # c name -> gtype-id
known_enums = {}          # c name -> (gtype-id, is_flags)
gen_sections = []

def load_known(path):
    txt = open(path, encoding='latin-1').read()
    for m in re.finditer(r'^\(define-(object|interface|boxed|enum|flags)\s+\w+(.*?)^\)', txt, re.M | re.S):
        kind, body = m.group(1), m.group(2)
        cn = re.search(r'\(c-name "(\w+)"\)', body)
        gt = re.search(r'\(gtype-id "([^"]+)"\)', body)
        if cn is None:
            continue
        c = cn.group(1)
        if kind in ('object', 'interface'):
            known_objects.add(c)
        elif kind == 'boxed' and gt:
            known_boxed[c] = gt.group(1)
        elif kind in ('enum', 'flags') and gt:
            known_enums[c] = (gt.group(1), kind == 'flags')

INT_TYPES = {'gint', 'guint', 'int', 'glong', 'gulong', 'gsize', 'gssize', 'gint8', 'guint8',
             'gint16', 'guint16', 'gint32', 'guint32', 'gint64', 'guint64', 'gshort', 'gushort',
             'gunichar', 'char', 'gchar', 'guchar'}
FLOAT_TYPES = {'double', 'gdouble', 'float', 'gfloat'}

def split_type(t):
    """defs type -> (base, number of stars)"""
    base = t.replace('const-', '')
    stars = len(base) - len(base.rstrip('*'))
    return base.rstrip('*'), stars

def nsp_type(c):
    return 'nsp_type_' + c.lower()

def new_type(c):
    return '  %s = new_type_%s(T_BASE);\n' % (nsp_type(c), c.lower())

def push_code(k, c_expr_kind, var, base, transfer):
    """code pushing the value var at stack position k"""
    if c_expr_kind == 'int':
        return '  if ( nsp_move_double(stack,%d,(double) %s) == FAIL) return RET_BUG;\n' % (k, var)
    if c_expr_kind == 'bool':
        return '  if ( nsp_move_boolean(stack,%d,%s) == FAIL) return RET_BUG;\n' % (k, var)
    if c_expr_kind == 'string':
        code = '  if ( nsp_move_string(stack,%d,(%s != NULL) ? %s : "",-1) == FAIL) return RET_BUG;\n' % (k, var, var)
        if transfer == 'full':
            code += '  g_free(%s);\n' % var
        return code
    if c_expr_kind == 'object':
        code = new_type(base)
        code += ('  if ( %s == NULL )\n    { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}\n'
                 '  else if ((nsp_o = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *) %s,'
                 '(NspTypeBase *) %s)) == NULL) return RET_BUG;\n' % (var, var, nsp_type(base)))
        if transfer == 'full':
            code += '  if ( %s != NULL) g_object_unref(%s);\n' % (var, var)
        return code + '  MoveObj(stack,%d,nsp_o);\n' % k
    if c_expr_kind in ('boxed', 'boxedptr'):
        code = new_type(base)
        if c_expr_kind == 'boxed':     # caller allocated struct
            code += ('  if ((nsp_o = (NspObject *) gboxed_create(NVOID,%s,&%s,TRUE,TRUE,'
                     '(NspTypeBase *) %s)) == NULL) return RET_BUG;\n' % (known_boxed[base], var, nsp_type(base)))
        else:
            copy = 'FALSE' if transfer == 'full' else 'TRUE'
            code += ('  if ( %s == NULL )\n    { if ((nsp_o = (NspObject *) nsp_none_create(NVOID,NULL)) == NULL) return RET_BUG;}\n'
                     '  else if ((nsp_o = (NspObject *) gboxed_create(NVOID,%s,%s,%s,TRUE,'
                     '(NspTypeBase *) %s)) == NULL) return RET_BUG;\n'
                     % (var, known_boxed[base], var, copy, nsp_type(base)))
        return code + '  MoveObj(stack,%d,nsp_o);\n' % k
    raise ValueError(c_expr_kind)

def value_kind(base, stars):
    """kind of a value of type base with stars (0 or 1 for pointers)"""
    if stars == 0 and base in INT_TYPES:
        return 'int'
    if stars == 0 and base in FLOAT_TYPES:
        return 'int'      # pushed as double too
    if stars == 0 and base in ('gboolean', 'bool'):
        return 'bool'
    if stars == 0 and base in known_enums:
        return 'int'
    if stars == 1 and base in ('char', 'gchar'):
        return 'string'
    if stars == 1 and base in known_objects:
        return 'object'
    if stars == 1 and base in known_boxed:
        return 'boxedptr'
    return None

def gen_override(f, cname, nsname, of_object):
    """C code of the override of a function with out parameters, None if
    some argument is not supported"""
    decls = ['  NspObject *nsp_o = NULL;']
    T = []
    getargs = []
    before = []
    args = []
    outs = []                # (kind, var, base, transfer)
    if of_object is not None:
        if of_object in known_objects:
            self_decl = 'NspGObject *self'
            args.append('(%s *) self->obj' % of_object)
        elif of_object in known_boxed:
            self_decl = 'NspGBoxed *self'
            args.append('NSP_GBOXED_GET(self, %s)' % of_object)
        else:
            return None
    params = f.find('core:parameters', NS)
    plist = params.findall('core:parameter', NS) if params is not None else []
    for p in plist:
        if p.find('core:array', NS) is not None:
            return None
        ct = elt_ctype(p, nsname)
        if ct is None:
            return None
        t = defs_type(ct)
        base, stars = split_type(t)
        n = 'p_' + p.get('name')
        direction = p.get('direction') or 'in'
        if direction == 'inout':
            if stars == 1 and base in known_boxed:
                # modified in place (as GtkTextIter methods)
                decls.append('  NspGBoxed *%s;' % n); T.append('obj_check')
                getargs += ['&' + nsp_type(base), '&' + n]; args.append('NSP_GBOXED_GET(%s, %s)' % (n, base))
                continue
            if stars == 1 and (base in INT_TYPES or base in FLOAT_TYPES):
                # given as argument and returned
                if base in FLOAT_TYPES:
                    decls.append('  double %s_in;' % n); T.append('s_double')
                else:
                    decls.append('  int %s_in;' % n); T.append('s_int')
                getargs.append('&%s_in' % n)
                decls.append('  %s %s;' % (base, n))
                before.append('  %s = %s_in;\n' % (n, n))
                outs.append(('int', n, base, p.get('transfer-ownership')))
                args.append('&' + n)
                continue
            return None
        if direction == 'in':
            if stars == 0 and base in INT_TYPES:
                decls.append('  int %s;' % n); T.append('s_int'); getargs.append('&' + n); args.append(n)
            elif stars == 0 and base in FLOAT_TYPES:
                decls.append('  double %s;' % n); T.append('s_double'); getargs.append('&' + n); args.append(n)
            elif stars == 0 and base in ('gboolean', 'bool'):
                decls.append('  int %s;' % n); T.append('s_bool'); getargs.append('&' + n); args.append(n)
            elif stars == 0 and base in known_enums:
                gt, flags = known_enums[base]
                decls.append('  %s %s;' % (base, n)); decls.append('  NspObject *nsp_%s = NULL;' % n)
                T.append('obj'); getargs.append('&nsp_' + n); args.append(n)
                fn = 'nspg_flags_get_value' if flags else 'nspg_enum_get_value'
                before.append('  if (%s(%s, nsp_%s, &%s) == FAIL) return RET_BUG;\n' % (fn, gt, n, n))
            elif stars == 1 and base in ('char', 'gchar'):
                decls.append('  char *%s;' % n); T.append('string'); getargs.append('&' + n); args.append(n)
            elif stars == 1 and base in known_objects:
                decls.append('  NspGObject *%s;' % n); T.append('obj_check')
                getargs += ['&' + nsp_type(base), '&' + n]; args.append('(%s *) %s->obj' % (base, n))
            elif stars == 1 and base in known_boxed:
                decls.append('  NspGBoxed *%s;' % n); T.append('obj_check')
                getargs += ['&' + nsp_type(base), '&' + n]; args.append('NSP_GBOXED_GET(%s, %s)' % (n, base))
            else:
                return None
        else:
            transfer = p.get('transfer-ownership')
            if stars == 1 and (base in INT_TYPES or base in FLOAT_TYPES or base in known_enums):
                decls.append('  %s %s = 0;' % (base, n)); outs.append(('int', n, base, transfer))
            elif stars == 1 and base in ('gboolean', 'bool'):
                decls.append('  gboolean %s = FALSE;' % n); outs.append(('bool', n, base, transfer))
            elif stars == 1 and base in known_boxed and p.get('caller-allocates') == '1':
                decls.append('  %s %s;' % (base, n)); outs.append(('boxed', n, base, transfer))
            elif stars == 2 and base in known_boxed:
                decls.append('  %s *%s = NULL;' % (base, n)); outs.append(('boxedptr', n, base, transfer))
            elif stars == 2 and base in known_objects:
                decls.append('  %s *%s = NULL;' % (base, n)); outs.append(('object', n, base, transfer))
            elif stars == 2 and base in ('char', 'gchar'):
                # declared with the c type (const char ** gives const char *)
                decls.append('  %s %s = NULL;' % (ct.rstrip()[:-1].rstrip(), n))
                outs.append(('string', n, base, transfer))
            else:
                return None
            args.append('&' + n)
    if f.get('throws') == '1':
        decls.append('  GError *error = NULL;')
        args.append('&error')
    rv = f.find('core:return-value', NS)
    ret_kind = None
    if rv is not None:
        ct = elt_ctype(rv, nsname)
        if ct is None:
            return None
        t = defs_type(ct)
        if t not in ('void', 'none'):
            base, stars = split_type(t)
            ret_kind = value_kind(base, stars)
            if ret_kind is None:
                return None
            decls.append('  %s ret;' % ct.replace('const ', '', 1) if ret_kind not in ('string',) else '  const char *ret;')
            ret_transfer = rv.get('transfer-ownership')
    nout = len(outs) + (1 if ret_kind else 0)
    code = 'override %s\nstatic int\n_wrap_%s(%sStack stack,int rhs,int opt,int lhs)\n{\n' % (
        cname, cname, (self_decl + ',') if of_object is not None else '')
    code += '  /* generated by gir2defs.py (out parameters) */\n'
    if T:
        code += '  int_types T[] = {%s, t_end};\n' % ','.join(T)
    code += '\n'.join(decls) + '\n'
    code += '  CheckLhs(0,%d);\n' % max(nout, 1)
    if T:
        code += '  if ( GetArgs(stack,rhs,opt,T,%s) == FAIL) return RET_BUG;\n' % ', '.join(getargs)
    else:
        code += '  CheckRhs(0,0);\n'
    code += ''.join(before)
    call = '%s(%s);' % (cname, ', '.join(args))
    code += ('  ret = ' if ret_kind else '  ') + call + '\n'
    if f.get('throws') == '1':
        code += ('  if ( error != NULL )\n    {\n      Scierror("%%s: %%s\\n",NspFname(stack),error->message);\n'
                 '      g_error_free(error);\n      return RET_BUG;\n    }\n')
    k = 1
    items = []
    if ret_kind:
        items.append((ret_kind, 'ret', split_type(defs_type(elt_ctype(rv, nsname)))[0], ret_transfer))
    items += outs
    for kind, var, base, transfer in items:
        c = push_code(k, kind, var, base, transfer)
        if k > 1:
            c = '  if ( lhs >= %d )\n    {\n' % k + ''.join('  ' + l + '\n' for l in c.rstrip('\n').split('\n')) + '    }\n'
            if transfer == 'full' and kind in ('boxedptr', 'object', 'string'):
                free = {'boxedptr': '      if ( %s != NULL) g_boxed_free(%s,%s);\n' % (var, known_boxed.get(base), var),
                        'object': '      if ( %s != NULL) g_object_unref(%s);\n' % (var, var),
                        'string': '      g_free(%s);\n' % var}[kind]
                c += '  else\n    {\n' + free + '    }\n'
        code += c
        k += 1
    code += '  return Max(lhs,1);\n}\n' if nout > 0 else '  return 0;\n}\n'
    if 'nsp_o' not in code.split('NspObject *nsp_o = NULL;', 1)[1]:
        code = code.replace('  NspObject *nsp_o = NULL;\n', '', 1)
    return code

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
    has_out = params is not None and any(p.get('direction') in ('out', 'inout')
                                         for p in params.findall('core:parameter', NS))
    generated = False
    if has_out and cname not in overridden and gen_enabled:
        code = gen_override(f, cname, nsname, of_object if kind == 'method' else None)
        if code is not None:
            gen_sections.append(code)
            generated = True
    if params is not None:
        for p in params.findall('core:parameter', NS):
            if p.find('core:varargs', NS) is not None:
                if cname in overridden:
                    break    # the override gives the code: fixed arguments only
                skipped.append((cname, 'varargs'))
                return
            if p.get('direction') in ('out', 'inout') and cname not in overridden and not generated:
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
        elif argv[i] == '-g':
            global gen_enabled
            gen_enabled = argv[i + 1]; i += 2
        elif argv[i] == '-r':
            load_known(argv[i + 1]); i += 2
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
            # public numeric fields become attributes (r.x, rgba.red, ...)
            fields = []
            for fl in e.findall('core:field', NS):
                ft = fl.find('core:type', NS)
                if fl.get('private') == '1' or ft is None:
                    continue
                fct = FIELD_TYPES.get(ft.get(C_TYPE))
                if fct is not None:
                    fields.append((fct, fl.get('name')))
            if fields:
                types.w('  (fields\n')
                for fct, fname in fields:
                    types.w('    \'("%s" "%s")\n' % (fct, fname))
                types.w('  )\n')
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

    # the types of this module are known by the override generator
    types.f.flush(); enums.f.flush()
    load_known(prefix + '-types.defs'); load_known(prefix + '-enums.defs')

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
    if gen_enabled:
        with open(gen_enabled, 'w') as g:
            g.write('/* -*- Mode: C -*- */\n/* generated by gir2defs.py from %s: overrides of the\n'
                    ' * functions with out parameters, do not edit */\n%%%%\n' % src)
            # nspbind writes #line with the name of the main override
            # file: each section starts with its own #line
            text = []
            for sec in gen_sections:
                head, body = sec.split('\n', 1)
                text.append('%s\n#line @@ "codegen-4.0/%s"\n%s' % (head, gen_enabled, body))
            text = '\n%%\n'.join(text) + '%%\n'
            out = []
            for n, l in enumerate(text.split('\n')):
                if l.startswith('#line @@'):
                    # header lines already written: 3 lines + '%%'
                    l = l.replace('@@', str(n + 4 + 2))
                out.append(l)
            g.write('\n'.join(out))
    with open(prefix + '-skipped.txt', 'w') as s:
        for cname, why in skipped:
            s.write('%s: %s\n' % (cname, why))

if __name__ == '__main__':
    main(sys.argv)
