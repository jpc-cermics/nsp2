.SUFFIXES: .defs .c $(SUFFIXES)
SHELL = /bin/sh

# gtk4 bindings: nspbind generates ../gtk.c ../gdk.c and the headers in
# ../include/nsp/gtk from the .defs and .override files.
#
# *-types.defs, *-enums.defs, *-funcs.defs are generated from the gir files
# by gir2defs.py (make defs), the gtk3 defs give the default values of the
# optional arguments which are kept. gtk.defs and gdk.defs (register and
# include lines) and the .override files are written by hand.
# The bindings shared with gtk3 (pango, gio, glib, cairo, gdkpixbuf) are
# links to ../../gtk3/codegen-3.0.
# graphene, gsk and gtksource (Graphene-1.0.gir, Gsk-4.0.gir, GtkSource-5.gir)
# are generated here too.

ALL = graphene.c gsk.c gdk.c gtk.c gtksource.c

PROG = ../../../bin/nspbind -nw
GIRDIR = /usr/share/gir-1.0
GTK3DEFS = ../../gtk3/codegen-3.0
# types known by nsp for the generated overrides (gtk-gen.override, gdk-gen.override)
SHARED = -r gdkpixbuf-types.defs -r pango-types.defs -r gio-types.defs -r cairo-types.defs
INCDIR = ../include/nsp/gtk

all: $(ALL)

%.c: %.defs
	@echo "generating $*.c"
	@$(PROG) -cp "codegen-4.0/" -p $* -o $*.c $*
	@mkdir -p $(INCDIR)
	@mv *.h $(INCDIR)/
	@mv $*.c ../

graphene.c: graphene.defs graphene-types.defs graphene-enums.defs graphene-funcs.defs graphene.override graphene-gen.override
gsk.c: gsk.defs gsk-types.defs gsk-enums.defs gsk-funcs.defs gsk.override gsk-gen.override graphene-types.defs gdk-types.defs
gdk.c: gdk.defs gdk-types.defs gdk-enums.defs gdk-funcs.defs gdk.override gdk-gen.override gtk-types.defs
gtk.c: gtk.defs gtk-types.defs gtk-enums.defs gtk-funcs.defs gtk.override gtk-gen.override gdk-types.defs gdk-enums.defs gsk-types.defs graphene-types.defs gtk-compat.defs

gtksource.c: gtksource.defs gtksource-types.defs gtksource-enums.defs gtksource-funcs.defs gtksource.override gtksource-gen.override gtk-types.defs gdk-types.defs

defs:
	python3 gir2defs.py -p graphene -o graphene.override -g graphene-gen.override \
	  $(GIRDIR)/Graphene-1.0.gir
	python3 gir2defs.py -p gsk -o gsk.override -g gsk-gen.override \
	  -r graphene-types.defs -r graphene-enums.defs -r gdk-types.defs -r gdk-enums.defs \
	  $(SHARED) $(GIRDIR)/Gsk-4.0.gir
	python3 gir2defs.py -p gdk -m $(GTK3DEFS)/gdk.defs -m gdk-defaults.defs -o gdk.override \
	  -g gdk-gen.override $(SHARED) $(GIRDIR)/Gdk-4.0.gir
	python3 gir2defs.py -p gtk -m $(GTK3DEFS)/gtk.defs -o gtk.override \
	  -g gtk-gen.override -r gdk-types.defs -r gdk-enums.defs \
	  -r gsk-types.defs -r gsk-enums.defs -r graphene-types.defs -r graphene-enums.defs $(SHARED) $(GIRDIR)/Gtk-4.0.gir
	python3 gir2defs.py -p gtksource -m $(GTK3DEFS)/gtksourceview.defs -m gtksource-defaults.defs \
	  -o gtksource.override -g gtksource-gen.override \
	  -r gdk-types.defs -r gdk-enums.defs -r gtk-types.defs -r gtk-enums.defs \
	  -r gsk-types.defs -r gsk-enums.defs -r graphene-types.defs -r graphene-enums.defs \
	  $(SHARED) $(GIRDIR)/GtkSource-5.gir

clean:
	rm -f *.h *-skipped.txt
