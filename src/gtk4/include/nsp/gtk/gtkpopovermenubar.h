/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPopoverMenuBar
#define NSP_INC_NspGtkPopoverMenuBar

/*
 * Copyright (C) 1998-2019 Jean-Philippe Chancelier Enpc/Cermics
 * 
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public
 * License as published by the Free Software Foundation; either
 * version 2 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * General Public License for more details.
 *
 * You should have received a copy of the GNU General Public
 * License along with this library; if not, write to the
 * Free Software Foundation, Inc., 59 Temple Place - Suite 330,
 * Boston, MA 02111-1307, USA.
 */

/* NspGtkPopoverMenuBar */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkPopoverMenuBar inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkPopoverMenuBar ;
typedef NspTypeGtkWidget NspTypeGtkPopoverMenuBar ;

extern int nsp_type_gtkpopovermenubar_id;
extern NspTypeGtkPopoverMenuBar *nsp_type_gtkpopovermenubar;

/* type instances for gtkwidget */

NspTypeGtkPopoverMenuBar *new_type_gtkpopovermenubar(type_mode mode);

/* instance for NspGtkPopoverMenuBar */

NspGtkPopoverMenuBar *new_gtkpopovermenubar();

/*
 * Object methods redefined for gtkpopovermenubar 
 */

#define NULLGTKPOPOVERMENUBAR (NspGtkPopoverMenuBar*) 0


/* from NspGtkPopoverMenuBarObj.c */

extern NspGtkPopoverMenuBar *nsp_gtkpopovermenubar_object (NspObject *O);
extern int IsGtkPopoverMenuBarObj (Stack stack, int i);
extern int IsGtkPopoverMenuBar(NspObject *O);
extern NspGtkPopoverMenuBar *GetGtkPopoverMenuBarCopy (Stack stack, int i);
extern NspGtkPopoverMenuBar *GetGtkPopoverMenuBar (Stack stack, int i);

#endif /* NSP_INC_NspGtkPopoverMenuBar */ 

#ifdef NspGtkPopoverMenuBar_Private 
static int init_gtkpopovermenubar(NspGtkPopoverMenuBar *o,NspTypeGtkPopoverMenuBar *type);
static char *nsp_gtkpopovermenubar_type_as_string(void);
static char *nsp_gtkpopovermenubar_type_short_string(NspObject *v);
static AttrTab gtkpopovermenubar_attrs[];
static NspMethods *gtkpopovermenubar_get_methods(void);
/* static int int_gtkpopovermenubar_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPopoverMenuBar_Private */
