/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutLabel
#define NSP_INC_NspGtkShortcutLabel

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

/* NspGtkShortcutLabel */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkShortcutLabel inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkShortcutLabel ;
typedef NspTypeGtkWidget NspTypeGtkShortcutLabel ;

extern int nsp_type_gtkshortcutlabel_id;
extern NspTypeGtkShortcutLabel *nsp_type_gtkshortcutlabel;

/* type instances for gtkwidget */

NspTypeGtkShortcutLabel *new_type_gtkshortcutlabel(type_mode mode);

/* instance for NspGtkShortcutLabel */

NspGtkShortcutLabel *new_gtkshortcutlabel();

/*
 * Object methods redefined for gtkshortcutlabel 
 */

#define NULLGTKSHORTCUTLABEL (NspGtkShortcutLabel*) 0


/* from NspGtkShortcutLabelObj.c */

extern NspGtkShortcutLabel *nsp_gtkshortcutlabel_object (NspObject *O);
extern int IsGtkShortcutLabelObj (Stack stack, int i);
extern int IsGtkShortcutLabel(NspObject *O);
extern NspGtkShortcutLabel *GetGtkShortcutLabelCopy (Stack stack, int i);
extern NspGtkShortcutLabel *GetGtkShortcutLabel (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutLabel */ 

#ifdef NspGtkShortcutLabel_Private 
static int init_gtkshortcutlabel(NspGtkShortcutLabel *o,NspTypeGtkShortcutLabel *type);
static char *nsp_gtkshortcutlabel_type_as_string(void);
static char *nsp_gtkshortcutlabel_type_short_string(NspObject *v);
static AttrTab gtkshortcutlabel_attrs[];
static NspMethods *gtkshortcutlabel_get_methods(void);
/* static int int_gtkshortcutlabel_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutLabel_Private */
