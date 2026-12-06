/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutsSection
#define NSP_INC_NspGtkShortcutsSection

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

/* NspGtkShortcutsSection */

#include <nsp/gtk/gtkbox.h>

/*
 * NspGtkShortcutsSection inherits from GtkBox
 * just change some type attributes 
 */

typedef NspGtkBox NspGtkShortcutsSection ;
typedef NspTypeGtkBox NspTypeGtkShortcutsSection ;

extern int nsp_type_gtkshortcutssection_id;
extern NspTypeGtkShortcutsSection *nsp_type_gtkshortcutssection;

/* type instances for gtkbox */

NspTypeGtkShortcutsSection *new_type_gtkshortcutssection(type_mode mode);

/* instance for NspGtkShortcutsSection */

NspGtkShortcutsSection *new_gtkshortcutssection();

/*
 * Object methods redefined for gtkshortcutssection 
 */

#define NULLGTKSHORTCUTSSECTION (NspGtkShortcutsSection*) 0


/* from NspGtkShortcutsSectionObj.c */

extern NspGtkShortcutsSection *nsp_gtkshortcutssection_object (NspObject *O);
extern int IsGtkShortcutsSectionObj (Stack stack, int i);
extern int IsGtkShortcutsSection(NspObject *O);
extern NspGtkShortcutsSection *GetGtkShortcutsSectionCopy (Stack stack, int i);
extern NspGtkShortcutsSection *GetGtkShortcutsSection (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutsSection */ 

#ifdef NspGtkShortcutsSection_Private 
static int init_gtkshortcutssection(NspGtkShortcutsSection *o,NspTypeGtkShortcutsSection *type);
static char *nsp_gtkshortcutssection_type_as_string(void);
static char *nsp_gtkshortcutssection_type_short_string(NspObject *v);
static AttrTab gtkshortcutssection_attrs[];
static NspMethods *gtkshortcutssection_get_methods(void);
/* static int int_gtkshortcutssection_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutsSection_Private */
