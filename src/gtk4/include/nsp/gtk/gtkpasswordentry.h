/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPasswordEntry
#define NSP_INC_NspGtkPasswordEntry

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

/* NspGtkPasswordEntry */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkPasswordEntry inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkPasswordEntry ;
typedef NspTypeGtkWidget NspTypeGtkPasswordEntry ;

extern int nsp_type_gtkpasswordentry_id;
extern NspTypeGtkPasswordEntry *nsp_type_gtkpasswordentry;

/* type instances for gtkwidget */

NspTypeGtkPasswordEntry *new_type_gtkpasswordentry(type_mode mode);

/* instance for NspGtkPasswordEntry */

NspGtkPasswordEntry *new_gtkpasswordentry();

/*
 * Object methods redefined for gtkpasswordentry 
 */

#define NULLGTKPASSWORDENTRY (NspGtkPasswordEntry*) 0


/* from NspGtkPasswordEntryObj.c */

extern NspGtkPasswordEntry *nsp_gtkpasswordentry_object (NspObject *O);
extern int IsGtkPasswordEntryObj (Stack stack, int i);
extern int IsGtkPasswordEntry(NspObject *O);
extern NspGtkPasswordEntry *GetGtkPasswordEntryCopy (Stack stack, int i);
extern NspGtkPasswordEntry *GetGtkPasswordEntry (Stack stack, int i);

#endif /* NSP_INC_NspGtkPasswordEntry */ 

#ifdef NspGtkPasswordEntry_Private 
static int init_gtkpasswordentry(NspGtkPasswordEntry *o,NspTypeGtkPasswordEntry *type);
static char *nsp_gtkpasswordentry_type_as_string(void);
static char *nsp_gtkpasswordentry_type_short_string(NspObject *v);
static AttrTab gtkpasswordentry_attrs[];
static NspMethods *gtkpasswordentry_get_methods(void);
/* static int int_gtkpasswordentry_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPasswordEntry_Private */
