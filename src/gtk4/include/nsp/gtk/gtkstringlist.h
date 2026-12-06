/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkStringList
#define NSP_INC_NspGtkStringList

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

/* NspGtkStringList */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkStringList inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkStringList ;
typedef NspTypeGObject NspTypeGtkStringList ;

extern int nsp_type_gtkstringlist_id;
extern NspTypeGtkStringList *nsp_type_gtkstringlist;

/* type instances for gobject */

NspTypeGtkStringList *new_type_gtkstringlist(type_mode mode);

/* instance for NspGtkStringList */

NspGtkStringList *new_gtkstringlist();

/*
 * Object methods redefined for gtkstringlist 
 */

#define NULLGTKSTRINGLIST (NspGtkStringList*) 0


/* from NspGtkStringListObj.c */

extern NspGtkStringList *nsp_gtkstringlist_object (NspObject *O);
extern int IsGtkStringListObj (Stack stack, int i);
extern int IsGtkStringList(NspObject *O);
extern NspGtkStringList *GetGtkStringListCopy (Stack stack, int i);
extern NspGtkStringList *GetGtkStringList (Stack stack, int i);

#endif /* NSP_INC_NspGtkStringList */ 

#ifdef NspGtkStringList_Private 
static int init_gtkstringlist(NspGtkStringList *o,NspTypeGtkStringList *type);
static char *nsp_gtkstringlist_type_as_string(void);
static char *nsp_gtkstringlist_type_short_string(NspObject *v);
static AttrTab gtkstringlist_attrs[];
static NspMethods *gtkstringlist_get_methods(void);
/* static int int_gtkstringlist_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkStringList_Private */
