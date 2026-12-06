/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDirectoryList
#define NSP_INC_NspGtkDirectoryList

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

/* NspGtkDirectoryList */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkDirectoryList inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkDirectoryList ;
typedef NspTypeGObject NspTypeGtkDirectoryList ;

extern int nsp_type_gtkdirectorylist_id;
extern NspTypeGtkDirectoryList *nsp_type_gtkdirectorylist;

/* type instances for gobject */

NspTypeGtkDirectoryList *new_type_gtkdirectorylist(type_mode mode);

/* instance for NspGtkDirectoryList */

NspGtkDirectoryList *new_gtkdirectorylist();

/*
 * Object methods redefined for gtkdirectorylist 
 */

#define NULLGTKDIRECTORYLIST (NspGtkDirectoryList*) 0


/* from NspGtkDirectoryListObj.c */

extern NspGtkDirectoryList *nsp_gtkdirectorylist_object (NspObject *O);
extern int IsGtkDirectoryListObj (Stack stack, int i);
extern int IsGtkDirectoryList(NspObject *O);
extern NspGtkDirectoryList *GetGtkDirectoryListCopy (Stack stack, int i);
extern NspGtkDirectoryList *GetGtkDirectoryList (Stack stack, int i);

#endif /* NSP_INC_NspGtkDirectoryList */ 

#ifdef NspGtkDirectoryList_Private 
static int init_gtkdirectorylist(NspGtkDirectoryList *o,NspTypeGtkDirectoryList *type);
static char *nsp_gtkdirectorylist_type_as_string(void);
static char *nsp_gtkdirectorylist_type_short_string(NspObject *v);
static AttrTab gtkdirectorylist_attrs[];
static NspMethods *gtkdirectorylist_get_methods(void);
/* static int int_gtkdirectorylist_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDirectoryList_Private */
