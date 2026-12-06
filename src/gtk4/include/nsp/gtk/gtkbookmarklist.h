/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBookmarkList
#define NSP_INC_NspGtkBookmarkList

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

/* NspGtkBookmarkList */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkBookmarkList inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkBookmarkList ;
typedef NspTypeGObject NspTypeGtkBookmarkList ;

extern int nsp_type_gtkbookmarklist_id;
extern NspTypeGtkBookmarkList *nsp_type_gtkbookmarklist;

/* type instances for gobject */

NspTypeGtkBookmarkList *new_type_gtkbookmarklist(type_mode mode);

/* instance for NspGtkBookmarkList */

NspGtkBookmarkList *new_gtkbookmarklist();

/*
 * Object methods redefined for gtkbookmarklist 
 */

#define NULLGTKBOOKMARKLIST (NspGtkBookmarkList*) 0


/* from NspGtkBookmarkListObj.c */

extern NspGtkBookmarkList *nsp_gtkbookmarklist_object (NspObject *O);
extern int IsGtkBookmarkListObj (Stack stack, int i);
extern int IsGtkBookmarkList(NspObject *O);
extern NspGtkBookmarkList *GetGtkBookmarkListCopy (Stack stack, int i);
extern NspGtkBookmarkList *GetGtkBookmarkList (Stack stack, int i);

#endif /* NSP_INC_NspGtkBookmarkList */ 

#ifdef NspGtkBookmarkList_Private 
static int init_gtkbookmarklist(NspGtkBookmarkList *o,NspTypeGtkBookmarkList *type);
static char *nsp_gtkbookmarklist_type_as_string(void);
static char *nsp_gtkbookmarklist_type_short_string(NspObject *v);
static AttrTab gtkbookmarklist_attrs[];
static NspMethods *gtkbookmarklist_get_methods(void);
/* static int int_gtkbookmarklist_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBookmarkList_Private */
