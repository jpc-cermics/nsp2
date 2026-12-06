/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAccessibleList
#define NSP_INC_NspGtkAccessibleList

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

/* NspGtkAccessibleList */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkAccessibleList inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkAccessibleList ;
typedef NspTypeGBoxed NspTypeGtkAccessibleList ;

extern int nsp_type_gtkaccessiblelist_id;
extern NspTypeGtkAccessibleList *nsp_type_gtkaccessiblelist;

/* type instances for gboxed */

NspTypeGtkAccessibleList *new_type_gtkaccessiblelist(type_mode mode);

/* instance for NspGtkAccessibleList */

NspGtkAccessibleList *new_gtkaccessiblelist();

/*
 * Object methods redefined for gtkaccessiblelist 
 */

#define NULLGTKACCESSIBLELIST (NspGtkAccessibleList*) 0


/* from NspGtkAccessibleListObj.c */

extern NspGtkAccessibleList *nsp_gtkaccessiblelist_object (NspObject *O);
extern int IsGtkAccessibleListObj (Stack stack, int i);
extern int IsGtkAccessibleList(NspObject *O);
extern NspGtkAccessibleList *GetGtkAccessibleListCopy (Stack stack, int i);
extern NspGtkAccessibleList *GetGtkAccessibleList (Stack stack, int i);

#endif /* NSP_INC_NspGtkAccessibleList */ 

#ifdef NspGtkAccessibleList_Private 
static int init_gtkaccessiblelist(NspGtkAccessibleList *o,NspTypeGtkAccessibleList *type);
static char *nsp_gtkaccessiblelist_type_as_string(void);
static char *nsp_gtkaccessiblelist_type_short_string(NspObject *v);
static AttrTab gtkaccessiblelist_attrs[];
static NspMethods *gtkaccessiblelist_get_methods(void);
/* static int int_gtkaccessiblelist_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAccessibleList_Private */
