/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListItem
#define NSP_INC_NspGtkListItem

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

/* NspGtkListItem */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkListItem inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkListItem ;
typedef NspTypeGObject NspTypeGtkListItem ;

extern int nsp_type_gtklistitem_id;
extern NspTypeGtkListItem *nsp_type_gtklistitem;

/* type instances for gobject */

NspTypeGtkListItem *new_type_gtklistitem(type_mode mode);

/* instance for NspGtkListItem */

NspGtkListItem *new_gtklistitem();

/*
 * Object methods redefined for gtklistitem 
 */

#define NULLGTKLISTITEM (NspGtkListItem*) 0


/* from NspGtkListItemObj.c */

extern NspGtkListItem *nsp_gtklistitem_object (NspObject *O);
extern int IsGtkListItemObj (Stack stack, int i);
extern int IsGtkListItem(NspObject *O);
extern NspGtkListItem *GetGtkListItemCopy (Stack stack, int i);
extern NspGtkListItem *GetGtkListItem (Stack stack, int i);

#endif /* NSP_INC_NspGtkListItem */ 

#ifdef NspGtkListItem_Private 
static int init_gtklistitem(NspGtkListItem *o,NspTypeGtkListItem *type);
static char *nsp_gtklistitem_type_as_string(void);
static char *nsp_gtklistitem_type_short_string(NspObject *v);
static AttrTab gtklistitem_attrs[];
static NspMethods *gtklistitem_get_methods(void);
/* static int int_gtklistitem_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListItem_Private */
