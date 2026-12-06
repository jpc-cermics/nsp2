/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListView
#define NSP_INC_NspGtkListView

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

/* NspGtkListView */

#include <nsp/gtk/gtklistbase.h>

/*
 * NspGtkListView inherits from GtkListBase
 * just change some type attributes 
 */

typedef NspGtkListBase NspGtkListView ;
typedef NspTypeGtkListBase NspTypeGtkListView ;

extern int nsp_type_gtklistview_id;
extern NspTypeGtkListView *nsp_type_gtklistview;

/* type instances for gtklistbase */

NspTypeGtkListView *new_type_gtklistview(type_mode mode);

/* instance for NspGtkListView */

NspGtkListView *new_gtklistview();

/*
 * Object methods redefined for gtklistview 
 */

#define NULLGTKLISTVIEW (NspGtkListView*) 0


/* from NspGtkListViewObj.c */

extern NspGtkListView *nsp_gtklistview_object (NspObject *O);
extern int IsGtkListViewObj (Stack stack, int i);
extern int IsGtkListView(NspObject *O);
extern NspGtkListView *GetGtkListViewCopy (Stack stack, int i);
extern NspGtkListView *GetGtkListView (Stack stack, int i);

#endif /* NSP_INC_NspGtkListView */ 

#ifdef NspGtkListView_Private 
static int init_gtklistview(NspGtkListView *o,NspTypeGtkListView *type);
static char *nsp_gtklistview_type_as_string(void);
static char *nsp_gtklistview_type_short_string(NspObject *v);
static AttrTab gtklistview_attrs[];
static NspMethods *gtklistview_get_methods(void);
/* static int int_gtklistview_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListView_Private */
