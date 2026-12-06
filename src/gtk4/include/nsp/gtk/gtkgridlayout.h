/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGridLayout
#define NSP_INC_NspGtkGridLayout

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

/* NspGtkGridLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkGridLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkGridLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkGridLayout ;

extern int nsp_type_gtkgridlayout_id;
extern NspTypeGtkGridLayout *nsp_type_gtkgridlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkGridLayout *new_type_gtkgridlayout(type_mode mode);

/* instance for NspGtkGridLayout */

NspGtkGridLayout *new_gtkgridlayout();

/*
 * Object methods redefined for gtkgridlayout 
 */

#define NULLGTKGRIDLAYOUT (NspGtkGridLayout*) 0


/* from NspGtkGridLayoutObj.c */

extern NspGtkGridLayout *nsp_gtkgridlayout_object (NspObject *O);
extern int IsGtkGridLayoutObj (Stack stack, int i);
extern int IsGtkGridLayout(NspObject *O);
extern NspGtkGridLayout *GetGtkGridLayoutCopy (Stack stack, int i);
extern NspGtkGridLayout *GetGtkGridLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkGridLayout */ 

#ifdef NspGtkGridLayout_Private 
static int init_gtkgridlayout(NspGtkGridLayout *o,NspTypeGtkGridLayout *type);
static char *nsp_gtkgridlayout_type_as_string(void);
static char *nsp_gtkgridlayout_type_short_string(NspObject *v);
static AttrTab gtkgridlayout_attrs[];
static NspMethods *gtkgridlayout_get_methods(void);
/* static int int_gtkgridlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGridLayout_Private */
