/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFixedLayout
#define NSP_INC_NspGtkFixedLayout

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

/* NspGtkFixedLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkFixedLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkFixedLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkFixedLayout ;

extern int nsp_type_gtkfixedlayout_id;
extern NspTypeGtkFixedLayout *nsp_type_gtkfixedlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkFixedLayout *new_type_gtkfixedlayout(type_mode mode);

/* instance for NspGtkFixedLayout */

NspGtkFixedLayout *new_gtkfixedlayout();

/*
 * Object methods redefined for gtkfixedlayout 
 */

#define NULLGTKFIXEDLAYOUT (NspGtkFixedLayout*) 0


/* from NspGtkFixedLayoutObj.c */

extern NspGtkFixedLayout *nsp_gtkfixedlayout_object (NspObject *O);
extern int IsGtkFixedLayoutObj (Stack stack, int i);
extern int IsGtkFixedLayout(NspObject *O);
extern NspGtkFixedLayout *GetGtkFixedLayoutCopy (Stack stack, int i);
extern NspGtkFixedLayout *GetGtkFixedLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkFixedLayout */ 

#ifdef NspGtkFixedLayout_Private 
static int init_gtkfixedlayout(NspGtkFixedLayout *o,NspTypeGtkFixedLayout *type);
static char *nsp_gtkfixedlayout_type_as_string(void);
static char *nsp_gtkfixedlayout_type_short_string(NspObject *v);
static AttrTab gtkfixedlayout_attrs[];
static NspMethods *gtkfixedlayout_get_methods(void);
/* static int int_gtkfixedlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFixedLayout_Private */
