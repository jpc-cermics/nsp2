/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBoxLayout
#define NSP_INC_NspGtkBoxLayout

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

/* NspGtkBoxLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkBoxLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkBoxLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkBoxLayout ;

extern int nsp_type_gtkboxlayout_id;
extern NspTypeGtkBoxLayout *nsp_type_gtkboxlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkBoxLayout *new_type_gtkboxlayout(type_mode mode);

/* instance for NspGtkBoxLayout */

NspGtkBoxLayout *new_gtkboxlayout();

/*
 * Object methods redefined for gtkboxlayout 
 */

#define NULLGTKBOXLAYOUT (NspGtkBoxLayout*) 0


/* from NspGtkBoxLayoutObj.c */

extern NspGtkBoxLayout *nsp_gtkboxlayout_object (NspObject *O);
extern int IsGtkBoxLayoutObj (Stack stack, int i);
extern int IsGtkBoxLayout(NspObject *O);
extern NspGtkBoxLayout *GetGtkBoxLayoutCopy (Stack stack, int i);
extern NspGtkBoxLayout *GetGtkBoxLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkBoxLayout */ 

#ifdef NspGtkBoxLayout_Private 
static int init_gtkboxlayout(NspGtkBoxLayout *o,NspTypeGtkBoxLayout *type);
static char *nsp_gtkboxlayout_type_as_string(void);
static char *nsp_gtkboxlayout_type_short_string(NspObject *v);
static AttrTab gtkboxlayout_attrs[];
static NspMethods *gtkboxlayout_get_methods(void);
/* static int int_gtkboxlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBoxLayout_Private */
