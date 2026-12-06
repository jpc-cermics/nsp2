/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCustomLayout
#define NSP_INC_NspGtkCustomLayout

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

/* NspGtkCustomLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkCustomLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkCustomLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkCustomLayout ;

extern int nsp_type_gtkcustomlayout_id;
extern NspTypeGtkCustomLayout *nsp_type_gtkcustomlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkCustomLayout *new_type_gtkcustomlayout(type_mode mode);

/* instance for NspGtkCustomLayout */

NspGtkCustomLayout *new_gtkcustomlayout();

/*
 * Object methods redefined for gtkcustomlayout 
 */

#define NULLGTKCUSTOMLAYOUT (NspGtkCustomLayout*) 0


/* from NspGtkCustomLayoutObj.c */

extern NspGtkCustomLayout *nsp_gtkcustomlayout_object (NspObject *O);
extern int IsGtkCustomLayoutObj (Stack stack, int i);
extern int IsGtkCustomLayout(NspObject *O);
extern NspGtkCustomLayout *GetGtkCustomLayoutCopy (Stack stack, int i);
extern NspGtkCustomLayout *GetGtkCustomLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkCustomLayout */ 

#ifdef NspGtkCustomLayout_Private 
static int init_gtkcustomlayout(NspGtkCustomLayout *o,NspTypeGtkCustomLayout *type);
static char *nsp_gtkcustomlayout_type_as_string(void);
static char *nsp_gtkcustomlayout_type_short_string(NspObject *v);
static AttrTab gtkcustomlayout_attrs[];
static NspMethods *gtkcustomlayout_get_methods(void);
/* static int int_gtkcustomlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCustomLayout_Private */
