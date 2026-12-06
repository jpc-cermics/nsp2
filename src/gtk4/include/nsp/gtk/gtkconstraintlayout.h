/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkConstraintLayout
#define NSP_INC_NspGtkConstraintLayout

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

/* NspGtkConstraintLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkConstraintLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkConstraintLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkConstraintLayout ;

extern int nsp_type_gtkconstraintlayout_id;
extern NspTypeGtkConstraintLayout *nsp_type_gtkconstraintlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkConstraintLayout *new_type_gtkconstraintlayout(type_mode mode);

/* instance for NspGtkConstraintLayout */

NspGtkConstraintLayout *new_gtkconstraintlayout();

/*
 * Object methods redefined for gtkconstraintlayout 
 */

#define NULLGTKCONSTRAINTLAYOUT (NspGtkConstraintLayout*) 0


/* from NspGtkConstraintLayoutObj.c */

extern NspGtkConstraintLayout *nsp_gtkconstraintlayout_object (NspObject *O);
extern int IsGtkConstraintLayoutObj (Stack stack, int i);
extern int IsGtkConstraintLayout(NspObject *O);
extern NspGtkConstraintLayout *GetGtkConstraintLayoutCopy (Stack stack, int i);
extern NspGtkConstraintLayout *GetGtkConstraintLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkConstraintLayout */ 

#ifdef NspGtkConstraintLayout_Private 
static int init_gtkconstraintlayout(NspGtkConstraintLayout *o,NspTypeGtkConstraintLayout *type);
static char *nsp_gtkconstraintlayout_type_as_string(void);
static char *nsp_gtkconstraintlayout_type_short_string(NspObject *v);
static AttrTab gtkconstraintlayout_attrs[];
static NspMethods *gtkconstraintlayout_get_methods(void);
/* static int int_gtkconstraintlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkConstraintLayout_Private */
