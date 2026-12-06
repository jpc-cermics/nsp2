/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkConstraintLayoutChild
#define NSP_INC_NspGtkConstraintLayoutChild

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

/* NspGtkConstraintLayoutChild */

#include <nsp/gtk/gtklayoutchild.h>

/*
 * NspGtkConstraintLayoutChild inherits from GtkLayoutChild
 * just change some type attributes 
 */

typedef NspGtkLayoutChild NspGtkConstraintLayoutChild ;
typedef NspTypeGtkLayoutChild NspTypeGtkConstraintLayoutChild ;

extern int nsp_type_gtkconstraintlayoutchild_id;
extern NspTypeGtkConstraintLayoutChild *nsp_type_gtkconstraintlayoutchild;

/* type instances for gtklayoutchild */

NspTypeGtkConstraintLayoutChild *new_type_gtkconstraintlayoutchild(type_mode mode);

/* instance for NspGtkConstraintLayoutChild */

NspGtkConstraintLayoutChild *new_gtkconstraintlayoutchild();

/*
 * Object methods redefined for gtkconstraintlayoutchild 
 */

#define NULLGTKCONSTRAINTLAYOUTCHILD (NspGtkConstraintLayoutChild*) 0


/* from NspGtkConstraintLayoutChildObj.c */

extern NspGtkConstraintLayoutChild *nsp_gtkconstraintlayoutchild_object (NspObject *O);
extern int IsGtkConstraintLayoutChildObj (Stack stack, int i);
extern int IsGtkConstraintLayoutChild(NspObject *O);
extern NspGtkConstraintLayoutChild *GetGtkConstraintLayoutChildCopy (Stack stack, int i);
extern NspGtkConstraintLayoutChild *GetGtkConstraintLayoutChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkConstraintLayoutChild */ 

#ifdef NspGtkConstraintLayoutChild_Private 
static int init_gtkconstraintlayoutchild(NspGtkConstraintLayoutChild *o,NspTypeGtkConstraintLayoutChild *type);
static char *nsp_gtkconstraintlayoutchild_type_as_string(void);
static char *nsp_gtkconstraintlayoutchild_type_short_string(NspObject *v);
static AttrTab gtkconstraintlayoutchild_attrs[];
static NspMethods *gtkconstraintlayoutchild_get_methods(void);
/* static int int_gtkconstraintlayoutchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkConstraintLayoutChild_Private */
