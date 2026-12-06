/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFixedLayoutChild
#define NSP_INC_NspGtkFixedLayoutChild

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

/* NspGtkFixedLayoutChild */

#include <nsp/gtk/gtklayoutchild.h>

/*
 * NspGtkFixedLayoutChild inherits from GtkLayoutChild
 * just change some type attributes 
 */

typedef NspGtkLayoutChild NspGtkFixedLayoutChild ;
typedef NspTypeGtkLayoutChild NspTypeGtkFixedLayoutChild ;

extern int nsp_type_gtkfixedlayoutchild_id;
extern NspTypeGtkFixedLayoutChild *nsp_type_gtkfixedlayoutchild;

/* type instances for gtklayoutchild */

NspTypeGtkFixedLayoutChild *new_type_gtkfixedlayoutchild(type_mode mode);

/* instance for NspGtkFixedLayoutChild */

NspGtkFixedLayoutChild *new_gtkfixedlayoutchild();

/*
 * Object methods redefined for gtkfixedlayoutchild 
 */

#define NULLGTKFIXEDLAYOUTCHILD (NspGtkFixedLayoutChild*) 0


/* from NspGtkFixedLayoutChildObj.c */

extern NspGtkFixedLayoutChild *nsp_gtkfixedlayoutchild_object (NspObject *O);
extern int IsGtkFixedLayoutChildObj (Stack stack, int i);
extern int IsGtkFixedLayoutChild(NspObject *O);
extern NspGtkFixedLayoutChild *GetGtkFixedLayoutChildCopy (Stack stack, int i);
extern NspGtkFixedLayoutChild *GetGtkFixedLayoutChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkFixedLayoutChild */ 

#ifdef NspGtkFixedLayoutChild_Private 
static int init_gtkfixedlayoutchild(NspGtkFixedLayoutChild *o,NspTypeGtkFixedLayoutChild *type);
static char *nsp_gtkfixedlayoutchild_type_as_string(void);
static char *nsp_gtkfixedlayoutchild_type_short_string(NspObject *v);
static AttrTab gtkfixedlayoutchild_attrs[];
static NspMethods *gtkfixedlayoutchild_get_methods(void);
/* static int int_gtkfixedlayoutchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFixedLayoutChild_Private */
