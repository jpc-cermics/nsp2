/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGridLayoutChild
#define NSP_INC_NspGtkGridLayoutChild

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

/* NspGtkGridLayoutChild */

#include <nsp/gtk/gtklayoutchild.h>

/*
 * NspGtkGridLayoutChild inherits from GtkLayoutChild
 * just change some type attributes 
 */

typedef NspGtkLayoutChild NspGtkGridLayoutChild ;
typedef NspTypeGtkLayoutChild NspTypeGtkGridLayoutChild ;

extern int nsp_type_gtkgridlayoutchild_id;
extern NspTypeGtkGridLayoutChild *nsp_type_gtkgridlayoutchild;

/* type instances for gtklayoutchild */

NspTypeGtkGridLayoutChild *new_type_gtkgridlayoutchild(type_mode mode);

/* instance for NspGtkGridLayoutChild */

NspGtkGridLayoutChild *new_gtkgridlayoutchild();

/*
 * Object methods redefined for gtkgridlayoutchild 
 */

#define NULLGTKGRIDLAYOUTCHILD (NspGtkGridLayoutChild*) 0


/* from NspGtkGridLayoutChildObj.c */

extern NspGtkGridLayoutChild *nsp_gtkgridlayoutchild_object (NspObject *O);
extern int IsGtkGridLayoutChildObj (Stack stack, int i);
extern int IsGtkGridLayoutChild(NspObject *O);
extern NspGtkGridLayoutChild *GetGtkGridLayoutChildCopy (Stack stack, int i);
extern NspGtkGridLayoutChild *GetGtkGridLayoutChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkGridLayoutChild */ 

#ifdef NspGtkGridLayoutChild_Private 
static int init_gtkgridlayoutchild(NspGtkGridLayoutChild *o,NspTypeGtkGridLayoutChild *type);
static char *nsp_gtkgridlayoutchild_type_as_string(void);
static char *nsp_gtkgridlayoutchild_type_short_string(NspObject *v);
static AttrTab gtkgridlayoutchild_attrs[];
static NspMethods *gtkgridlayoutchild_get_methods(void);
/* static int int_gtkgridlayoutchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGridLayoutChild_Private */
