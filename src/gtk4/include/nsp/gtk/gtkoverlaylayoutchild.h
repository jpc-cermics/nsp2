/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkOverlayLayoutChild
#define NSP_INC_NspGtkOverlayLayoutChild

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

/* NspGtkOverlayLayoutChild */

#include <nsp/gtk/gtklayoutchild.h>

/*
 * NspGtkOverlayLayoutChild inherits from GtkLayoutChild
 * just change some type attributes 
 */

typedef NspGtkLayoutChild NspGtkOverlayLayoutChild ;
typedef NspTypeGtkLayoutChild NspTypeGtkOverlayLayoutChild ;

extern int nsp_type_gtkoverlaylayoutchild_id;
extern NspTypeGtkOverlayLayoutChild *nsp_type_gtkoverlaylayoutchild;

/* type instances for gtklayoutchild */

NspTypeGtkOverlayLayoutChild *new_type_gtkoverlaylayoutchild(type_mode mode);

/* instance for NspGtkOverlayLayoutChild */

NspGtkOverlayLayoutChild *new_gtkoverlaylayoutchild();

/*
 * Object methods redefined for gtkoverlaylayoutchild 
 */

#define NULLGTKOVERLAYLAYOUTCHILD (NspGtkOverlayLayoutChild*) 0


/* from NspGtkOverlayLayoutChildObj.c */

extern NspGtkOverlayLayoutChild *nsp_gtkoverlaylayoutchild_object (NspObject *O);
extern int IsGtkOverlayLayoutChildObj (Stack stack, int i);
extern int IsGtkOverlayLayoutChild(NspObject *O);
extern NspGtkOverlayLayoutChild *GetGtkOverlayLayoutChildCopy (Stack stack, int i);
extern NspGtkOverlayLayoutChild *GetGtkOverlayLayoutChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkOverlayLayoutChild */ 

#ifdef NspGtkOverlayLayoutChild_Private 
static int init_gtkoverlaylayoutchild(NspGtkOverlayLayoutChild *o,NspTypeGtkOverlayLayoutChild *type);
static char *nsp_gtkoverlaylayoutchild_type_as_string(void);
static char *nsp_gtkoverlaylayoutchild_type_short_string(NspObject *v);
static AttrTab gtkoverlaylayoutchild_attrs[];
static NspMethods *gtkoverlaylayoutchild_get_methods(void);
/* static int int_gtkoverlaylayoutchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkOverlayLayoutChild_Private */
