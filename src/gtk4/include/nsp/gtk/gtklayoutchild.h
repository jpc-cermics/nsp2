/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkLayoutChild
#define NSP_INC_NspGtkLayoutChild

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

/* NspGtkLayoutChild */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkLayoutChild inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkLayoutChild ;
typedef NspTypeGObject NspTypeGtkLayoutChild ;

extern int nsp_type_gtklayoutchild_id;
extern NspTypeGtkLayoutChild *nsp_type_gtklayoutchild;

/* type instances for gobject */

NspTypeGtkLayoutChild *new_type_gtklayoutchild(type_mode mode);

/* instance for NspGtkLayoutChild */

NspGtkLayoutChild *new_gtklayoutchild();

/*
 * Object methods redefined for gtklayoutchild 
 */

#define NULLGTKLAYOUTCHILD (NspGtkLayoutChild*) 0


/* from NspGtkLayoutChildObj.c */

extern NspGtkLayoutChild *nsp_gtklayoutchild_object (NspObject *O);
extern int IsGtkLayoutChildObj (Stack stack, int i);
extern int IsGtkLayoutChild(NspObject *O);
extern NspGtkLayoutChild *GetGtkLayoutChildCopy (Stack stack, int i);
extern NspGtkLayoutChild *GetGtkLayoutChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkLayoutChild */ 

#ifdef NspGtkLayoutChild_Private 
static int init_gtklayoutchild(NspGtkLayoutChild *o,NspTypeGtkLayoutChild *type);
static char *nsp_gtklayoutchild_type_as_string(void);
static char *nsp_gtklayoutchild_type_short_string(NspObject *v);
static AttrTab gtklayoutchild_attrs[];
static NspMethods *gtklayoutchild_get_methods(void);
/* static int int_gtklayoutchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkLayoutChild_Private */
