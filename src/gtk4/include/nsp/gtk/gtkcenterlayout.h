/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkCenterLayout
#define NSP_INC_NspGtkCenterLayout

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

/* NspGtkCenterLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkCenterLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkCenterLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkCenterLayout ;

extern int nsp_type_gtkcenterlayout_id;
extern NspTypeGtkCenterLayout *nsp_type_gtkcenterlayout;

/* type instances for gtklayoutmanager */

NspTypeGtkCenterLayout *new_type_gtkcenterlayout(type_mode mode);

/* instance for NspGtkCenterLayout */

NspGtkCenterLayout *new_gtkcenterlayout();

/*
 * Object methods redefined for gtkcenterlayout 
 */

#define NULLGTKCENTERLAYOUT (NspGtkCenterLayout*) 0


/* from NspGtkCenterLayoutObj.c */

extern NspGtkCenterLayout *nsp_gtkcenterlayout_object (NspObject *O);
extern int IsGtkCenterLayoutObj (Stack stack, int i);
extern int IsGtkCenterLayout(NspObject *O);
extern NspGtkCenterLayout *GetGtkCenterLayoutCopy (Stack stack, int i);
extern NspGtkCenterLayout *GetGtkCenterLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkCenterLayout */ 

#ifdef NspGtkCenterLayout_Private 
static int init_gtkcenterlayout(NspGtkCenterLayout *o,NspTypeGtkCenterLayout *type);
static char *nsp_gtkcenterlayout_type_as_string(void);
static char *nsp_gtkcenterlayout_type_short_string(NspObject *v);
static AttrTab gtkcenterlayout_attrs[];
static NspMethods *gtkcenterlayout_get_methods(void);
/* static int int_gtkcenterlayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkCenterLayout_Private */
