/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkOverlayLayout
#define NSP_INC_NspGtkOverlayLayout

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

/* NspGtkOverlayLayout */

#include <nsp/gtk/gtklayoutmanager.h>

/*
 * NspGtkOverlayLayout inherits from GtkLayoutManager
 * just change some type attributes 
 */

typedef NspGtkLayoutManager NspGtkOverlayLayout ;
typedef NspTypeGtkLayoutManager NspTypeGtkOverlayLayout ;

extern int nsp_type_gtkoverlaylayout_id;
extern NspTypeGtkOverlayLayout *nsp_type_gtkoverlaylayout;

/* type instances for gtklayoutmanager */

NspTypeGtkOverlayLayout *new_type_gtkoverlaylayout(type_mode mode);

/* instance for NspGtkOverlayLayout */

NspGtkOverlayLayout *new_gtkoverlaylayout();

/*
 * Object methods redefined for gtkoverlaylayout 
 */

#define NULLGTKOVERLAYLAYOUT (NspGtkOverlayLayout*) 0


/* from NspGtkOverlayLayoutObj.c */

extern NspGtkOverlayLayout *nsp_gtkoverlaylayout_object (NspObject *O);
extern int IsGtkOverlayLayoutObj (Stack stack, int i);
extern int IsGtkOverlayLayout(NspObject *O);
extern NspGtkOverlayLayout *GetGtkOverlayLayoutCopy (Stack stack, int i);
extern NspGtkOverlayLayout *GetGtkOverlayLayout (Stack stack, int i);

#endif /* NSP_INC_NspGtkOverlayLayout */ 

#ifdef NspGtkOverlayLayout_Private 
static int init_gtkoverlaylayout(NspGtkOverlayLayout *o,NspTypeGtkOverlayLayout *type);
static char *nsp_gtkoverlaylayout_type_as_string(void);
static char *nsp_gtkoverlaylayout_type_short_string(NspObject *v);
static AttrTab gtkoverlaylayout_attrs[];
static NspMethods *gtkoverlaylayout_get_methods(void);
/* static int int_gtkoverlaylayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkOverlayLayout_Private */
