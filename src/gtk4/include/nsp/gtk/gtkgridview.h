/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGridView
#define NSP_INC_NspGtkGridView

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

/* NspGtkGridView */

#include <nsp/gtk/gtklistbase.h>

/*
 * NspGtkGridView inherits from GtkListBase
 * just change some type attributes 
 */

typedef NspGtkListBase NspGtkGridView ;
typedef NspTypeGtkListBase NspTypeGtkGridView ;

extern int nsp_type_gtkgridview_id;
extern NspTypeGtkGridView *nsp_type_gtkgridview;

/* type instances for gtklistbase */

NspTypeGtkGridView *new_type_gtkgridview(type_mode mode);

/* instance for NspGtkGridView */

NspGtkGridView *new_gtkgridview();

/*
 * Object methods redefined for gtkgridview 
 */

#define NULLGTKGRIDVIEW (NspGtkGridView*) 0


/* from NspGtkGridViewObj.c */

extern NspGtkGridView *nsp_gtkgridview_object (NspObject *O);
extern int IsGtkGridViewObj (Stack stack, int i);
extern int IsGtkGridView(NspObject *O);
extern NspGtkGridView *GetGtkGridViewCopy (Stack stack, int i);
extern NspGtkGridView *GetGtkGridView (Stack stack, int i);

#endif /* NSP_INC_NspGtkGridView */ 

#ifdef NspGtkGridView_Private 
static int init_gtkgridview(NspGtkGridView *o,NspTypeGtkGridView *type);
static char *nsp_gtkgridview_type_as_string(void);
static char *nsp_gtkgridview_type_short_string(NspObject *v);
static AttrTab gtkgridview_attrs[];
static NspMethods *gtkgridview_get_methods(void);
/* static int int_gtkgridview_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGridView_Private */
