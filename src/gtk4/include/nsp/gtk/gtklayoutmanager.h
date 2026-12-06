/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkLayoutManager
#define NSP_INC_NspGtkLayoutManager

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

/* NspGtkLayoutManager */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkLayoutManager inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkLayoutManager ;
typedef NspTypeGObject NspTypeGtkLayoutManager ;

extern int nsp_type_gtklayoutmanager_id;
extern NspTypeGtkLayoutManager *nsp_type_gtklayoutmanager;

/* type instances for gobject */

NspTypeGtkLayoutManager *new_type_gtklayoutmanager(type_mode mode);

/* instance for NspGtkLayoutManager */

NspGtkLayoutManager *new_gtklayoutmanager();

/*
 * Object methods redefined for gtklayoutmanager 
 */

#define NULLGTKLAYOUTMANAGER (NspGtkLayoutManager*) 0


/* from NspGtkLayoutManagerObj.c */

extern NspGtkLayoutManager *nsp_gtklayoutmanager_object (NspObject *O);
extern int IsGtkLayoutManagerObj (Stack stack, int i);
extern int IsGtkLayoutManager(NspObject *O);
extern NspGtkLayoutManager *GetGtkLayoutManagerCopy (Stack stack, int i);
extern NspGtkLayoutManager *GetGtkLayoutManager (Stack stack, int i);

#endif /* NSP_INC_NspGtkLayoutManager */ 

#ifdef NspGtkLayoutManager_Private 
static int init_gtklayoutmanager(NspGtkLayoutManager *o,NspTypeGtkLayoutManager *type);
static char *nsp_gtklayoutmanager_type_as_string(void);
static char *nsp_gtklayoutmanager_type_short_string(NspObject *v);
static AttrTab gtklayoutmanager_attrs[];
static NspMethods *gtklayoutmanager_get_methods(void);
/* static int int_gtklayoutmanager_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkLayoutManager_Private */
