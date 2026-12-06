/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkStackPage
#define NSP_INC_NspGtkStackPage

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

/* NspGtkStackPage */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkStackPage inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkStackPage ;
typedef NspTypeGObject NspTypeGtkStackPage ;

extern int nsp_type_gtkstackpage_id;
extern NspTypeGtkStackPage *nsp_type_gtkstackpage;

/* type instances for gobject */

NspTypeGtkStackPage *new_type_gtkstackpage(type_mode mode);

/* instance for NspGtkStackPage */

NspGtkStackPage *new_gtkstackpage();

/*
 * Object methods redefined for gtkstackpage 
 */

#define NULLGTKSTACKPAGE (NspGtkStackPage*) 0


/* from NspGtkStackPageObj.c */

extern NspGtkStackPage *nsp_gtkstackpage_object (NspObject *O);
extern int IsGtkStackPageObj (Stack stack, int i);
extern int IsGtkStackPage(NspObject *O);
extern NspGtkStackPage *GetGtkStackPageCopy (Stack stack, int i);
extern NspGtkStackPage *GetGtkStackPage (Stack stack, int i);

#endif /* NSP_INC_NspGtkStackPage */ 

#ifdef NspGtkStackPage_Private 
static int init_gtkstackpage(NspGtkStackPage *o,NspTypeGtkStackPage *type);
static char *nsp_gtkstackpage_type_as_string(void);
static char *nsp_gtkstackpage_type_short_string(NspObject *v);
static AttrTab gtkstackpage_attrs[];
static NspMethods *gtkstackpage_get_methods(void);
/* static int int_gtkstackpage_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkStackPage_Private */
