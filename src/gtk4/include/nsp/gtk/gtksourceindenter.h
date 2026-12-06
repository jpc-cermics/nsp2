/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceIndenter
#define NSP_INC_NspGtkSourceIndenter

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

/* NspGtkSourceIndenter */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceIndenter inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceIndenter ;
typedef NspTypeGObject NspTypeGtkSourceIndenter ;

extern int nsp_type_gtksourceindenter_id;
extern NspTypeGtkSourceIndenter *nsp_type_gtksourceindenter;

/* type instances for gobject */

NspTypeGtkSourceIndenter *new_type_gtksourceindenter(type_mode mode);

/* instance for NspGtkSourceIndenter */

NspGtkSourceIndenter *new_gtksourceindenter();

/*
 * Object methods redefined for gtksourceindenter 
 */

#define NULLGTKSOURCEINDENTER (NspGtkSourceIndenter*) 0


/* from NspGtkSourceIndenterObj.c */

extern NspGtkSourceIndenter *nsp_gtksourceindenter_object (NspObject *O);
extern int IsGtkSourceIndenterObj (Stack stack, int i);
extern int IsGtkSourceIndenter(NspObject *O);
extern NspGtkSourceIndenter *GetGtkSourceIndenterCopy (Stack stack, int i);
extern NspGtkSourceIndenter *GetGtkSourceIndenter (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceIndenter */ 

#ifdef NspGtkSourceIndenter_Private 
static int init_gtksourceindenter(NspGtkSourceIndenter *o,NspTypeGtkSourceIndenter *type);
static char *nsp_gtksourceindenter_type_as_string(void);
static char *nsp_gtksourceindenter_type_short_string(NspObject *v);
static AttrTab gtksourceindenter_attrs[];
static NspMethods *gtksourceindenter_get_methods(void);
/* static int int_gtksourceindenter_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceIndenter_Private */
