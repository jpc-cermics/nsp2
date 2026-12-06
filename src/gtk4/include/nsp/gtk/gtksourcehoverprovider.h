/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceHoverProvider
#define NSP_INC_NspGtkSourceHoverProvider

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

/* NspGtkSourceHoverProvider */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceHoverProvider inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceHoverProvider ;
typedef NspTypeGObject NspTypeGtkSourceHoverProvider ;

extern int nsp_type_gtksourcehoverprovider_id;
extern NspTypeGtkSourceHoverProvider *nsp_type_gtksourcehoverprovider;

/* type instances for gobject */

NspTypeGtkSourceHoverProvider *new_type_gtksourcehoverprovider(type_mode mode);

/* instance for NspGtkSourceHoverProvider */

NspGtkSourceHoverProvider *new_gtksourcehoverprovider();

/*
 * Object methods redefined for gtksourcehoverprovider 
 */

#define NULLGTKSOURCEHOVERPROVIDER (NspGtkSourceHoverProvider*) 0


/* from NspGtkSourceHoverProviderObj.c */

extern NspGtkSourceHoverProvider *nsp_gtksourcehoverprovider_object (NspObject *O);
extern int IsGtkSourceHoverProviderObj (Stack stack, int i);
extern int IsGtkSourceHoverProvider(NspObject *O);
extern NspGtkSourceHoverProvider *GetGtkSourceHoverProviderCopy (Stack stack, int i);
extern NspGtkSourceHoverProvider *GetGtkSourceHoverProvider (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceHoverProvider */ 

#ifdef NspGtkSourceHoverProvider_Private 
static int init_gtksourcehoverprovider(NspGtkSourceHoverProvider *o,NspTypeGtkSourceHoverProvider *type);
static char *nsp_gtksourcehoverprovider_type_as_string(void);
static char *nsp_gtksourcehoverprovider_type_short_string(NspObject *v);
static AttrTab gtksourcehoverprovider_attrs[];
static NspMethods *gtksourcehoverprovider_get_methods(void);
/* static int int_gtksourcehoverprovider_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceHoverProvider_Private */
