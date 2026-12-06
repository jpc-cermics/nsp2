/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListItemFactory
#define NSP_INC_NspGtkListItemFactory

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

/* NspGtkListItemFactory */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkListItemFactory inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkListItemFactory ;
typedef NspTypeGObject NspTypeGtkListItemFactory ;

extern int nsp_type_gtklistitemfactory_id;
extern NspTypeGtkListItemFactory *nsp_type_gtklistitemfactory;

/* type instances for gobject */

NspTypeGtkListItemFactory *new_type_gtklistitemfactory(type_mode mode);

/* instance for NspGtkListItemFactory */

NspGtkListItemFactory *new_gtklistitemfactory();

/*
 * Object methods redefined for gtklistitemfactory 
 */

#define NULLGTKLISTITEMFACTORY (NspGtkListItemFactory*) 0


/* from NspGtkListItemFactoryObj.c */

extern NspGtkListItemFactory *nsp_gtklistitemfactory_object (NspObject *O);
extern int IsGtkListItemFactoryObj (Stack stack, int i);
extern int IsGtkListItemFactory(NspObject *O);
extern NspGtkListItemFactory *GetGtkListItemFactoryCopy (Stack stack, int i);
extern NspGtkListItemFactory *GetGtkListItemFactory (Stack stack, int i);

#endif /* NSP_INC_NspGtkListItemFactory */ 

#ifdef NspGtkListItemFactory_Private 
static int init_gtklistitemfactory(NspGtkListItemFactory *o,NspTypeGtkListItemFactory *type);
static char *nsp_gtklistitemfactory_type_as_string(void);
static char *nsp_gtklistitemfactory_type_short_string(NspObject *v);
static AttrTab gtklistitemfactory_attrs[];
static NspMethods *gtklistitemfactory_get_methods(void);
/* static int int_gtklistitemfactory_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListItemFactory_Private */
