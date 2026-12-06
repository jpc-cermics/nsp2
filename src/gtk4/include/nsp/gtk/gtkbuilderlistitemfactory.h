/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkBuilderListItemFactory
#define NSP_INC_NspGtkBuilderListItemFactory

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

/* NspGtkBuilderListItemFactory */

#include <nsp/gtk/gtklistitemfactory.h>

/*
 * NspGtkBuilderListItemFactory inherits from GtkListItemFactory
 * just change some type attributes 
 */

typedef NspGtkListItemFactory NspGtkBuilderListItemFactory ;
typedef NspTypeGtkListItemFactory NspTypeGtkBuilderListItemFactory ;

extern int nsp_type_gtkbuilderlistitemfactory_id;
extern NspTypeGtkBuilderListItemFactory *nsp_type_gtkbuilderlistitemfactory;

/* type instances for gtklistitemfactory */

NspTypeGtkBuilderListItemFactory *new_type_gtkbuilderlistitemfactory(type_mode mode);

/* instance for NspGtkBuilderListItemFactory */

NspGtkBuilderListItemFactory *new_gtkbuilderlistitemfactory();

/*
 * Object methods redefined for gtkbuilderlistitemfactory 
 */

#define NULLGTKBUILDERLISTITEMFACTORY (NspGtkBuilderListItemFactory*) 0


/* from NspGtkBuilderListItemFactoryObj.c */

extern NspGtkBuilderListItemFactory *nsp_gtkbuilderlistitemfactory_object (NspObject *O);
extern int IsGtkBuilderListItemFactoryObj (Stack stack, int i);
extern int IsGtkBuilderListItemFactory(NspObject *O);
extern NspGtkBuilderListItemFactory *GetGtkBuilderListItemFactoryCopy (Stack stack, int i);
extern NspGtkBuilderListItemFactory *GetGtkBuilderListItemFactory (Stack stack, int i);

#endif /* NSP_INC_NspGtkBuilderListItemFactory */ 

#ifdef NspGtkBuilderListItemFactory_Private 
static int init_gtkbuilderlistitemfactory(NspGtkBuilderListItemFactory *o,NspTypeGtkBuilderListItemFactory *type);
static char *nsp_gtkbuilderlistitemfactory_type_as_string(void);
static char *nsp_gtkbuilderlistitemfactory_type_short_string(NspObject *v);
static AttrTab gtkbuilderlistitemfactory_attrs[];
static NspMethods *gtkbuilderlistitemfactory_get_methods(void);
/* static int int_gtkbuilderlistitemfactory_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkBuilderListItemFactory_Private */
