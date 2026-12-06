/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSignalListItemFactory
#define NSP_INC_NspGtkSignalListItemFactory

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

/* NspGtkSignalListItemFactory */

#include <nsp/gtk/gtklistitemfactory.h>

/*
 * NspGtkSignalListItemFactory inherits from GtkListItemFactory
 * just change some type attributes 
 */

typedef NspGtkListItemFactory NspGtkSignalListItemFactory ;
typedef NspTypeGtkListItemFactory NspTypeGtkSignalListItemFactory ;

extern int nsp_type_gtksignallistitemfactory_id;
extern NspTypeGtkSignalListItemFactory *nsp_type_gtksignallistitemfactory;

/* type instances for gtklistitemfactory */

NspTypeGtkSignalListItemFactory *new_type_gtksignallistitemfactory(type_mode mode);

/* instance for NspGtkSignalListItemFactory */

NspGtkSignalListItemFactory *new_gtksignallistitemfactory();

/*
 * Object methods redefined for gtksignallistitemfactory 
 */

#define NULLGTKSIGNALLISTITEMFACTORY (NspGtkSignalListItemFactory*) 0


/* from NspGtkSignalListItemFactoryObj.c */

extern NspGtkSignalListItemFactory *nsp_gtksignallistitemfactory_object (NspObject *O);
extern int IsGtkSignalListItemFactoryObj (Stack stack, int i);
extern int IsGtkSignalListItemFactory(NspObject *O);
extern NspGtkSignalListItemFactory *GetGtkSignalListItemFactoryCopy (Stack stack, int i);
extern NspGtkSignalListItemFactory *GetGtkSignalListItemFactory (Stack stack, int i);

#endif /* NSP_INC_NspGtkSignalListItemFactory */ 

#ifdef NspGtkSignalListItemFactory_Private 
static int init_gtksignallistitemfactory(NspGtkSignalListItemFactory *o,NspTypeGtkSignalListItemFactory *type);
static char *nsp_gtksignallistitemfactory_type_as_string(void);
static char *nsp_gtksignallistitemfactory_type_short_string(NspObject *v);
static AttrTab gtksignallistitemfactory_attrs[];
static NspMethods *gtksignallistitemfactory_get_methods(void);
/* static int int_gtksignallistitemfactory_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSignalListItemFactory_Private */
