/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceAnnotationProvider
#define NSP_INC_NspGtkSourceAnnotationProvider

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

/* NspGtkSourceAnnotationProvider */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceAnnotationProvider inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceAnnotationProvider ;
typedef NspTypeGObject NspTypeGtkSourceAnnotationProvider ;

extern int nsp_type_gtksourceannotationprovider_id;
extern NspTypeGtkSourceAnnotationProvider *nsp_type_gtksourceannotationprovider;

/* type instances for gobject */

NspTypeGtkSourceAnnotationProvider *new_type_gtksourceannotationprovider(type_mode mode);

/* instance for NspGtkSourceAnnotationProvider */

NspGtkSourceAnnotationProvider *new_gtksourceannotationprovider();

/*
 * Object methods redefined for gtksourceannotationprovider 
 */

#define NULLGTKSOURCEANNOTATIONPROVIDER (NspGtkSourceAnnotationProvider*) 0


/* from NspGtkSourceAnnotationProviderObj.c */

extern NspGtkSourceAnnotationProvider *nsp_gtksourceannotationprovider_object (NspObject *O);
extern int IsGtkSourceAnnotationProviderObj (Stack stack, int i);
extern int IsGtkSourceAnnotationProvider(NspObject *O);
extern NspGtkSourceAnnotationProvider *GetGtkSourceAnnotationProviderCopy (Stack stack, int i);
extern NspGtkSourceAnnotationProvider *GetGtkSourceAnnotationProvider (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceAnnotationProvider */ 

#ifdef NspGtkSourceAnnotationProvider_Private 
static int init_gtksourceannotationprovider(NspGtkSourceAnnotationProvider *o,NspTypeGtkSourceAnnotationProvider *type);
static char *nsp_gtksourceannotationprovider_type_as_string(void);
static char *nsp_gtksourceannotationprovider_type_short_string(NspObject *v);
static AttrTab gtksourceannotationprovider_attrs[];
static NspMethods *gtksourceannotationprovider_get_methods(void);
/* static int int_gtksourceannotationprovider_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceAnnotationProvider_Private */
