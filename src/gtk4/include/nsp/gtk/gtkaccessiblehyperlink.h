/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAccessibleHyperlink
#define NSP_INC_NspGtkAccessibleHyperlink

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

/* NspGtkAccessibleHyperlink */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAccessibleHyperlink inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAccessibleHyperlink ;
typedef NspTypeGObject NspTypeGtkAccessibleHyperlink ;

extern int nsp_type_gtkaccessiblehyperlink_id;
extern NspTypeGtkAccessibleHyperlink *nsp_type_gtkaccessiblehyperlink;

/* type instances for gobject */

NspTypeGtkAccessibleHyperlink *new_type_gtkaccessiblehyperlink(type_mode mode);

/* instance for NspGtkAccessibleHyperlink */

NspGtkAccessibleHyperlink *new_gtkaccessiblehyperlink();

/*
 * Object methods redefined for gtkaccessiblehyperlink 
 */

#define NULLGTKACCESSIBLEHYPERLINK (NspGtkAccessibleHyperlink*) 0


/* from NspGtkAccessibleHyperlinkObj.c */

extern NspGtkAccessibleHyperlink *nsp_gtkaccessiblehyperlink_object (NspObject *O);
extern int IsGtkAccessibleHyperlinkObj (Stack stack, int i);
extern int IsGtkAccessibleHyperlink(NspObject *O);
extern NspGtkAccessibleHyperlink *GetGtkAccessibleHyperlinkCopy (Stack stack, int i);
extern NspGtkAccessibleHyperlink *GetGtkAccessibleHyperlink (Stack stack, int i);

#endif /* NSP_INC_NspGtkAccessibleHyperlink */ 

#ifdef NspGtkAccessibleHyperlink_Private 
static int init_gtkaccessiblehyperlink(NspGtkAccessibleHyperlink *o,NspTypeGtkAccessibleHyperlink *type);
static char *nsp_gtkaccessiblehyperlink_type_as_string(void);
static char *nsp_gtkaccessiblehyperlink_type_short_string(NspObject *v);
static AttrTab gtkaccessiblehyperlink_attrs[];
static NspMethods *gtkaccessiblehyperlink_get_methods(void);
/* static int int_gtkaccessiblehyperlink_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAccessibleHyperlink_Private */
