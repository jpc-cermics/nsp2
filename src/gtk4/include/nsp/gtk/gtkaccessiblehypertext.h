/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAccessibleHypertext
#define NSP_INC_NspGtkAccessibleHypertext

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

/* NspGtkAccessibleHypertext */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAccessibleHypertext inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAccessibleHypertext ;
typedef NspTypeGObject NspTypeGtkAccessibleHypertext ;

extern int nsp_type_gtkaccessiblehypertext_id;
extern NspTypeGtkAccessibleHypertext *nsp_type_gtkaccessiblehypertext;

/* type instances for gobject */

NspTypeGtkAccessibleHypertext *new_type_gtkaccessiblehypertext(type_mode mode);

/* instance for NspGtkAccessibleHypertext */

NspGtkAccessibleHypertext *new_gtkaccessiblehypertext();

/*
 * Object methods redefined for gtkaccessiblehypertext 
 */

#define NULLGTKACCESSIBLEHYPERTEXT (NspGtkAccessibleHypertext*) 0


/* from NspGtkAccessibleHypertextObj.c */

extern NspGtkAccessibleHypertext *nsp_gtkaccessiblehypertext_object (NspObject *O);
extern int IsGtkAccessibleHypertextObj (Stack stack, int i);
extern int IsGtkAccessibleHypertext(NspObject *O);
extern NspGtkAccessibleHypertext *GetGtkAccessibleHypertextCopy (Stack stack, int i);
extern NspGtkAccessibleHypertext *GetGtkAccessibleHypertext (Stack stack, int i);

#endif /* NSP_INC_NspGtkAccessibleHypertext */ 

#ifdef NspGtkAccessibleHypertext_Private 
static int init_gtkaccessiblehypertext(NspGtkAccessibleHypertext *o,NspTypeGtkAccessibleHypertext *type);
static char *nsp_gtkaccessiblehypertext_type_as_string(void);
static char *nsp_gtkaccessiblehypertext_type_short_string(NspObject *v);
static AttrTab gtkaccessiblehypertext_attrs[];
static NspMethods *gtkaccessiblehypertext_get_methods(void);
/* static int int_gtkaccessiblehypertext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAccessibleHypertext_Private */
