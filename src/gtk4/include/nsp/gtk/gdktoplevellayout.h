/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkToplevelLayout
#define NSP_INC_NspGdkToplevelLayout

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

/* NspGdkToplevelLayout */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkToplevelLayout inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkToplevelLayout ;
typedef NspTypeGBoxed NspTypeGdkToplevelLayout ;

extern int nsp_type_gdktoplevellayout_id;
extern NspTypeGdkToplevelLayout *nsp_type_gdktoplevellayout;

/* type instances for gboxed */

NspTypeGdkToplevelLayout *new_type_gdktoplevellayout(type_mode mode);

/* instance for NspGdkToplevelLayout */

NspGdkToplevelLayout *new_gdktoplevellayout();

/*
 * Object methods redefined for gdktoplevellayout 
 */

#define NULLGDKTOPLEVELLAYOUT (NspGdkToplevelLayout*) 0


/* from NspGdkToplevelLayoutObj.c */

extern NspGdkToplevelLayout *nsp_gdktoplevellayout_object (NspObject *O);
extern int IsGdkToplevelLayoutObj (Stack stack, int i);
extern int IsGdkToplevelLayout(NspObject *O);
extern NspGdkToplevelLayout *GetGdkToplevelLayoutCopy (Stack stack, int i);
extern NspGdkToplevelLayout *GetGdkToplevelLayout (Stack stack, int i);

#endif /* NSP_INC_NspGdkToplevelLayout */ 

#ifdef NspGdkToplevelLayout_Private 
static int init_gdktoplevellayout(NspGdkToplevelLayout *o,NspTypeGdkToplevelLayout *type);
static char *nsp_gdktoplevellayout_type_as_string(void);
static char *nsp_gdktoplevellayout_type_short_string(NspObject *v);
static AttrTab gdktoplevellayout_attrs[];
static NspMethods *gdktoplevellayout_get_methods(void);
/* static int int_gdktoplevellayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkToplevelLayout_Private */
