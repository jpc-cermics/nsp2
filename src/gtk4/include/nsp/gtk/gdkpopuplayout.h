/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkPopupLayout
#define NSP_INC_NspGdkPopupLayout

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

/* NspGdkPopupLayout */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkPopupLayout inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkPopupLayout ;
typedef NspTypeGBoxed NspTypeGdkPopupLayout ;

extern int nsp_type_gdkpopuplayout_id;
extern NspTypeGdkPopupLayout *nsp_type_gdkpopuplayout;

/* type instances for gboxed */

NspTypeGdkPopupLayout *new_type_gdkpopuplayout(type_mode mode);

/* instance for NspGdkPopupLayout */

NspGdkPopupLayout *new_gdkpopuplayout();

/*
 * Object methods redefined for gdkpopuplayout 
 */

#define NULLGDKPOPUPLAYOUT (NspGdkPopupLayout*) 0


/* from NspGdkPopupLayoutObj.c */

extern NspGdkPopupLayout *nsp_gdkpopuplayout_object (NspObject *O);
extern int IsGdkPopupLayoutObj (Stack stack, int i);
extern int IsGdkPopupLayout(NspObject *O);
extern NspGdkPopupLayout *GetGdkPopupLayoutCopy (Stack stack, int i);
extern NspGdkPopupLayout *GetGdkPopupLayout (Stack stack, int i);

#endif /* NSP_INC_NspGdkPopupLayout */ 

#ifdef NspGdkPopupLayout_Private 
static int init_gdkpopuplayout(NspGdkPopupLayout *o,NspTypeGdkPopupLayout *type);
static char *nsp_gdkpopuplayout_type_as_string(void);
static char *nsp_gdkpopuplayout_type_short_string(NspObject *v);
static AttrTab gdkpopuplayout_attrs[];
static NspMethods *gdkpopuplayout_get_methods(void);
/* static int int_gdkpopuplayout_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkPopupLayout_Private */
