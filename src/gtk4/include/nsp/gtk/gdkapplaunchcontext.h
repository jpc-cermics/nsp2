/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkAppLaunchContext
#define NSP_INC_NspGdkAppLaunchContext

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

/* NspGdkAppLaunchContext */

#include <nsp/gtk/gapplaunchcontext.h>

/*
 * NspGdkAppLaunchContext inherits from GAppLaunchContext
 * just change some type attributes 
 */

typedef NspGAppLaunchContext NspGdkAppLaunchContext ;
typedef NspTypeGAppLaunchContext NspTypeGdkAppLaunchContext ;

extern int nsp_type_gdkapplaunchcontext_id;
extern NspTypeGdkAppLaunchContext *nsp_type_gdkapplaunchcontext;

/* type instances for gapplaunchcontext */

NspTypeGdkAppLaunchContext *new_type_gdkapplaunchcontext(type_mode mode);

/* instance for NspGdkAppLaunchContext */

NspGdkAppLaunchContext *new_gdkapplaunchcontext();

/*
 * Object methods redefined for gdkapplaunchcontext 
 */

#define NULLGDKAPPLAUNCHCONTEXT (NspGdkAppLaunchContext*) 0


/* from NspGdkAppLaunchContextObj.c */

extern NspGdkAppLaunchContext *nsp_gdkapplaunchcontext_object (NspObject *O);
extern int IsGdkAppLaunchContextObj (Stack stack, int i);
extern int IsGdkAppLaunchContext(NspObject *O);
extern NspGdkAppLaunchContext *GetGdkAppLaunchContextCopy (Stack stack, int i);
extern NspGdkAppLaunchContext *GetGdkAppLaunchContext (Stack stack, int i);

#endif /* NSP_INC_NspGdkAppLaunchContext */ 

#ifdef NspGdkAppLaunchContext_Private 
static int init_gdkapplaunchcontext(NspGdkAppLaunchContext *o,NspTypeGdkAppLaunchContext *type);
static char *nsp_gdkapplaunchcontext_type_as_string(void);
static char *nsp_gdkapplaunchcontext_type_short_string(NspObject *v);
static AttrTab gdkapplaunchcontext_attrs[];
static NspMethods *gdkapplaunchcontext_get_methods(void);
/* static int int_gdkapplaunchcontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkAppLaunchContext_Private */
