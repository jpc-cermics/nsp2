/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkCairoContext
#define NSP_INC_NspGdkCairoContext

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

/* NspGdkCairoContext */

#include <nsp/gtk/gdkdrawcontext.h>

/*
 * NspGdkCairoContext inherits from GdkDrawContext
 * just change some type attributes 
 */

typedef NspGdkDrawContext NspGdkCairoContext ;
typedef NspTypeGdkDrawContext NspTypeGdkCairoContext ;

extern int nsp_type_gdkcairocontext_id;
extern NspTypeGdkCairoContext *nsp_type_gdkcairocontext;

/* type instances for gdkdrawcontext */

NspTypeGdkCairoContext *new_type_gdkcairocontext(type_mode mode);

/* instance for NspGdkCairoContext */

NspGdkCairoContext *new_gdkcairocontext();

/*
 * Object methods redefined for gdkcairocontext 
 */

#define NULLGDKCAIROCONTEXT (NspGdkCairoContext*) 0


/* from NspGdkCairoContextObj.c */

extern NspGdkCairoContext *nsp_gdkcairocontext_object (NspObject *O);
extern int IsGdkCairoContextObj (Stack stack, int i);
extern int IsGdkCairoContext(NspObject *O);
extern NspGdkCairoContext *GetGdkCairoContextCopy (Stack stack, int i);
extern NspGdkCairoContext *GetGdkCairoContext (Stack stack, int i);

#endif /* NSP_INC_NspGdkCairoContext */ 

#ifdef NspGdkCairoContext_Private 
static int init_gdkcairocontext(NspGdkCairoContext *o,NspTypeGdkCairoContext *type);
static char *nsp_gdkcairocontext_type_as_string(void);
static char *nsp_gdkcairocontext_type_short_string(NspObject *v);
static AttrTab gdkcairocontext_attrs[];
static NspMethods *gdkcairocontext_get_methods(void);
/* static int int_gdkcairocontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkCairoContext_Private */
