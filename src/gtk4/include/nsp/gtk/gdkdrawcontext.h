/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDrawContext
#define NSP_INC_NspGdkDrawContext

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

/* NspGdkDrawContext */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkDrawContext inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkDrawContext ;
typedef NspTypeGObject NspTypeGdkDrawContext ;

extern int nsp_type_gdkdrawcontext_id;
extern NspTypeGdkDrawContext *nsp_type_gdkdrawcontext;

/* type instances for gobject */

NspTypeGdkDrawContext *new_type_gdkdrawcontext(type_mode mode);

/* instance for NspGdkDrawContext */

NspGdkDrawContext *new_gdkdrawcontext();

/*
 * Object methods redefined for gdkdrawcontext 
 */

#define NULLGDKDRAWCONTEXT (NspGdkDrawContext*) 0


/* from NspGdkDrawContextObj.c */

extern NspGdkDrawContext *nsp_gdkdrawcontext_object (NspObject *O);
extern int IsGdkDrawContextObj (Stack stack, int i);
extern int IsGdkDrawContext(NspObject *O);
extern NspGdkDrawContext *GetGdkDrawContextCopy (Stack stack, int i);
extern NspGdkDrawContext *GetGdkDrawContext (Stack stack, int i);

#endif /* NSP_INC_NspGdkDrawContext */ 

#ifdef NspGdkDrawContext_Private 
static int init_gdkdrawcontext(NspGdkDrawContext *o,NspTypeGdkDrawContext *type);
static char *nsp_gdkdrawcontext_type_as_string(void);
static char *nsp_gdkdrawcontext_type_short_string(NspObject *v);
static AttrTab gdkdrawcontext_attrs[];
static NspMethods *gdkdrawcontext_get_methods(void);
/* static int int_gdkdrawcontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDrawContext_Private */
