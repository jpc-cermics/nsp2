/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceHoverContext
#define NSP_INC_NspGtkSourceHoverContext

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

/* NspGtkSourceHoverContext */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceHoverContext inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceHoverContext ;
typedef NspTypeGObject NspTypeGtkSourceHoverContext ;

extern int nsp_type_gtksourcehovercontext_id;
extern NspTypeGtkSourceHoverContext *nsp_type_gtksourcehovercontext;

/* type instances for gobject */

NspTypeGtkSourceHoverContext *new_type_gtksourcehovercontext(type_mode mode);

/* instance for NspGtkSourceHoverContext */

NspGtkSourceHoverContext *new_gtksourcehovercontext();

/*
 * Object methods redefined for gtksourcehovercontext 
 */

#define NULLGTKSOURCEHOVERCONTEXT (NspGtkSourceHoverContext*) 0


/* from NspGtkSourceHoverContextObj.c */

extern NspGtkSourceHoverContext *nsp_gtksourcehovercontext_object (NspObject *O);
extern int IsGtkSourceHoverContextObj (Stack stack, int i);
extern int IsGtkSourceHoverContext(NspObject *O);
extern NspGtkSourceHoverContext *GetGtkSourceHoverContextCopy (Stack stack, int i);
extern NspGtkSourceHoverContext *GetGtkSourceHoverContext (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceHoverContext */ 

#ifdef NspGtkSourceHoverContext_Private 
static int init_gtksourcehovercontext(NspGtkSourceHoverContext *o,NspTypeGtkSourceHoverContext *type);
static char *nsp_gtksourcehovercontext_type_as_string(void);
static char *nsp_gtksourcehovercontext_type_short_string(NspObject *v);
static AttrTab gtksourcehovercontext_attrs[];
static NspMethods *gtksourcehovercontext_get_methods(void);
/* static int int_gtksourcehovercontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceHoverContext_Private */
