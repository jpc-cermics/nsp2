/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkATContext
#define NSP_INC_NspGtkATContext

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

/* NspGtkATContext */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkATContext inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkATContext ;
typedef NspTypeGObject NspTypeGtkATContext ;

extern int nsp_type_gtkatcontext_id;
extern NspTypeGtkATContext *nsp_type_gtkatcontext;

/* type instances for gobject */

NspTypeGtkATContext *new_type_gtkatcontext(type_mode mode);

/* instance for NspGtkATContext */

NspGtkATContext *new_gtkatcontext();

/*
 * Object methods redefined for gtkatcontext 
 */

#define NULLGTKATCONTEXT (NspGtkATContext*) 0


/* from NspGtkATContextObj.c */

extern NspGtkATContext *nsp_gtkatcontext_object (NspObject *O);
extern int IsGtkATContextObj (Stack stack, int i);
extern int IsGtkATContext(NspObject *O);
extern NspGtkATContext *GetGtkATContextCopy (Stack stack, int i);
extern NspGtkATContext *GetGtkATContext (Stack stack, int i);

#endif /* NSP_INC_NspGtkATContext */ 

#ifdef NspGtkATContext_Private 
static int init_gtkatcontext(NspGtkATContext *o,NspTypeGtkATContext *type);
static char *nsp_gtkatcontext_type_as_string(void);
static char *nsp_gtkatcontext_type_short_string(NspObject *v);
static AttrTab gtkatcontext_attrs[];
static NspMethods *gtkatcontext_get_methods(void);
/* static int int_gtkatcontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkATContext_Private */
