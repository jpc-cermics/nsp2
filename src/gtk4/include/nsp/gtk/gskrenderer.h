/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskRenderer
#define NSP_INC_NspGskRenderer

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

/* NspGskRenderer */

#include <nsp/gtk/gobject.h>

/*
 * NspGskRenderer inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGskRenderer ;
typedef NspTypeGObject NspTypeGskRenderer ;

extern int nsp_type_gskrenderer_id;
extern NspTypeGskRenderer *nsp_type_gskrenderer;

/* type instances for gobject */

NspTypeGskRenderer *new_type_gskrenderer(type_mode mode);

/* instance for NspGskRenderer */

NspGskRenderer *new_gskrenderer();

/*
 * Object methods redefined for gskrenderer 
 */

#define NULLGSKRENDERER (NspGskRenderer*) 0


/* from NspGskRendererObj.c */

extern NspGskRenderer *nsp_gskrenderer_object (NspObject *O);
extern int IsGskRendererObj (Stack stack, int i);
extern int IsGskRenderer(NspObject *O);
extern NspGskRenderer *GetGskRendererCopy (Stack stack, int i);
extern NspGskRenderer *GetGskRenderer (Stack stack, int i);

#endif /* NSP_INC_NspGskRenderer */ 

#ifdef NspGskRenderer_Private 
static int init_gskrenderer(NspGskRenderer *o,NspTypeGskRenderer *type);
static char *nsp_gskrenderer_type_as_string(void);
static char *nsp_gskrenderer_type_short_string(NspObject *v);
static AttrTab gskrenderer_attrs[];
static NspMethods *gskrenderer_get_methods(void);
/* static int int_gskrenderer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskRenderer_Private */
