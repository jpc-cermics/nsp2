/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskCairoRenderer
#define NSP_INC_NspGskCairoRenderer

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

/* NspGskCairoRenderer */

#include <nsp/gtk/gskrenderer.h>

/*
 * NspGskCairoRenderer inherits from GskRenderer
 * just change some type attributes 
 */

typedef NspGskRenderer NspGskCairoRenderer ;
typedef NspTypeGskRenderer NspTypeGskCairoRenderer ;

extern int nsp_type_gskcairorenderer_id;
extern NspTypeGskCairoRenderer *nsp_type_gskcairorenderer;

/* type instances for gskrenderer */

NspTypeGskCairoRenderer *new_type_gskcairorenderer(type_mode mode);

/* instance for NspGskCairoRenderer */

NspGskCairoRenderer *new_gskcairorenderer();

/*
 * Object methods redefined for gskcairorenderer 
 */

#define NULLGSKCAIRORENDERER (NspGskCairoRenderer*) 0


/* from NspGskCairoRendererObj.c */

extern NspGskCairoRenderer *nsp_gskcairorenderer_object (NspObject *O);
extern int IsGskCairoRendererObj (Stack stack, int i);
extern int IsGskCairoRenderer(NspObject *O);
extern NspGskCairoRenderer *GetGskCairoRendererCopy (Stack stack, int i);
extern NspGskCairoRenderer *GetGskCairoRenderer (Stack stack, int i);

#endif /* NSP_INC_NspGskCairoRenderer */ 

#ifdef NspGskCairoRenderer_Private 
static int init_gskcairorenderer(NspGskCairoRenderer *o,NspTypeGskCairoRenderer *type);
static char *nsp_gskcairorenderer_type_as_string(void);
static char *nsp_gskcairorenderer_type_short_string(NspObject *v);
static AttrTab gskcairorenderer_attrs[];
static NspMethods *gskcairorenderer_get_methods(void);
/* static int int_gskcairorenderer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskCairoRenderer_Private */
