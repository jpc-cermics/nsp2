/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskGLRenderer
#define NSP_INC_NspGskGLRenderer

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

/* NspGskGLRenderer */

#include <nsp/gtk/gskrenderer.h>

/*
 * NspGskGLRenderer inherits from GskRenderer
 * just change some type attributes 
 */

typedef NspGskRenderer NspGskGLRenderer ;
typedef NspTypeGskRenderer NspTypeGskGLRenderer ;

extern int nsp_type_gskglrenderer_id;
extern NspTypeGskGLRenderer *nsp_type_gskglrenderer;

/* type instances for gskrenderer */

NspTypeGskGLRenderer *new_type_gskglrenderer(type_mode mode);

/* instance for NspGskGLRenderer */

NspGskGLRenderer *new_gskglrenderer();

/*
 * Object methods redefined for gskglrenderer 
 */

#define NULLGSKGLRENDERER (NspGskGLRenderer*) 0


/* from NspGskGLRendererObj.c */

extern NspGskGLRenderer *nsp_gskglrenderer_object (NspObject *O);
extern int IsGskGLRendererObj (Stack stack, int i);
extern int IsGskGLRenderer(NspObject *O);
extern NspGskGLRenderer *GetGskGLRendererCopy (Stack stack, int i);
extern NspGskGLRenderer *GetGskGLRenderer (Stack stack, int i);

#endif /* NSP_INC_NspGskGLRenderer */ 

#ifdef NspGskGLRenderer_Private 
static int init_gskglrenderer(NspGskGLRenderer *o,NspTypeGskGLRenderer *type);
static char *nsp_gskglrenderer_type_as_string(void);
static char *nsp_gskglrenderer_type_short_string(NspObject *v);
static AttrTab gskglrenderer_attrs[];
static NspMethods *gskglrenderer_get_methods(void);
/* static int int_gskglrenderer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskGLRenderer_Private */
