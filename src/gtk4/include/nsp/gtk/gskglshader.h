/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskGLShader
#define NSP_INC_NspGskGLShader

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

/* NspGskGLShader */

#include <nsp/gtk/gobject.h>

/*
 * NspGskGLShader inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGskGLShader ;
typedef NspTypeGObject NspTypeGskGLShader ;

extern int nsp_type_gskglshader_id;
extern NspTypeGskGLShader *nsp_type_gskglshader;

/* type instances for gobject */

NspTypeGskGLShader *new_type_gskglshader(type_mode mode);

/* instance for NspGskGLShader */

NspGskGLShader *new_gskglshader();

/*
 * Object methods redefined for gskglshader 
 */

#define NULLGSKGLSHADER (NspGskGLShader*) 0


/* from NspGskGLShaderObj.c */

extern NspGskGLShader *nsp_gskglshader_object (NspObject *O);
extern int IsGskGLShaderObj (Stack stack, int i);
extern int IsGskGLShader(NspObject *O);
extern NspGskGLShader *GetGskGLShaderCopy (Stack stack, int i);
extern NspGskGLShader *GetGskGLShader (Stack stack, int i);

#endif /* NSP_INC_NspGskGLShader */ 

#ifdef NspGskGLShader_Private 
static int init_gskglshader(NspGskGLShader *o,NspTypeGskGLShader *type);
static char *nsp_gskglshader_type_as_string(void);
static char *nsp_gskglshader_type_short_string(NspObject *v);
static AttrTab gskglshader_attrs[];
static NspMethods *gskglshader_get_methods(void);
/* static int int_gskglshader_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskGLShader_Private */
