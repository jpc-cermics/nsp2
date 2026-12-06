/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSvg
#define NSP_INC_NspGtkSvg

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

/* NspGtkSvg */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSvg inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSvg ;
typedef NspTypeGObject NspTypeGtkSvg ;

extern int nsp_type_gtksvg_id;
extern NspTypeGtkSvg *nsp_type_gtksvg;

/* type instances for gobject */

NspTypeGtkSvg *new_type_gtksvg(type_mode mode);

/* instance for NspGtkSvg */

NspGtkSvg *new_gtksvg();

/*
 * Object methods redefined for gtksvg 
 */

#define NULLGTKSVG (NspGtkSvg*) 0


/* from NspGtkSvgObj.c */

extern NspGtkSvg *nsp_gtksvg_object (NspObject *O);
extern int IsGtkSvgObj (Stack stack, int i);
extern int IsGtkSvg(NspObject *O);
extern NspGtkSvg *GetGtkSvgCopy (Stack stack, int i);
extern NspGtkSvg *GetGtkSvg (Stack stack, int i);

#endif /* NSP_INC_NspGtkSvg */ 

#ifdef NspGtkSvg_Private 
static int init_gtksvg(NspGtkSvg *o,NspTypeGtkSvg *type);
static char *nsp_gtksvg_type_as_string(void);
static char *nsp_gtksvg_type_short_string(NspObject *v);
static AttrTab gtksvg_attrs[];
static NspMethods *gtksvg_get_methods(void);
/* static int int_gtksvg_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSvg_Private */
