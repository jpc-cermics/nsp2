/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkListHeader
#define NSP_INC_NspGtkListHeader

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

/* NspGtkListHeader */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkListHeader inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkListHeader ;
typedef NspTypeGObject NspTypeGtkListHeader ;

extern int nsp_type_gtklistheader_id;
extern NspTypeGtkListHeader *nsp_type_gtklistheader;

/* type instances for gobject */

NspTypeGtkListHeader *new_type_gtklistheader(type_mode mode);

/* instance for NspGtkListHeader */

NspGtkListHeader *new_gtklistheader();

/*
 * Object methods redefined for gtklistheader 
 */

#define NULLGTKLISTHEADER (NspGtkListHeader*) 0


/* from NspGtkListHeaderObj.c */

extern NspGtkListHeader *nsp_gtklistheader_object (NspObject *O);
extern int IsGtkListHeaderObj (Stack stack, int i);
extern int IsGtkListHeader(NspObject *O);
extern NspGtkListHeader *GetGtkListHeaderCopy (Stack stack, int i);
extern NspGtkListHeader *GetGtkListHeader (Stack stack, int i);

#endif /* NSP_INC_NspGtkListHeader */ 

#ifdef NspGtkListHeader_Private 
static int init_gtklistheader(NspGtkListHeader *o,NspTypeGtkListHeader *type);
static char *nsp_gtklistheader_type_as_string(void);
static char *nsp_gtklistheader_type_short_string(NspObject *v);
static AttrTab gtklistheader_attrs[];
static NspMethods *gtklistheader_get_methods(void);
/* static int int_gtklistheader_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkListHeader_Private */
