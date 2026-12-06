/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkDmabufFormats
#define NSP_INC_NspGdkDmabufFormats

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

/* NspGdkDmabufFormats */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkDmabufFormats inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkDmabufFormats ;
typedef NspTypeGBoxed NspTypeGdkDmabufFormats ;

extern int nsp_type_gdkdmabufformats_id;
extern NspTypeGdkDmabufFormats *nsp_type_gdkdmabufformats;

/* type instances for gboxed */

NspTypeGdkDmabufFormats *new_type_gdkdmabufformats(type_mode mode);

/* instance for NspGdkDmabufFormats */

NspGdkDmabufFormats *new_gdkdmabufformats();

/*
 * Object methods redefined for gdkdmabufformats 
 */

#define NULLGDKDMABUFFORMATS (NspGdkDmabufFormats*) 0


/* from NspGdkDmabufFormatsObj.c */

extern NspGdkDmabufFormats *nsp_gdkdmabufformats_object (NspObject *O);
extern int IsGdkDmabufFormatsObj (Stack stack, int i);
extern int IsGdkDmabufFormats(NspObject *O);
extern NspGdkDmabufFormats *GetGdkDmabufFormatsCopy (Stack stack, int i);
extern NspGdkDmabufFormats *GetGdkDmabufFormats (Stack stack, int i);

#endif /* NSP_INC_NspGdkDmabufFormats */ 

#ifdef NspGdkDmabufFormats_Private 
static int init_gdkdmabufformats(NspGdkDmabufFormats *o,NspTypeGdkDmabufFormats *type);
static char *nsp_gdkdmabufformats_type_as_string(void);
static char *nsp_gdkdmabufformats_type_short_string(NspObject *v);
static AttrTab gdkdmabufformats_attrs[];
static NspMethods *gdkdmabufformats_get_methods(void);
/* static int int_gdkdmabufformats_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkDmabufFormats_Private */
