/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkContentFormats
#define NSP_INC_NspGdkContentFormats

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

/* NspGdkContentFormats */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkContentFormats inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkContentFormats ;
typedef NspTypeGBoxed NspTypeGdkContentFormats ;

extern int nsp_type_gdkcontentformats_id;
extern NspTypeGdkContentFormats *nsp_type_gdkcontentformats;

/* type instances for gboxed */

NspTypeGdkContentFormats *new_type_gdkcontentformats(type_mode mode);

/* instance for NspGdkContentFormats */

NspGdkContentFormats *new_gdkcontentformats();

/*
 * Object methods redefined for gdkcontentformats 
 */

#define NULLGDKCONTENTFORMATS (NspGdkContentFormats*) 0


/* from NspGdkContentFormatsObj.c */

extern NspGdkContentFormats *nsp_gdkcontentformats_object (NspObject *O);
extern int IsGdkContentFormatsObj (Stack stack, int i);
extern int IsGdkContentFormats(NspObject *O);
extern NspGdkContentFormats *GetGdkContentFormatsCopy (Stack stack, int i);
extern NspGdkContentFormats *GetGdkContentFormats (Stack stack, int i);

#endif /* NSP_INC_NspGdkContentFormats */ 

#ifdef NspGdkContentFormats_Private 
static int init_gdkcontentformats(NspGdkContentFormats *o,NspTypeGdkContentFormats *type);
static char *nsp_gdkcontentformats_type_as_string(void);
static char *nsp_gdkcontentformats_type_short_string(NspObject *v);
static AttrTab gdkcontentformats_attrs[];
static NspMethods *gdkcontentformats_get_methods(void);
/* static int int_gdkcontentformats_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkContentFormats_Private */
