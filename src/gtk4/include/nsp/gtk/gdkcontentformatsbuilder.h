/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkContentFormatsBuilder
#define NSP_INC_NspGdkContentFormatsBuilder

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

/* NspGdkContentFormatsBuilder */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkContentFormatsBuilder inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkContentFormatsBuilder ;
typedef NspTypeGBoxed NspTypeGdkContentFormatsBuilder ;

extern int nsp_type_gdkcontentformatsbuilder_id;
extern NspTypeGdkContentFormatsBuilder *nsp_type_gdkcontentformatsbuilder;

/* type instances for gboxed */

NspTypeGdkContentFormatsBuilder *new_type_gdkcontentformatsbuilder(type_mode mode);

/* instance for NspGdkContentFormatsBuilder */

NspGdkContentFormatsBuilder *new_gdkcontentformatsbuilder();

/*
 * Object methods redefined for gdkcontentformatsbuilder 
 */

#define NULLGDKCONTENTFORMATSBUILDER (NspGdkContentFormatsBuilder*) 0


/* from NspGdkContentFormatsBuilderObj.c */

extern NspGdkContentFormatsBuilder *nsp_gdkcontentformatsbuilder_object (NspObject *O);
extern int IsGdkContentFormatsBuilderObj (Stack stack, int i);
extern int IsGdkContentFormatsBuilder(NspObject *O);
extern NspGdkContentFormatsBuilder *GetGdkContentFormatsBuilderCopy (Stack stack, int i);
extern NspGdkContentFormatsBuilder *GetGdkContentFormatsBuilder (Stack stack, int i);

#endif /* NSP_INC_NspGdkContentFormatsBuilder */ 

#ifdef NspGdkContentFormatsBuilder_Private 
static int init_gdkcontentformatsbuilder(NspGdkContentFormatsBuilder *o,NspTypeGdkContentFormatsBuilder *type);
static char *nsp_gdkcontentformatsbuilder_type_as_string(void);
static char *nsp_gdkcontentformatsbuilder_type_short_string(NspObject *v);
static AttrTab gdkcontentformatsbuilder_attrs[];
static NspMethods *gdkcontentformatsbuilder_get_methods(void);
/* static int int_gdkcontentformatsbuilder_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkContentFormatsBuilder_Private */
