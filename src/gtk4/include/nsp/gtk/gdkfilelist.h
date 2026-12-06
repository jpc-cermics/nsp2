/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkFileList
#define NSP_INC_NspGdkFileList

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

/* NspGdkFileList */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkFileList inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkFileList ;
typedef NspTypeGBoxed NspTypeGdkFileList ;

extern int nsp_type_gdkfilelist_id;
extern NspTypeGdkFileList *nsp_type_gdkfilelist;

/* type instances for gboxed */

NspTypeGdkFileList *new_type_gdkfilelist(type_mode mode);

/* instance for NspGdkFileList */

NspGdkFileList *new_gdkfilelist();

/*
 * Object methods redefined for gdkfilelist 
 */

#define NULLGDKFILELIST (NspGdkFileList*) 0


/* from NspGdkFileListObj.c */

extern NspGdkFileList *nsp_gdkfilelist_object (NspObject *O);
extern int IsGdkFileListObj (Stack stack, int i);
extern int IsGdkFileList(NspObject *O);
extern NspGdkFileList *GetGdkFileListCopy (Stack stack, int i);
extern NspGdkFileList *GetGdkFileList (Stack stack, int i);

#endif /* NSP_INC_NspGdkFileList */ 

#ifdef NspGdkFileList_Private 
static int init_gdkfilelist(NspGdkFileList *o,NspTypeGdkFileList *type);
static char *nsp_gdkfilelist_type_as_string(void);
static char *nsp_gdkfilelist_type_short_string(NspObject *v);
static AttrTab gdkfilelist_attrs[];
static NspMethods *gdkfilelist_get_methods(void);
/* static int int_gdkfilelist_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkFileList_Private */
