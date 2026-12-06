/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkRecentInfo
#define NSP_INC_NspGtkRecentInfo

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

/* NspGtkRecentInfo */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkRecentInfo inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkRecentInfo ;
typedef NspTypeGBoxed NspTypeGtkRecentInfo ;

extern int nsp_type_gtkrecentinfo_id;
extern NspTypeGtkRecentInfo *nsp_type_gtkrecentinfo;

/* type instances for gboxed */

NspTypeGtkRecentInfo *new_type_gtkrecentinfo(type_mode mode);

/* instance for NspGtkRecentInfo */

NspGtkRecentInfo *new_gtkrecentinfo();

/*
 * Object methods redefined for gtkrecentinfo 
 */

#define NULLGTKRECENTINFO (NspGtkRecentInfo*) 0


/* from NspGtkRecentInfoObj.c */

extern NspGtkRecentInfo *nsp_gtkrecentinfo_object (NspObject *O);
extern int IsGtkRecentInfoObj (Stack stack, int i);
extern int IsGtkRecentInfo(NspObject *O);
extern NspGtkRecentInfo *GetGtkRecentInfoCopy (Stack stack, int i);
extern NspGtkRecentInfo *GetGtkRecentInfo (Stack stack, int i);

#endif /* NSP_INC_NspGtkRecentInfo */ 

#ifdef NspGtkRecentInfo_Private 
static int init_gtkrecentinfo(NspGtkRecentInfo *o,NspTypeGtkRecentInfo *type);
static char *nsp_gtkrecentinfo_type_as_string(void);
static char *nsp_gtkrecentinfo_type_short_string(NspObject *v);
static AttrTab gtkrecentinfo_attrs[];
static NspMethods *gtkrecentinfo_get_methods(void);
/* static int int_gtkrecentinfo_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkRecentInfo_Private */
