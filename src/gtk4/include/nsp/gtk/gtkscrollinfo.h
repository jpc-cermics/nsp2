/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkScrollInfo
#define NSP_INC_NspGtkScrollInfo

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

/* NspGtkScrollInfo */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkScrollInfo inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkScrollInfo ;
typedef NspTypeGBoxed NspTypeGtkScrollInfo ;

extern int nsp_type_gtkscrollinfo_id;
extern NspTypeGtkScrollInfo *nsp_type_gtkscrollinfo;

/* type instances for gboxed */

NspTypeGtkScrollInfo *new_type_gtkscrollinfo(type_mode mode);

/* instance for NspGtkScrollInfo */

NspGtkScrollInfo *new_gtkscrollinfo();

/*
 * Object methods redefined for gtkscrollinfo 
 */

#define NULLGTKSCROLLINFO (NspGtkScrollInfo*) 0


/* from NspGtkScrollInfoObj.c */

extern NspGtkScrollInfo *nsp_gtkscrollinfo_object (NspObject *O);
extern int IsGtkScrollInfoObj (Stack stack, int i);
extern int IsGtkScrollInfo(NspObject *O);
extern NspGtkScrollInfo *GetGtkScrollInfoCopy (Stack stack, int i);
extern NspGtkScrollInfo *GetGtkScrollInfo (Stack stack, int i);

#endif /* NSP_INC_NspGtkScrollInfo */ 

#ifdef NspGtkScrollInfo_Private 
static int init_gtkscrollinfo(NspGtkScrollInfo *o,NspTypeGtkScrollInfo *type);
static char *nsp_gtkscrollinfo_type_as_string(void);
static char *nsp_gtkscrollinfo_type_short_string(NspObject *v);
static AttrTab gtkscrollinfo_attrs[];
static NspMethods *gtkscrollinfo_get_methods(void);
/* static int int_gtkscrollinfo_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkScrollInfo_Private */
