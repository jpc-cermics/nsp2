/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPaperSize
#define NSP_INC_NspGtkPaperSize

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

/* NspGtkPaperSize */

#include <nsp/gtk/gboxed.h>

/*
 * NspGtkPaperSize inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGtkPaperSize ;
typedef NspTypeGBoxed NspTypeGtkPaperSize ;

extern int nsp_type_gtkpapersize_id;
extern NspTypeGtkPaperSize *nsp_type_gtkpapersize;

/* type instances for gboxed */

NspTypeGtkPaperSize *new_type_gtkpapersize(type_mode mode);

/* instance for NspGtkPaperSize */

NspGtkPaperSize *new_gtkpapersize();

/*
 * Object methods redefined for gtkpapersize 
 */

#define NULLGTKPAPERSIZE (NspGtkPaperSize*) 0


/* from NspGtkPaperSizeObj.c */

extern NspGtkPaperSize *nsp_gtkpapersize_object (NspObject *O);
extern int IsGtkPaperSizeObj (Stack stack, int i);
extern int IsGtkPaperSize(NspObject *O);
extern NspGtkPaperSize *GetGtkPaperSizeCopy (Stack stack, int i);
extern NspGtkPaperSize *GetGtkPaperSize (Stack stack, int i);

#endif /* NSP_INC_NspGtkPaperSize */ 

#ifdef NspGtkPaperSize_Private 
static int init_gtkpapersize(NspGtkPaperSize *o,NspTypeGtkPaperSize *type);
static char *nsp_gtkpapersize_type_as_string(void);
static char *nsp_gtkpapersize_type_short_string(NspObject *v);
static AttrTab gtkpapersize_attrs[];
static NspMethods *gtkpapersize_get_methods(void);
/* static int int_gtkpapersize_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPaperSize_Private */
