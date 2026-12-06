/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkAccessibleRange
#define NSP_INC_NspGtkAccessibleRange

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

/* NspGtkAccessibleRange */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkAccessibleRange inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkAccessibleRange ;
typedef NspTypeGObject NspTypeGtkAccessibleRange ;

extern int nsp_type_gtkaccessiblerange_id;
extern NspTypeGtkAccessibleRange *nsp_type_gtkaccessiblerange;

/* type instances for gobject */

NspTypeGtkAccessibleRange *new_type_gtkaccessiblerange(type_mode mode);

/* instance for NspGtkAccessibleRange */

NspGtkAccessibleRange *new_gtkaccessiblerange();

/*
 * Object methods redefined for gtkaccessiblerange 
 */

#define NULLGTKACCESSIBLERANGE (NspGtkAccessibleRange*) 0


/* from NspGtkAccessibleRangeObj.c */

extern NspGtkAccessibleRange *nsp_gtkaccessiblerange_object (NspObject *O);
extern int IsGtkAccessibleRangeObj (Stack stack, int i);
extern int IsGtkAccessibleRange(NspObject *O);
extern NspGtkAccessibleRange *GetGtkAccessibleRangeCopy (Stack stack, int i);
extern NspGtkAccessibleRange *GetGtkAccessibleRange (Stack stack, int i);

#endif /* NSP_INC_NspGtkAccessibleRange */ 

#ifdef NspGtkAccessibleRange_Private 
static int init_gtkaccessiblerange(NspGtkAccessibleRange *o,NspTypeGtkAccessibleRange *type);
static char *nsp_gtkaccessiblerange_type_as_string(void);
static char *nsp_gtkaccessiblerange_type_short_string(NspObject *v);
static AttrTab gtkaccessiblerange_attrs[];
static NspMethods *gtkaccessiblerange_get_methods(void);
/* static int int_gtkaccessiblerange_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkAccessibleRange_Private */
