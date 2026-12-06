/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSnapshot
#define NSP_INC_NspGtkSnapshot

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

/* NspGtkSnapshot */

#include <nsp/gtk/gdksnapshot.h>

/*
 * NspGtkSnapshot inherits from GdkSnapshot
 * just change some type attributes 
 */

typedef NspGdkSnapshot NspGtkSnapshot ;
typedef NspTypeGdkSnapshot NspTypeGtkSnapshot ;

extern int nsp_type_gtksnapshot_id;
extern NspTypeGtkSnapshot *nsp_type_gtksnapshot;

/* type instances for gdksnapshot */

NspTypeGtkSnapshot *new_type_gtksnapshot(type_mode mode);

/* instance for NspGtkSnapshot */

NspGtkSnapshot *new_gtksnapshot();

/*
 * Object methods redefined for gtksnapshot 
 */

#define NULLGTKSNAPSHOT (NspGtkSnapshot*) 0


/* from NspGtkSnapshotObj.c */

extern NspGtkSnapshot *nsp_gtksnapshot_object (NspObject *O);
extern int IsGtkSnapshotObj (Stack stack, int i);
extern int IsGtkSnapshot(NspObject *O);
extern NspGtkSnapshot *GetGtkSnapshotCopy (Stack stack, int i);
extern NspGtkSnapshot *GetGtkSnapshot (Stack stack, int i);

#endif /* NSP_INC_NspGtkSnapshot */ 

#ifdef NspGtkSnapshot_Private 
static int init_gtksnapshot(NspGtkSnapshot *o,NspTypeGtkSnapshot *type);
static char *nsp_gtksnapshot_type_as_string(void);
static char *nsp_gtksnapshot_type_short_string(NspObject *v);
static AttrTab gtksnapshot_attrs[];
static NspMethods *gtksnapshot_get_methods(void);
/* static int int_gtksnapshot_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSnapshot_Private */
