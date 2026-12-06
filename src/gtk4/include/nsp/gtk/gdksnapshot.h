/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkSnapshot
#define NSP_INC_NspGdkSnapshot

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

/* NspGdkSnapshot */

#include <nsp/gtk/gobject.h>

/*
 * NspGdkSnapshot inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGdkSnapshot ;
typedef NspTypeGObject NspTypeGdkSnapshot ;

extern int nsp_type_gdksnapshot_id;
extern NspTypeGdkSnapshot *nsp_type_gdksnapshot;

/* type instances for gobject */

NspTypeGdkSnapshot *new_type_gdksnapshot(type_mode mode);

/* instance for NspGdkSnapshot */

NspGdkSnapshot *new_gdksnapshot();

/*
 * Object methods redefined for gdksnapshot 
 */

#define NULLGDKSNAPSHOT (NspGdkSnapshot*) 0


/* from NspGdkSnapshotObj.c */

extern NspGdkSnapshot *nsp_gdksnapshot_object (NspObject *O);
extern int IsGdkSnapshotObj (Stack stack, int i);
extern int IsGdkSnapshot(NspObject *O);
extern NspGdkSnapshot *GetGdkSnapshotCopy (Stack stack, int i);
extern NspGdkSnapshot *GetGdkSnapshot (Stack stack, int i);

#endif /* NSP_INC_NspGdkSnapshot */ 

#ifdef NspGdkSnapshot_Private 
static int init_gdksnapshot(NspGdkSnapshot *o,NspTypeGdkSnapshot *type);
static char *nsp_gdksnapshot_type_as_string(void);
static char *nsp_gdksnapshot_type_short_string(NspObject *v);
static AttrTab gdksnapshot_attrs[];
static NspMethods *gdksnapshot_get_methods(void);
/* static int int_gdksnapshot_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkSnapshot_Private */
