/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDropTargetAsync
#define NSP_INC_NspGtkDropTargetAsync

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

/* NspGtkDropTargetAsync */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkDropTargetAsync inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkDropTargetAsync ;
typedef NspTypeGtkEventController NspTypeGtkDropTargetAsync ;

extern int nsp_type_gtkdroptargetasync_id;
extern NspTypeGtkDropTargetAsync *nsp_type_gtkdroptargetasync;

/* type instances for gtkeventcontroller */

NspTypeGtkDropTargetAsync *new_type_gtkdroptargetasync(type_mode mode);

/* instance for NspGtkDropTargetAsync */

NspGtkDropTargetAsync *new_gtkdroptargetasync();

/*
 * Object methods redefined for gtkdroptargetasync 
 */

#define NULLGTKDROPTARGETASYNC (NspGtkDropTargetAsync*) 0


/* from NspGtkDropTargetAsyncObj.c */

extern NspGtkDropTargetAsync *nsp_gtkdroptargetasync_object (NspObject *O);
extern int IsGtkDropTargetAsyncObj (Stack stack, int i);
extern int IsGtkDropTargetAsync(NspObject *O);
extern NspGtkDropTargetAsync *GetGtkDropTargetAsyncCopy (Stack stack, int i);
extern NspGtkDropTargetAsync *GetGtkDropTargetAsync (Stack stack, int i);

#endif /* NSP_INC_NspGtkDropTargetAsync */ 

#ifdef NspGtkDropTargetAsync_Private 
static int init_gtkdroptargetasync(NspGtkDropTargetAsync *o,NspTypeGtkDropTargetAsync *type);
static char *nsp_gtkdroptargetasync_type_as_string(void);
static char *nsp_gtkdroptargetasync_type_short_string(NspObject *v);
static AttrTab gtkdroptargetasync_attrs[];
static NspMethods *gtkdroptargetasync_get_methods(void);
/* static int int_gtkdroptargetasync_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDropTargetAsync_Private */
