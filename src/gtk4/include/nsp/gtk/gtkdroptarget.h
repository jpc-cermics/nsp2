/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDropTarget
#define NSP_INC_NspGtkDropTarget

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

/* NspGtkDropTarget */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkDropTarget inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkDropTarget ;
typedef NspTypeGtkEventController NspTypeGtkDropTarget ;

extern int nsp_type_gtkdroptarget_id;
extern NspTypeGtkDropTarget *nsp_type_gtkdroptarget;

/* type instances for gtkeventcontroller */

NspTypeGtkDropTarget *new_type_gtkdroptarget(type_mode mode);

/* instance for NspGtkDropTarget */

NspGtkDropTarget *new_gtkdroptarget();

/*
 * Object methods redefined for gtkdroptarget 
 */

#define NULLGTKDROPTARGET (NspGtkDropTarget*) 0


/* from NspGtkDropTargetObj.c */

extern NspGtkDropTarget *nsp_gtkdroptarget_object (NspObject *O);
extern int IsGtkDropTargetObj (Stack stack, int i);
extern int IsGtkDropTarget(NspObject *O);
extern NspGtkDropTarget *GetGtkDropTargetCopy (Stack stack, int i);
extern NspGtkDropTarget *GetGtkDropTarget (Stack stack, int i);

#endif /* NSP_INC_NspGtkDropTarget */ 

#ifdef NspGtkDropTarget_Private 
static int init_gtkdroptarget(NspGtkDropTarget *o,NspTypeGtkDropTarget *type);
static char *nsp_gtkdroptarget_type_as_string(void);
static char *nsp_gtkdroptarget_type_short_string(NspObject *v);
static AttrTab gtkdroptarget_attrs[];
static NspMethods *gtkdroptarget_get_methods(void);
/* static int int_gtkdroptarget_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDropTarget_Private */
