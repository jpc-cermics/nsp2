/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDropControllerMotion
#define NSP_INC_NspGtkDropControllerMotion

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

/* NspGtkDropControllerMotion */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkDropControllerMotion inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkDropControllerMotion ;
typedef NspTypeGtkEventController NspTypeGtkDropControllerMotion ;

extern int nsp_type_gtkdropcontrollermotion_id;
extern NspTypeGtkDropControllerMotion *nsp_type_gtkdropcontrollermotion;

/* type instances for gtkeventcontroller */

NspTypeGtkDropControllerMotion *new_type_gtkdropcontrollermotion(type_mode mode);

/* instance for NspGtkDropControllerMotion */

NspGtkDropControllerMotion *new_gtkdropcontrollermotion();

/*
 * Object methods redefined for gtkdropcontrollermotion 
 */

#define NULLGTKDROPCONTROLLERMOTION (NspGtkDropControllerMotion*) 0


/* from NspGtkDropControllerMotionObj.c */

extern NspGtkDropControllerMotion *nsp_gtkdropcontrollermotion_object (NspObject *O);
extern int IsGtkDropControllerMotionObj (Stack stack, int i);
extern int IsGtkDropControllerMotion(NspObject *O);
extern NspGtkDropControllerMotion *GetGtkDropControllerMotionCopy (Stack stack, int i);
extern NspGtkDropControllerMotion *GetGtkDropControllerMotion (Stack stack, int i);

#endif /* NSP_INC_NspGtkDropControllerMotion */ 

#ifdef NspGtkDropControllerMotion_Private 
static int init_gtkdropcontrollermotion(NspGtkDropControllerMotion *o,NspTypeGtkDropControllerMotion *type);
static char *nsp_gtkdropcontrollermotion_type_as_string(void);
static char *nsp_gtkdropcontrollermotion_type_short_string(NspObject *v);
static AttrTab gtkdropcontrollermotion_attrs[];
static NspMethods *gtkdropcontrollermotion_get_methods(void);
/* static int int_gtkdropcontrollermotion_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDropControllerMotion_Private */
