/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventControllerMotion
#define NSP_INC_NspGtkEventControllerMotion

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

/* NspGtkEventControllerMotion */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkEventControllerMotion inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkEventControllerMotion ;
typedef NspTypeGtkEventController NspTypeGtkEventControllerMotion ;

extern int nsp_type_gtkeventcontrollermotion_id;
extern NspTypeGtkEventControllerMotion *nsp_type_gtkeventcontrollermotion;

/* type instances for gtkeventcontroller */

NspTypeGtkEventControllerMotion *new_type_gtkeventcontrollermotion(type_mode mode);

/* instance for NspGtkEventControllerMotion */

NspGtkEventControllerMotion *new_gtkeventcontrollermotion();

/*
 * Object methods redefined for gtkeventcontrollermotion 
 */

#define NULLGTKEVENTCONTROLLERMOTION (NspGtkEventControllerMotion*) 0


/* from NspGtkEventControllerMotionObj.c */

extern NspGtkEventControllerMotion *nsp_gtkeventcontrollermotion_object (NspObject *O);
extern int IsGtkEventControllerMotionObj (Stack stack, int i);
extern int IsGtkEventControllerMotion(NspObject *O);
extern NspGtkEventControllerMotion *GetGtkEventControllerMotionCopy (Stack stack, int i);
extern NspGtkEventControllerMotion *GetGtkEventControllerMotion (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventControllerMotion */ 

#ifdef NspGtkEventControllerMotion_Private 
static int init_gtkeventcontrollermotion(NspGtkEventControllerMotion *o,NspTypeGtkEventControllerMotion *type);
static char *nsp_gtkeventcontrollermotion_type_as_string(void);
static char *nsp_gtkeventcontrollermotion_type_short_string(NspObject *v);
static AttrTab gtkeventcontrollermotion_attrs[];
static NspMethods *gtkeventcontrollermotion_get_methods(void);
/* static int int_gtkeventcontrollermotion_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventControllerMotion_Private */
