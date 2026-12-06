/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPadController
#define NSP_INC_NspGtkPadController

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

/* NspGtkPadController */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkPadController inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkPadController ;
typedef NspTypeGtkEventController NspTypeGtkPadController ;

extern int nsp_type_gtkpadcontroller_id;
extern NspTypeGtkPadController *nsp_type_gtkpadcontroller;

/* type instances for gtkeventcontroller */

NspTypeGtkPadController *new_type_gtkpadcontroller(type_mode mode);

/* instance for NspGtkPadController */

NspGtkPadController *new_gtkpadcontroller();

/*
 * Object methods redefined for gtkpadcontroller 
 */

#define NULLGTKPADCONTROLLER (NspGtkPadController*) 0


/* from NspGtkPadControllerObj.c */

extern NspGtkPadController *nsp_gtkpadcontroller_object (NspObject *O);
extern int IsGtkPadControllerObj (Stack stack, int i);
extern int IsGtkPadController(NspObject *O);
extern NspGtkPadController *GetGtkPadControllerCopy (Stack stack, int i);
extern NspGtkPadController *GetGtkPadController (Stack stack, int i);

#endif /* NSP_INC_NspGtkPadController */ 

#ifdef NspGtkPadController_Private 
static int init_gtkpadcontroller(NspGtkPadController *o,NspTypeGtkPadController *type);
static char *nsp_gtkpadcontroller_type_as_string(void);
static char *nsp_gtkpadcontroller_type_short_string(NspObject *v);
static AttrTab gtkpadcontroller_attrs[];
static NspMethods *gtkpadcontroller_get_methods(void);
/* static int int_gtkpadcontroller_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPadController_Private */
