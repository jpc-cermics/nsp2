/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventController
#define NSP_INC_NspGtkEventController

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

/* NspGtkEventController */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkEventController inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkEventController ;
typedef NspTypeGObject NspTypeGtkEventController ;

extern int nsp_type_gtkeventcontroller_id;
extern NspTypeGtkEventController *nsp_type_gtkeventcontroller;

/* type instances for gobject */

NspTypeGtkEventController *new_type_gtkeventcontroller(type_mode mode);

/* instance for NspGtkEventController */

NspGtkEventController *new_gtkeventcontroller();

/*
 * Object methods redefined for gtkeventcontroller 
 */

#define NULLGTKEVENTCONTROLLER (NspGtkEventController*) 0


/* from NspGtkEventControllerObj.c */

extern NspGtkEventController *nsp_gtkeventcontroller_object (NspObject *O);
extern int IsGtkEventControllerObj (Stack stack, int i);
extern int IsGtkEventController(NspObject *O);
extern NspGtkEventController *GetGtkEventControllerCopy (Stack stack, int i);
extern NspGtkEventController *GetGtkEventController (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventController */ 

#ifdef NspGtkEventController_Private 
static int init_gtkeventcontroller(NspGtkEventController *o,NspTypeGtkEventController *type);
static char *nsp_gtkeventcontroller_type_as_string(void);
static char *nsp_gtkeventcontroller_type_short_string(NspObject *v);
static AttrTab gtkeventcontroller_attrs[];
static NspMethods *gtkeventcontroller_get_methods(void);
/* static int int_gtkeventcontroller_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventController_Private */
