/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkShortcutController
#define NSP_INC_NspGtkShortcutController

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

/* NspGtkShortcutController */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkShortcutController inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkShortcutController ;
typedef NspTypeGtkEventController NspTypeGtkShortcutController ;

extern int nsp_type_gtkshortcutcontroller_id;
extern NspTypeGtkShortcutController *nsp_type_gtkshortcutcontroller;

/* type instances for gtkeventcontroller */

NspTypeGtkShortcutController *new_type_gtkshortcutcontroller(type_mode mode);

/* instance for NspGtkShortcutController */

NspGtkShortcutController *new_gtkshortcutcontroller();

/*
 * Object methods redefined for gtkshortcutcontroller 
 */

#define NULLGTKSHORTCUTCONTROLLER (NspGtkShortcutController*) 0


/* from NspGtkShortcutControllerObj.c */

extern NspGtkShortcutController *nsp_gtkshortcutcontroller_object (NspObject *O);
extern int IsGtkShortcutControllerObj (Stack stack, int i);
extern int IsGtkShortcutController(NspObject *O);
extern NspGtkShortcutController *GetGtkShortcutControllerCopy (Stack stack, int i);
extern NspGtkShortcutController *GetGtkShortcutController (Stack stack, int i);

#endif /* NSP_INC_NspGtkShortcutController */ 

#ifdef NspGtkShortcutController_Private 
static int init_gtkshortcutcontroller(NspGtkShortcutController *o,NspTypeGtkShortcutController *type);
static char *nsp_gtkshortcutcontroller_type_as_string(void);
static char *nsp_gtkshortcutcontroller_type_short_string(NspObject *v);
static AttrTab gtkshortcutcontroller_attrs[];
static NspMethods *gtkshortcutcontroller_get_methods(void);
/* static int int_gtkshortcutcontroller_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkShortcutController_Private */
