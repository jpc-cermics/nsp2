/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventControllerScroll
#define NSP_INC_NspGtkEventControllerScroll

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

/* NspGtkEventControllerScroll */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkEventControllerScroll inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkEventControllerScroll ;
typedef NspTypeGtkEventController NspTypeGtkEventControllerScroll ;

extern int nsp_type_gtkeventcontrollerscroll_id;
extern NspTypeGtkEventControllerScroll *nsp_type_gtkeventcontrollerscroll;

/* type instances for gtkeventcontroller */

NspTypeGtkEventControllerScroll *new_type_gtkeventcontrollerscroll(type_mode mode);

/* instance for NspGtkEventControllerScroll */

NspGtkEventControllerScroll *new_gtkeventcontrollerscroll();

/*
 * Object methods redefined for gtkeventcontrollerscroll 
 */

#define NULLGTKEVENTCONTROLLERSCROLL (NspGtkEventControllerScroll*) 0


/* from NspGtkEventControllerScrollObj.c */

extern NspGtkEventControllerScroll *nsp_gtkeventcontrollerscroll_object (NspObject *O);
extern int IsGtkEventControllerScrollObj (Stack stack, int i);
extern int IsGtkEventControllerScroll(NspObject *O);
extern NspGtkEventControllerScroll *GetGtkEventControllerScrollCopy (Stack stack, int i);
extern NspGtkEventControllerScroll *GetGtkEventControllerScroll (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventControllerScroll */ 

#ifdef NspGtkEventControllerScroll_Private 
static int init_gtkeventcontrollerscroll(NspGtkEventControllerScroll *o,NspTypeGtkEventControllerScroll *type);
static char *nsp_gtkeventcontrollerscroll_type_as_string(void);
static char *nsp_gtkeventcontrollerscroll_type_short_string(NspObject *v);
static AttrTab gtkeventcontrollerscroll_attrs[];
static NspMethods *gtkeventcontrollerscroll_get_methods(void);
/* static int int_gtkeventcontrollerscroll_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventControllerScroll_Private */
