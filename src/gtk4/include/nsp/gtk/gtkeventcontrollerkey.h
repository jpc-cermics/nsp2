/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventControllerKey
#define NSP_INC_NspGtkEventControllerKey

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

/* NspGtkEventControllerKey */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkEventControllerKey inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkEventControllerKey ;
typedef NspTypeGtkEventController NspTypeGtkEventControllerKey ;

extern int nsp_type_gtkeventcontrollerkey_id;
extern NspTypeGtkEventControllerKey *nsp_type_gtkeventcontrollerkey;

/* type instances for gtkeventcontroller */

NspTypeGtkEventControllerKey *new_type_gtkeventcontrollerkey(type_mode mode);

/* instance for NspGtkEventControllerKey */

NspGtkEventControllerKey *new_gtkeventcontrollerkey();

/*
 * Object methods redefined for gtkeventcontrollerkey 
 */

#define NULLGTKEVENTCONTROLLERKEY (NspGtkEventControllerKey*) 0


/* from NspGtkEventControllerKeyObj.c */

extern NspGtkEventControllerKey *nsp_gtkeventcontrollerkey_object (NspObject *O);
extern int IsGtkEventControllerKeyObj (Stack stack, int i);
extern int IsGtkEventControllerKey(NspObject *O);
extern NspGtkEventControllerKey *GetGtkEventControllerKeyCopy (Stack stack, int i);
extern NspGtkEventControllerKey *GetGtkEventControllerKey (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventControllerKey */ 

#ifdef NspGtkEventControllerKey_Private 
static int init_gtkeventcontrollerkey(NspGtkEventControllerKey *o,NspTypeGtkEventControllerKey *type);
static char *nsp_gtkeventcontrollerkey_type_as_string(void);
static char *nsp_gtkeventcontrollerkey_type_short_string(NspObject *v);
static AttrTab gtkeventcontrollerkey_attrs[];
static NspMethods *gtkeventcontrollerkey_get_methods(void);
/* static int int_gtkeventcontrollerkey_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventControllerKey_Private */
