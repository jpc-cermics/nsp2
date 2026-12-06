/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventControllerLegacy
#define NSP_INC_NspGtkEventControllerLegacy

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

/* NspGtkEventControllerLegacy */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkEventControllerLegacy inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkEventControllerLegacy ;
typedef NspTypeGtkEventController NspTypeGtkEventControllerLegacy ;

extern int nsp_type_gtkeventcontrollerlegacy_id;
extern NspTypeGtkEventControllerLegacy *nsp_type_gtkeventcontrollerlegacy;

/* type instances for gtkeventcontroller */

NspTypeGtkEventControllerLegacy *new_type_gtkeventcontrollerlegacy(type_mode mode);

/* instance for NspGtkEventControllerLegacy */

NspGtkEventControllerLegacy *new_gtkeventcontrollerlegacy();

/*
 * Object methods redefined for gtkeventcontrollerlegacy 
 */

#define NULLGTKEVENTCONTROLLERLEGACY (NspGtkEventControllerLegacy*) 0


/* from NspGtkEventControllerLegacyObj.c */

extern NspGtkEventControllerLegacy *nsp_gtkeventcontrollerlegacy_object (NspObject *O);
extern int IsGtkEventControllerLegacyObj (Stack stack, int i);
extern int IsGtkEventControllerLegacy(NspObject *O);
extern NspGtkEventControllerLegacy *GetGtkEventControllerLegacyCopy (Stack stack, int i);
extern NspGtkEventControllerLegacy *GetGtkEventControllerLegacy (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventControllerLegacy */ 

#ifdef NspGtkEventControllerLegacy_Private 
static int init_gtkeventcontrollerlegacy(NspGtkEventControllerLegacy *o,NspTypeGtkEventControllerLegacy *type);
static char *nsp_gtkeventcontrollerlegacy_type_as_string(void);
static char *nsp_gtkeventcontrollerlegacy_type_short_string(NspObject *v);
static AttrTab gtkeventcontrollerlegacy_attrs[];
static NspMethods *gtkeventcontrollerlegacy_get_methods(void);
/* static int int_gtkeventcontrollerlegacy_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventControllerLegacy_Private */
