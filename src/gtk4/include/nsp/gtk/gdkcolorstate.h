/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkColorState
#define NSP_INC_NspGdkColorState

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

/* NspGdkColorState */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkColorState inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkColorState ;
typedef NspTypeGBoxed NspTypeGdkColorState ;

extern int nsp_type_gdkcolorstate_id;
extern NspTypeGdkColorState *nsp_type_gdkcolorstate;

/* type instances for gboxed */

NspTypeGdkColorState *new_type_gdkcolorstate(type_mode mode);

/* instance for NspGdkColorState */

NspGdkColorState *new_gdkcolorstate();

/*
 * Object methods redefined for gdkcolorstate 
 */

#define NULLGDKCOLORSTATE (NspGdkColorState*) 0


/* from NspGdkColorStateObj.c */

extern NspGdkColorState *nsp_gdkcolorstate_object (NspObject *O);
extern int IsGdkColorStateObj (Stack stack, int i);
extern int IsGdkColorState(NspObject *O);
extern NspGdkColorState *GetGdkColorStateCopy (Stack stack, int i);
extern NspGdkColorState *GetGdkColorState (Stack stack, int i);

#endif /* NSP_INC_NspGdkColorState */ 

#ifdef NspGdkColorState_Private 
static int init_gdkcolorstate(NspGdkColorState *o,NspTypeGdkColorState *type);
static char *nsp_gdkcolorstate_type_as_string(void);
static char *nsp_gdkcolorstate_type_short_string(NspObject *v);
static AttrTab gdkcolorstate_attrs[];
static NspMethods *gdkcolorstate_get_methods(void);
/* static int int_gdkcolorstate_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkColorState_Private */
