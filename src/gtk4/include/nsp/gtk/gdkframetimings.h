/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkFrameTimings
#define NSP_INC_NspGdkFrameTimings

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

/* NspGdkFrameTimings */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkFrameTimings inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkFrameTimings ;
typedef NspTypeGBoxed NspTypeGdkFrameTimings ;

extern int nsp_type_gdkframetimings_id;
extern NspTypeGdkFrameTimings *nsp_type_gdkframetimings;

/* type instances for gboxed */

NspTypeGdkFrameTimings *new_type_gdkframetimings(type_mode mode);

/* instance for NspGdkFrameTimings */

NspGdkFrameTimings *new_gdkframetimings();

/*
 * Object methods redefined for gdkframetimings 
 */

#define NULLGDKFRAMETIMINGS (NspGdkFrameTimings*) 0


/* from NspGdkFrameTimingsObj.c */

extern NspGdkFrameTimings *nsp_gdkframetimings_object (NspObject *O);
extern int IsGdkFrameTimingsObj (Stack stack, int i);
extern int IsGdkFrameTimings(NspObject *O);
extern NspGdkFrameTimings *GetGdkFrameTimingsCopy (Stack stack, int i);
extern NspGdkFrameTimings *GetGdkFrameTimings (Stack stack, int i);

#endif /* NSP_INC_NspGdkFrameTimings */ 

#ifdef NspGdkFrameTimings_Private 
static int init_gdkframetimings(NspGdkFrameTimings *o,NspTypeGdkFrameTimings *type);
static char *nsp_gdkframetimings_type_as_string(void);
static char *nsp_gdkframetimings_type_short_string(NspObject *v);
static AttrTab gdkframetimings_attrs[];
static NspMethods *gdkframetimings_get_methods(void);
/* static int int_gdkframetimings_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkFrameTimings_Private */
