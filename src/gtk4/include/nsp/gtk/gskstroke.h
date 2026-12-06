/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskStroke
#define NSP_INC_NspGskStroke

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

/* NspGskStroke */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskStroke inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskStroke ;
typedef NspTypeGBoxed NspTypeGskStroke ;

extern int nsp_type_gskstroke_id;
extern NspTypeGskStroke *nsp_type_gskstroke;

/* type instances for gboxed */

NspTypeGskStroke *new_type_gskstroke(type_mode mode);

/* instance for NspGskStroke */

NspGskStroke *new_gskstroke();

/*
 * Object methods redefined for gskstroke 
 */

#define NULLGSKSTROKE (NspGskStroke*) 0


/* from NspGskStrokeObj.c */

extern NspGskStroke *nsp_gskstroke_object (NspObject *O);
extern int IsGskStrokeObj (Stack stack, int i);
extern int IsGskStroke(NspObject *O);
extern NspGskStroke *GetGskStrokeCopy (Stack stack, int i);
extern NspGskStroke *GetGskStroke (Stack stack, int i);

#endif /* NSP_INC_NspGskStroke */ 

#ifdef NspGskStroke_Private 
static int init_gskstroke(NspGskStroke *o,NspTypeGskStroke *type);
static char *nsp_gskstroke_type_as_string(void);
static char *nsp_gskstroke_type_short_string(NspObject *v);
static AttrTab gskstroke_attrs[];
static NspMethods *gskstroke_get_methods(void);
/* static int int_gskstroke_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskStroke_Private */
