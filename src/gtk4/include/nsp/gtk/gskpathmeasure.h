/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskPathMeasure
#define NSP_INC_NspGskPathMeasure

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

/* NspGskPathMeasure */

#include <nsp/gtk/gboxed.h>

/*
 * NspGskPathMeasure inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGskPathMeasure ;
typedef NspTypeGBoxed NspTypeGskPathMeasure ;

extern int nsp_type_gskpathmeasure_id;
extern NspTypeGskPathMeasure *nsp_type_gskpathmeasure;

/* type instances for gboxed */

NspTypeGskPathMeasure *new_type_gskpathmeasure(type_mode mode);

/* instance for NspGskPathMeasure */

NspGskPathMeasure *new_gskpathmeasure();

/*
 * Object methods redefined for gskpathmeasure 
 */

#define NULLGSKPATHMEASURE (NspGskPathMeasure*) 0


/* from NspGskPathMeasureObj.c */

extern NspGskPathMeasure *nsp_gskpathmeasure_object (NspObject *O);
extern int IsGskPathMeasureObj (Stack stack, int i);
extern int IsGskPathMeasure(NspObject *O);
extern NspGskPathMeasure *GetGskPathMeasureCopy (Stack stack, int i);
extern NspGskPathMeasure *GetGskPathMeasure (Stack stack, int i);

#endif /* NSP_INC_NspGskPathMeasure */ 

#ifdef NspGskPathMeasure_Private 
static int init_gskpathmeasure(NspGskPathMeasure *o,NspTypeGskPathMeasure *type);
static char *nsp_gskpathmeasure_type_as_string(void);
static char *nsp_gskpathmeasure_type_short_string(NspObject *v);
static AttrTab gskpathmeasure_attrs[];
static NspMethods *gskpathmeasure_get_methods(void);
/* static int int_gskpathmeasure_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskPathMeasure_Private */
