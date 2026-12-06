/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceAnnotations
#define NSP_INC_NspGtkSourceAnnotations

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

/* NspGtkSourceAnnotations */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceAnnotations inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceAnnotations ;
typedef NspTypeGObject NspTypeGtkSourceAnnotations ;

extern int nsp_type_gtksourceannotations_id;
extern NspTypeGtkSourceAnnotations *nsp_type_gtksourceannotations;

/* type instances for gobject */

NspTypeGtkSourceAnnotations *new_type_gtksourceannotations(type_mode mode);

/* instance for NspGtkSourceAnnotations */

NspGtkSourceAnnotations *new_gtksourceannotations();

/*
 * Object methods redefined for gtksourceannotations 
 */

#define NULLGTKSOURCEANNOTATIONS (NspGtkSourceAnnotations*) 0


/* from NspGtkSourceAnnotationsObj.c */

extern NspGtkSourceAnnotations *nsp_gtksourceannotations_object (NspObject *O);
extern int IsGtkSourceAnnotationsObj (Stack stack, int i);
extern int IsGtkSourceAnnotations(NspObject *O);
extern NspGtkSourceAnnotations *GetGtkSourceAnnotationsCopy (Stack stack, int i);
extern NspGtkSourceAnnotations *GetGtkSourceAnnotations (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceAnnotations */ 

#ifdef NspGtkSourceAnnotations_Private 
static int init_gtksourceannotations(NspGtkSourceAnnotations *o,NspTypeGtkSourceAnnotations *type);
static char *nsp_gtksourceannotations_type_as_string(void);
static char *nsp_gtksourceannotations_type_short_string(NspObject *v);
static AttrTab gtksourceannotations_attrs[];
static NspMethods *gtksourceannotations_get_methods(void);
/* static int int_gtksourceannotations_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceAnnotations_Private */
