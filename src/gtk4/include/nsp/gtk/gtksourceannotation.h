/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceAnnotation
#define NSP_INC_NspGtkSourceAnnotation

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

/* NspGtkSourceAnnotation */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceAnnotation inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceAnnotation ;
typedef NspTypeGObject NspTypeGtkSourceAnnotation ;

extern int nsp_type_gtksourceannotation_id;
extern NspTypeGtkSourceAnnotation *nsp_type_gtksourceannotation;

/* type instances for gobject */

NspTypeGtkSourceAnnotation *new_type_gtksourceannotation(type_mode mode);

/* instance for NspGtkSourceAnnotation */

NspGtkSourceAnnotation *new_gtksourceannotation();

/*
 * Object methods redefined for gtksourceannotation 
 */

#define NULLGTKSOURCEANNOTATION (NspGtkSourceAnnotation*) 0


/* from NspGtkSourceAnnotationObj.c */

extern NspGtkSourceAnnotation *nsp_gtksourceannotation_object (NspObject *O);
extern int IsGtkSourceAnnotationObj (Stack stack, int i);
extern int IsGtkSourceAnnotation(NspObject *O);
extern NspGtkSourceAnnotation *GetGtkSourceAnnotationCopy (Stack stack, int i);
extern NspGtkSourceAnnotation *GetGtkSourceAnnotation (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceAnnotation */ 

#ifdef NspGtkSourceAnnotation_Private 
static int init_gtksourceannotation(NspGtkSourceAnnotation *o,NspTypeGtkSourceAnnotation *type);
static char *nsp_gtksourceannotation_type_as_string(void);
static char *nsp_gtksourceannotation_type_short_string(NspObject *v);
static AttrTab gtksourceannotation_attrs[];
static NspMethods *gtksourceannotation_get_methods(void);
/* static int int_gtksourceannotation_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceAnnotation_Private */
