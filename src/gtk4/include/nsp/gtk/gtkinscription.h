/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkInscription
#define NSP_INC_NspGtkInscription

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

/* NspGtkInscription */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkInscription inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkInscription ;
typedef NspTypeGtkWidget NspTypeGtkInscription ;

extern int nsp_type_gtkinscription_id;
extern NspTypeGtkInscription *nsp_type_gtkinscription;

/* type instances for gtkwidget */

NspTypeGtkInscription *new_type_gtkinscription(type_mode mode);

/* instance for NspGtkInscription */

NspGtkInscription *new_gtkinscription();

/*
 * Object methods redefined for gtkinscription 
 */

#define NULLGTKINSCRIPTION (NspGtkInscription*) 0


/* from NspGtkInscriptionObj.c */

extern NspGtkInscription *nsp_gtkinscription_object (NspObject *O);
extern int IsGtkInscriptionObj (Stack stack, int i);
extern int IsGtkInscription(NspObject *O);
extern NspGtkInscription *GetGtkInscriptionCopy (Stack stack, int i);
extern NspGtkInscription *GetGtkInscription (Stack stack, int i);

#endif /* NSP_INC_NspGtkInscription */ 

#ifdef NspGtkInscription_Private 
static int init_gtkinscription(NspGtkInscription *o,NspTypeGtkInscription *type);
static char *nsp_gtkinscription_type_as_string(void);
static char *nsp_gtkinscription_type_short_string(NspObject *v);
static AttrTab gtkinscription_attrs[];
static NspMethods *gtkinscription_get_methods(void);
/* static int int_gtkinscription_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkInscription_Private */
