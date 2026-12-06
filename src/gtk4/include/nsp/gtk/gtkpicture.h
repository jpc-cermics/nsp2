/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPicture
#define NSP_INC_NspGtkPicture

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

/* NspGtkPicture */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkPicture inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkPicture ;
typedef NspTypeGtkWidget NspTypeGtkPicture ;

extern int nsp_type_gtkpicture_id;
extern NspTypeGtkPicture *nsp_type_gtkpicture;

/* type instances for gtkwidget */

NspTypeGtkPicture *new_type_gtkpicture(type_mode mode);

/* instance for NspGtkPicture */

NspGtkPicture *new_gtkpicture();

/*
 * Object methods redefined for gtkpicture 
 */

#define NULLGTKPICTURE (NspGtkPicture*) 0


/* from NspGtkPictureObj.c */

extern NspGtkPicture *nsp_gtkpicture_object (NspObject *O);
extern int IsGtkPictureObj (Stack stack, int i);
extern int IsGtkPicture(NspObject *O);
extern NspGtkPicture *GetGtkPictureCopy (Stack stack, int i);
extern NspGtkPicture *GetGtkPicture (Stack stack, int i);

#endif /* NSP_INC_NspGtkPicture */ 

#ifdef NspGtkPicture_Private 
static int init_gtkpicture(NspGtkPicture *o,NspTypeGtkPicture *type);
static char *nsp_gtkpicture_type_as_string(void);
static char *nsp_gtkpicture_type_short_string(NspObject *v);
static AttrTab gtkpicture_attrs[];
static NspMethods *gtkpicture_get_methods(void);
/* static int int_gtkpicture_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPicture_Private */
