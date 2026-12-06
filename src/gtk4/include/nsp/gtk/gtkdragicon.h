/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkDragIcon
#define NSP_INC_NspGtkDragIcon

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

/* NspGtkDragIcon */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkDragIcon inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkDragIcon ;
typedef NspTypeGtkWidget NspTypeGtkDragIcon ;

extern int nsp_type_gtkdragicon_id;
extern NspTypeGtkDragIcon *nsp_type_gtkdragicon;

/* type instances for gtkwidget */

NspTypeGtkDragIcon *new_type_gtkdragicon(type_mode mode);

/* instance for NspGtkDragIcon */

NspGtkDragIcon *new_gtkdragicon();

/*
 * Object methods redefined for gtkdragicon 
 */

#define NULLGTKDRAGICON (NspGtkDragIcon*) 0


/* from NspGtkDragIconObj.c */

extern NspGtkDragIcon *nsp_gtkdragicon_object (NspObject *O);
extern int IsGtkDragIconObj (Stack stack, int i);
extern int IsGtkDragIcon(NspObject *O);
extern NspGtkDragIcon *GetGtkDragIconCopy (Stack stack, int i);
extern NspGtkDragIcon *GetGtkDragIcon (Stack stack, int i);

#endif /* NSP_INC_NspGtkDragIcon */ 

#ifdef NspGtkDragIcon_Private 
static int init_gtkdragicon(NspGtkDragIcon *o,NspTypeGtkDragIcon *type);
static char *nsp_gtkdragicon_type_as_string(void);
static char *nsp_gtkdragicon_type_short_string(NspObject *v);
static AttrTab gtkdragicon_attrs[];
static NspMethods *gtkdragicon_get_methods(void);
/* static int int_gtkdragicon_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkDragIcon_Private */
