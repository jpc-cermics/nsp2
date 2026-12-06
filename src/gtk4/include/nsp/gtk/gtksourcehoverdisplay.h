/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceHoverDisplay
#define NSP_INC_NspGtkSourceHoverDisplay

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

/* NspGtkSourceHoverDisplay */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkSourceHoverDisplay inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkSourceHoverDisplay ;
typedef NspTypeGtkWidget NspTypeGtkSourceHoverDisplay ;

extern int nsp_type_gtksourcehoverdisplay_id;
extern NspTypeGtkSourceHoverDisplay *nsp_type_gtksourcehoverdisplay;

/* type instances for gtkwidget */

NspTypeGtkSourceHoverDisplay *new_type_gtksourcehoverdisplay(type_mode mode);

/* instance for NspGtkSourceHoverDisplay */

NspGtkSourceHoverDisplay *new_gtksourcehoverdisplay();

/*
 * Object methods redefined for gtksourcehoverdisplay 
 */

#define NULLGTKSOURCEHOVERDISPLAY (NspGtkSourceHoverDisplay*) 0


/* from NspGtkSourceHoverDisplayObj.c */

extern NspGtkSourceHoverDisplay *nsp_gtksourcehoverdisplay_object (NspObject *O);
extern int IsGtkSourceHoverDisplayObj (Stack stack, int i);
extern int IsGtkSourceHoverDisplay(NspObject *O);
extern NspGtkSourceHoverDisplay *GetGtkSourceHoverDisplayCopy (Stack stack, int i);
extern NspGtkSourceHoverDisplay *GetGtkSourceHoverDisplay (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceHoverDisplay */ 

#ifdef NspGtkSourceHoverDisplay_Private 
static int init_gtksourcehoverdisplay(NspGtkSourceHoverDisplay *o,NspTypeGtkSourceHoverDisplay *type);
static char *nsp_gtksourcehoverdisplay_type_as_string(void);
static char *nsp_gtksourcehoverdisplay_type_short_string(NspObject *v);
static AttrTab gtksourcehoverdisplay_attrs[];
static NspMethods *gtksourcehoverdisplay_get_methods(void);
/* static int int_gtksourcehoverdisplay_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceHoverDisplay_Private */
