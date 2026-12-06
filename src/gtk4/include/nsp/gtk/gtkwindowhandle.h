/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkWindowHandle
#define NSP_INC_NspGtkWindowHandle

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

/* NspGtkWindowHandle */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkWindowHandle inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkWindowHandle ;
typedef NspTypeGtkWidget NspTypeGtkWindowHandle ;

extern int nsp_type_gtkwindowhandle_id;
extern NspTypeGtkWindowHandle *nsp_type_gtkwindowhandle;

/* type instances for gtkwidget */

NspTypeGtkWindowHandle *new_type_gtkwindowhandle(type_mode mode);

/* instance for NspGtkWindowHandle */

NspGtkWindowHandle *new_gtkwindowhandle();

/*
 * Object methods redefined for gtkwindowhandle 
 */

#define NULLGTKWINDOWHANDLE (NspGtkWindowHandle*) 0


/* from NspGtkWindowHandleObj.c */

extern NspGtkWindowHandle *nsp_gtkwindowhandle_object (NspObject *O);
extern int IsGtkWindowHandleObj (Stack stack, int i);
extern int IsGtkWindowHandle(NspObject *O);
extern NspGtkWindowHandle *GetGtkWindowHandleCopy (Stack stack, int i);
extern NspGtkWindowHandle *GetGtkWindowHandle (Stack stack, int i);

#endif /* NSP_INC_NspGtkWindowHandle */ 

#ifdef NspGtkWindowHandle_Private 
static int init_gtkwindowhandle(NspGtkWindowHandle *o,NspTypeGtkWindowHandle *type);
static char *nsp_gtkwindowhandle_type_as_string(void);
static char *nsp_gtkwindowhandle_type_short_string(NspObject *v);
static AttrTab gtkwindowhandle_attrs[];
static NspMethods *gtkwindowhandle_get_methods(void);
/* static int int_gtkwindowhandle_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkWindowHandle_Private */
