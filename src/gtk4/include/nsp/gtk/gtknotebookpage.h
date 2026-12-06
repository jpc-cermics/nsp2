/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkNotebookPage
#define NSP_INC_NspGtkNotebookPage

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

/* NspGtkNotebookPage */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkNotebookPage inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkNotebookPage ;
typedef NspTypeGObject NspTypeGtkNotebookPage ;

extern int nsp_type_gtknotebookpage_id;
extern NspTypeGtkNotebookPage *nsp_type_gtknotebookpage;

/* type instances for gobject */

NspTypeGtkNotebookPage *new_type_gtknotebookpage(type_mode mode);

/* instance for NspGtkNotebookPage */

NspGtkNotebookPage *new_gtknotebookpage();

/*
 * Object methods redefined for gtknotebookpage 
 */

#define NULLGTKNOTEBOOKPAGE (NspGtkNotebookPage*) 0


/* from NspGtkNotebookPageObj.c */

extern NspGtkNotebookPage *nsp_gtknotebookpage_object (NspObject *O);
extern int IsGtkNotebookPageObj (Stack stack, int i);
extern int IsGtkNotebookPage(NspObject *O);
extern NspGtkNotebookPage *GetGtkNotebookPageCopy (Stack stack, int i);
extern NspGtkNotebookPage *GetGtkNotebookPage (Stack stack, int i);

#endif /* NSP_INC_NspGtkNotebookPage */ 

#ifdef NspGtkNotebookPage_Private 
static int init_gtknotebookpage(NspGtkNotebookPage *o,NspTypeGtkNotebookPage *type);
static char *nsp_gtknotebookpage_type_as_string(void);
static char *nsp_gtknotebookpage_type_short_string(NspObject *v);
static AttrTab gtknotebookpage_attrs[];
static NspMethods *gtknotebookpage_get_methods(void);
/* static int int_gtknotebookpage_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkNotebookPage_Private */
