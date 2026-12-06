/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkGraphicsOffload
#define NSP_INC_NspGtkGraphicsOffload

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

/* NspGtkGraphicsOffload */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkGraphicsOffload inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkGraphicsOffload ;
typedef NspTypeGtkWidget NspTypeGtkGraphicsOffload ;

extern int nsp_type_gtkgraphicsoffload_id;
extern NspTypeGtkGraphicsOffload *nsp_type_gtkgraphicsoffload;

/* type instances for gtkwidget */

NspTypeGtkGraphicsOffload *new_type_gtkgraphicsoffload(type_mode mode);

/* instance for NspGtkGraphicsOffload */

NspGtkGraphicsOffload *new_gtkgraphicsoffload();

/*
 * Object methods redefined for gtkgraphicsoffload 
 */

#define NULLGTKGRAPHICSOFFLOAD (NspGtkGraphicsOffload*) 0


/* from NspGtkGraphicsOffloadObj.c */

extern NspGtkGraphicsOffload *nsp_gtkgraphicsoffload_object (NspObject *O);
extern int IsGtkGraphicsOffloadObj (Stack stack, int i);
extern int IsGtkGraphicsOffload(NspObject *O);
extern NspGtkGraphicsOffload *GetGtkGraphicsOffloadCopy (Stack stack, int i);
extern NspGtkGraphicsOffload *GetGtkGraphicsOffload (Stack stack, int i);

#endif /* NSP_INC_NspGtkGraphicsOffload */ 

#ifdef NspGtkGraphicsOffload_Private 
static int init_gtkgraphicsoffload(NspGtkGraphicsOffload *o,NspTypeGtkGraphicsOffload *type);
static char *nsp_gtkgraphicsoffload_type_as_string(void);
static char *nsp_gtkgraphicsoffload_type_short_string(NspObject *v);
static AttrTab gtkgraphicsoffload_attrs[];
static NspMethods *gtkgraphicsoffload_get_methods(void);
/* static int int_gtkgraphicsoffload_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkGraphicsOffload_Private */
