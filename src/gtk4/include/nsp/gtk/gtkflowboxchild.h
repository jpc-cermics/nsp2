/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFlowBoxChild
#define NSP_INC_NspGtkFlowBoxChild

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

/* NspGtkFlowBoxChild */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkFlowBoxChild inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkFlowBoxChild ;
typedef NspTypeGtkWidget NspTypeGtkFlowBoxChild ;

extern int nsp_type_gtkflowboxchild_id;
extern NspTypeGtkFlowBoxChild *nsp_type_gtkflowboxchild;

/* type instances for gtkwidget */

NspTypeGtkFlowBoxChild *new_type_gtkflowboxchild(type_mode mode);

/* instance for NspGtkFlowBoxChild */

NspGtkFlowBoxChild *new_gtkflowboxchild();

/*
 * Object methods redefined for gtkflowboxchild 
 */

#define NULLGTKFLOWBOXCHILD (NspGtkFlowBoxChild*) 0


/* from NspGtkFlowBoxChildObj.c */

extern NspGtkFlowBoxChild *nsp_gtkflowboxchild_object (NspObject *O);
extern int IsGtkFlowBoxChildObj (Stack stack, int i);
extern int IsGtkFlowBoxChild(NspObject *O);
extern NspGtkFlowBoxChild *GetGtkFlowBoxChildCopy (Stack stack, int i);
extern NspGtkFlowBoxChild *GetGtkFlowBoxChild (Stack stack, int i);

#endif /* NSP_INC_NspGtkFlowBoxChild */ 

#ifdef NspGtkFlowBoxChild_Private 
static int init_gtkflowboxchild(NspGtkFlowBoxChild *o,NspTypeGtkFlowBoxChild *type);
static char *nsp_gtkflowboxchild_type_as_string(void);
static char *nsp_gtkflowboxchild_type_short_string(NspObject *v);
static AttrTab gtkflowboxchild_attrs[];
static NspMethods *gtkflowboxchild_get_methods(void);
/* static int int_gtkflowboxchild_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFlowBoxChild_Private */
