/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFileChooserNative
#define NSP_INC_NspGtkFileChooserNative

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

/* NspGtkFileChooserNative */

#include <nsp/gtk/gtknativedialog.h>

/*
 * NspGtkFileChooserNative inherits from GtkNativeDialog
 * just change some type attributes 
 */

typedef NspGtkNativeDialog NspGtkFileChooserNative ;
typedef NspTypeGtkNativeDialog NspTypeGtkFileChooserNative ;

extern int nsp_type_gtkfilechoosernative_id;
extern NspTypeGtkFileChooserNative *nsp_type_gtkfilechoosernative;

/* type instances for gtknativedialog */

NspTypeGtkFileChooserNative *new_type_gtkfilechoosernative(type_mode mode);

/* instance for NspGtkFileChooserNative */

NspGtkFileChooserNative *new_gtkfilechoosernative();

/*
 * Object methods redefined for gtkfilechoosernative 
 */

#define NULLGTKFILECHOOSERNATIVE (NspGtkFileChooserNative*) 0


/* from NspGtkFileChooserNativeObj.c */

extern NspGtkFileChooserNative *nsp_gtkfilechoosernative_object (NspObject *O);
extern int IsGtkFileChooserNativeObj (Stack stack, int i);
extern int IsGtkFileChooserNative(NspObject *O);
extern NspGtkFileChooserNative *GetGtkFileChooserNativeCopy (Stack stack, int i);
extern NspGtkFileChooserNative *GetGtkFileChooserNative (Stack stack, int i);

#endif /* NSP_INC_NspGtkFileChooserNative */ 

#ifdef NspGtkFileChooserNative_Private 
static int init_gtkfilechoosernative(NspGtkFileChooserNative *o,NspTypeGtkFileChooserNative *type);
static char *nsp_gtkfilechoosernative_type_as_string(void);
static char *nsp_gtkfilechoosernative_type_short_string(NspObject *v);
static AttrTab gtkfilechoosernative_attrs[];
static NspMethods *gtkfilechoosernative_get_methods(void);
/* static int int_gtkfilechoosernative_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFileChooserNative_Private */
