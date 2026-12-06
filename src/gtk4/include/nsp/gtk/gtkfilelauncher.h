/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkFileLauncher
#define NSP_INC_NspGtkFileLauncher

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

/* NspGtkFileLauncher */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkFileLauncher inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkFileLauncher ;
typedef NspTypeGObject NspTypeGtkFileLauncher ;

extern int nsp_type_gtkfilelauncher_id;
extern NspTypeGtkFileLauncher *nsp_type_gtkfilelauncher;

/* type instances for gobject */

NspTypeGtkFileLauncher *new_type_gtkfilelauncher(type_mode mode);

/* instance for NspGtkFileLauncher */

NspGtkFileLauncher *new_gtkfilelauncher();

/*
 * Object methods redefined for gtkfilelauncher 
 */

#define NULLGTKFILELAUNCHER (NspGtkFileLauncher*) 0


/* from NspGtkFileLauncherObj.c */

extern NspGtkFileLauncher *nsp_gtkfilelauncher_object (NspObject *O);
extern int IsGtkFileLauncherObj (Stack stack, int i);
extern int IsGtkFileLauncher(NspObject *O);
extern NspGtkFileLauncher *GetGtkFileLauncherCopy (Stack stack, int i);
extern NspGtkFileLauncher *GetGtkFileLauncher (Stack stack, int i);

#endif /* NSP_INC_NspGtkFileLauncher */ 

#ifdef NspGtkFileLauncher_Private 
static int init_gtkfilelauncher(NspGtkFileLauncher *o,NspTypeGtkFileLauncher *type);
static char *nsp_gtkfilelauncher_type_as_string(void);
static char *nsp_gtkfilelauncher_type_short_string(NspObject *v);
static AttrTab gtkfilelauncher_attrs[];
static NspMethods *gtkfilelauncher_get_methods(void);
/* static int int_gtkfilelauncher_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkFileLauncher_Private */
