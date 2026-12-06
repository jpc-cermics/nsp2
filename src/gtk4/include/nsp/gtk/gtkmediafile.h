/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMediaFile
#define NSP_INC_NspGtkMediaFile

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

/* NspGtkMediaFile */

#include <nsp/gtk/gtkmediastream.h>

/*
 * NspGtkMediaFile inherits from GtkMediaStream
 * just change some type attributes 
 */

typedef NspGtkMediaStream NspGtkMediaFile ;
typedef NspTypeGtkMediaStream NspTypeGtkMediaFile ;

extern int nsp_type_gtkmediafile_id;
extern NspTypeGtkMediaFile *nsp_type_gtkmediafile;

/* type instances for gtkmediastream */

NspTypeGtkMediaFile *new_type_gtkmediafile(type_mode mode);

/* instance for NspGtkMediaFile */

NspGtkMediaFile *new_gtkmediafile();

/*
 * Object methods redefined for gtkmediafile 
 */

#define NULLGTKMEDIAFILE (NspGtkMediaFile*) 0


/* from NspGtkMediaFileObj.c */

extern NspGtkMediaFile *nsp_gtkmediafile_object (NspObject *O);
extern int IsGtkMediaFileObj (Stack stack, int i);
extern int IsGtkMediaFile(NspObject *O);
extern NspGtkMediaFile *GetGtkMediaFileCopy (Stack stack, int i);
extern NspGtkMediaFile *GetGtkMediaFile (Stack stack, int i);

#endif /* NSP_INC_NspGtkMediaFile */ 

#ifdef NspGtkMediaFile_Private 
static int init_gtkmediafile(NspGtkMediaFile *o,NspTypeGtkMediaFile *type);
static char *nsp_gtkmediafile_type_as_string(void);
static char *nsp_gtkmediafile_type_short_string(NspObject *v);
static AttrTab gtkmediafile_attrs[];
static NspMethods *gtkmediafile_get_methods(void);
/* static int int_gtkmediafile_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMediaFile_Private */
