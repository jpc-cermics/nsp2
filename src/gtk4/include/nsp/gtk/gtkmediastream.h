/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkMediaStream
#define NSP_INC_NspGtkMediaStream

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

/* NspGtkMediaStream */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkMediaStream inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkMediaStream ;
typedef NspTypeGObject NspTypeGtkMediaStream ;

extern int nsp_type_gtkmediastream_id;
extern NspTypeGtkMediaStream *nsp_type_gtkmediastream;

/* type instances for gobject */

NspTypeGtkMediaStream *new_type_gtkmediastream(type_mode mode);

/* instance for NspGtkMediaStream */

NspGtkMediaStream *new_gtkmediastream();

/*
 * Object methods redefined for gtkmediastream 
 */

#define NULLGTKMEDIASTREAM (NspGtkMediaStream*) 0


/* from NspGtkMediaStreamObj.c */

extern NspGtkMediaStream *nsp_gtkmediastream_object (NspObject *O);
extern int IsGtkMediaStreamObj (Stack stack, int i);
extern int IsGtkMediaStream(NspObject *O);
extern NspGtkMediaStream *GetGtkMediaStreamCopy (Stack stack, int i);
extern NspGtkMediaStream *GetGtkMediaStream (Stack stack, int i);

#endif /* NSP_INC_NspGtkMediaStream */ 

#ifdef NspGtkMediaStream_Private 
static int init_gtkmediastream(NspGtkMediaStream *o,NspTypeGtkMediaStream *type);
static char *nsp_gtkmediastream_type_as_string(void);
static char *nsp_gtkmediastream_type_short_string(NspObject *v);
static AttrTab gtkmediastream_attrs[];
static NspMethods *gtkmediastream_get_methods(void);
/* static int int_gtkmediastream_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkMediaStream_Private */
