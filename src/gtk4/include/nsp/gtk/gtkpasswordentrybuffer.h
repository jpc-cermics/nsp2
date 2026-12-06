/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkPasswordEntryBuffer
#define NSP_INC_NspGtkPasswordEntryBuffer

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

/* NspGtkPasswordEntryBuffer */

#include <nsp/gtk/gtkentrybuffer.h>

/*
 * NspGtkPasswordEntryBuffer inherits from GtkEntryBuffer
 * just change some type attributes 
 */

typedef NspGtkEntryBuffer NspGtkPasswordEntryBuffer ;
typedef NspTypeGtkEntryBuffer NspTypeGtkPasswordEntryBuffer ;

extern int nsp_type_gtkpasswordentrybuffer_id;
extern NspTypeGtkPasswordEntryBuffer *nsp_type_gtkpasswordentrybuffer;

/* type instances for gtkentrybuffer */

NspTypeGtkPasswordEntryBuffer *new_type_gtkpasswordentrybuffer(type_mode mode);

/* instance for NspGtkPasswordEntryBuffer */

NspGtkPasswordEntryBuffer *new_gtkpasswordentrybuffer();

/*
 * Object methods redefined for gtkpasswordentrybuffer 
 */

#define NULLGTKPASSWORDENTRYBUFFER (NspGtkPasswordEntryBuffer*) 0


/* from NspGtkPasswordEntryBufferObj.c */

extern NspGtkPasswordEntryBuffer *nsp_gtkpasswordentrybuffer_object (NspObject *O);
extern int IsGtkPasswordEntryBufferObj (Stack stack, int i);
extern int IsGtkPasswordEntryBuffer(NspObject *O);
extern NspGtkPasswordEntryBuffer *GetGtkPasswordEntryBufferCopy (Stack stack, int i);
extern NspGtkPasswordEntryBuffer *GetGtkPasswordEntryBuffer (Stack stack, int i);

#endif /* NSP_INC_NspGtkPasswordEntryBuffer */ 

#ifdef NspGtkPasswordEntryBuffer_Private 
static int init_gtkpasswordentrybuffer(NspGtkPasswordEntryBuffer *o,NspTypeGtkPasswordEntryBuffer *type);
static char *nsp_gtkpasswordentrybuffer_type_as_string(void);
static char *nsp_gtkpasswordentrybuffer_type_short_string(NspObject *v);
static AttrTab gtkpasswordentrybuffer_attrs[];
static NspMethods *gtkpasswordentrybuffer_get_methods(void);
/* static int int_gtkpasswordentrybuffer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkPasswordEntryBuffer_Private */
