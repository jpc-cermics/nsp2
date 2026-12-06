/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceSnippetChunk
#define NSP_INC_NspGtkSourceSnippetChunk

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

/* NspGtkSourceSnippetChunk */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceSnippetChunk inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceSnippetChunk ;
typedef NspTypeGObject NspTypeGtkSourceSnippetChunk ;

extern int nsp_type_gtksourcesnippetchunk_id;
extern NspTypeGtkSourceSnippetChunk *nsp_type_gtksourcesnippetchunk;

/* type instances for gobject */

NspTypeGtkSourceSnippetChunk *new_type_gtksourcesnippetchunk(type_mode mode);

/* instance for NspGtkSourceSnippetChunk */

NspGtkSourceSnippetChunk *new_gtksourcesnippetchunk();

/*
 * Object methods redefined for gtksourcesnippetchunk 
 */

#define NULLGTKSOURCESNIPPETCHUNK (NspGtkSourceSnippetChunk*) 0


/* from NspGtkSourceSnippetChunkObj.c */

extern NspGtkSourceSnippetChunk *nsp_gtksourcesnippetchunk_object (NspObject *O);
extern int IsGtkSourceSnippetChunkObj (Stack stack, int i);
extern int IsGtkSourceSnippetChunk(NspObject *O);
extern NspGtkSourceSnippetChunk *GetGtkSourceSnippetChunkCopy (Stack stack, int i);
extern NspGtkSourceSnippetChunk *GetGtkSourceSnippetChunk (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceSnippetChunk */ 

#ifdef NspGtkSourceSnippetChunk_Private 
static int init_gtksourcesnippetchunk(NspGtkSourceSnippetChunk *o,NspTypeGtkSourceSnippetChunk *type);
static char *nsp_gtksourcesnippetchunk_type_as_string(void);
static char *nsp_gtksourcesnippetchunk_type_short_string(NspObject *v);
static AttrTab gtksourcesnippetchunk_attrs[];
static NspMethods *gtksourcesnippetchunk_get_methods(void);
/* static int int_gtksourcesnippetchunk_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceSnippetChunk_Private */
