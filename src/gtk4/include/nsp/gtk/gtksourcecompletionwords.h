/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceCompletionWords
#define NSP_INC_NspGtkSourceCompletionWords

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

/* NspGtkSourceCompletionWords */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceCompletionWords inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceCompletionWords ;
typedef NspTypeGObject NspTypeGtkSourceCompletionWords ;

extern int nsp_type_gtksourcecompletionwords_id;
extern NspTypeGtkSourceCompletionWords *nsp_type_gtksourcecompletionwords;

/* type instances for gobject */

NspTypeGtkSourceCompletionWords *new_type_gtksourcecompletionwords(type_mode mode);

/* instance for NspGtkSourceCompletionWords */

NspGtkSourceCompletionWords *new_gtksourcecompletionwords();

/*
 * Object methods redefined for gtksourcecompletionwords 
 */

#define NULLGTKSOURCECOMPLETIONWORDS (NspGtkSourceCompletionWords*) 0


/* from NspGtkSourceCompletionWordsObj.c */

extern NspGtkSourceCompletionWords *nsp_gtksourcecompletionwords_object (NspObject *O);
extern int IsGtkSourceCompletionWordsObj (Stack stack, int i);
extern int IsGtkSourceCompletionWords(NspObject *O);
extern NspGtkSourceCompletionWords *GetGtkSourceCompletionWordsCopy (Stack stack, int i);
extern NspGtkSourceCompletionWords *GetGtkSourceCompletionWords (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceCompletionWords */ 

#ifdef NspGtkSourceCompletionWords_Private 
static int init_gtksourcecompletionwords(NspGtkSourceCompletionWords *o,NspTypeGtkSourceCompletionWords *type);
static char *nsp_gtksourcecompletionwords_type_as_string(void);
static char *nsp_gtksourcecompletionwords_type_short_string(NspObject *v);
static AttrTab gtksourcecompletionwords_attrs[];
static NspMethods *gtksourcecompletionwords_get_methods(void);
/* static int int_gtksourcecompletionwords_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceCompletionWords_Private */
