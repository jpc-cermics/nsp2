/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkEventSequence
#define NSP_INC_NspGdkEventSequence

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

/* NspGdkEventSequence */

#include <nsp/gtk/gboxed.h>

/*
 * NspGdkEventSequence inherits from GBoxed
 * just change some type attributes 
 */

typedef NspGBoxed NspGdkEventSequence ;
typedef NspTypeGBoxed NspTypeGdkEventSequence ;

extern int nsp_type_gdkeventsequence_id;
extern NspTypeGdkEventSequence *nsp_type_gdkeventsequence;

/* type instances for gboxed */

NspTypeGdkEventSequence *new_type_gdkeventsequence(type_mode mode);

/* instance for NspGdkEventSequence */

NspGdkEventSequence *new_gdkeventsequence();

/*
 * Object methods redefined for gdkeventsequence 
 */

#define NULLGDKEVENTSEQUENCE (NspGdkEventSequence*) 0


/* from NspGdkEventSequenceObj.c */

extern NspGdkEventSequence *nsp_gdkeventsequence_object (NspObject *O);
extern int IsGdkEventSequenceObj (Stack stack, int i);
extern int IsGdkEventSequence(NspObject *O);
extern NspGdkEventSequence *GetGdkEventSequenceCopy (Stack stack, int i);
extern NspGdkEventSequence *GetGdkEventSequence (Stack stack, int i);

#endif /* NSP_INC_NspGdkEventSequence */ 

#ifdef NspGdkEventSequence_Private 
static int init_gdkeventsequence(NspGdkEventSequence *o,NspTypeGdkEventSequence *type);
static char *nsp_gdkeventsequence_type_as_string(void);
static char *nsp_gdkeventsequence_type_short_string(NspObject *v);
static AttrTab gdkeventsequence_attrs[];
static NspMethods *gdkeventsequence_get_methods(void);
/* static int int_gdkeventsequence_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkEventSequence_Private */
