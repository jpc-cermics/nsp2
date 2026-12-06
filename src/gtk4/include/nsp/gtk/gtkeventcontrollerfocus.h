/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkEventControllerFocus
#define NSP_INC_NspGtkEventControllerFocus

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

/* NspGtkEventControllerFocus */

#include <nsp/gtk/gtkeventcontroller.h>

/*
 * NspGtkEventControllerFocus inherits from GtkEventController
 * just change some type attributes 
 */

typedef NspGtkEventController NspGtkEventControllerFocus ;
typedef NspTypeGtkEventController NspTypeGtkEventControllerFocus ;

extern int nsp_type_gtkeventcontrollerfocus_id;
extern NspTypeGtkEventControllerFocus *nsp_type_gtkeventcontrollerfocus;

/* type instances for gtkeventcontroller */

NspTypeGtkEventControllerFocus *new_type_gtkeventcontrollerfocus(type_mode mode);

/* instance for NspGtkEventControllerFocus */

NspGtkEventControllerFocus *new_gtkeventcontrollerfocus();

/*
 * Object methods redefined for gtkeventcontrollerfocus 
 */

#define NULLGTKEVENTCONTROLLERFOCUS (NspGtkEventControllerFocus*) 0


/* from NspGtkEventControllerFocusObj.c */

extern NspGtkEventControllerFocus *nsp_gtkeventcontrollerfocus_object (NspObject *O);
extern int IsGtkEventControllerFocusObj (Stack stack, int i);
extern int IsGtkEventControllerFocus(NspObject *O);
extern NspGtkEventControllerFocus *GetGtkEventControllerFocusCopy (Stack stack, int i);
extern NspGtkEventControllerFocus *GetGtkEventControllerFocus (Stack stack, int i);

#endif /* NSP_INC_NspGtkEventControllerFocus */ 

#ifdef NspGtkEventControllerFocus_Private 
static int init_gtkeventcontrollerfocus(NspGtkEventControllerFocus *o,NspTypeGtkEventControllerFocus *type);
static char *nsp_gtkeventcontrollerfocus_type_as_string(void);
static char *nsp_gtkeventcontrollerfocus_type_short_string(NspObject *v);
static AttrTab gtkeventcontrollerfocus_attrs[];
static NspMethods *gtkeventcontrollerfocus_get_methods(void);
/* static int int_gtkeventcontrollerfocus_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkEventControllerFocus_Private */
