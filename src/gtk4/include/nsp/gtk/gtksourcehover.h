/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceHover
#define NSP_INC_NspGtkSourceHover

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

/* NspGtkSourceHover */

#include <nsp/gtk/gobject.h>

/*
 * NspGtkSourceHover inherits from GObject
 * just change some type attributes 
 */

typedef NspGObject NspGtkSourceHover ;
typedef NspTypeGObject NspTypeGtkSourceHover ;

extern int nsp_type_gtksourcehover_id;
extern NspTypeGtkSourceHover *nsp_type_gtksourcehover;

/* type instances for gobject */

NspTypeGtkSourceHover *new_type_gtksourcehover(type_mode mode);

/* instance for NspGtkSourceHover */

NspGtkSourceHover *new_gtksourcehover();

/*
 * Object methods redefined for gtksourcehover 
 */

#define NULLGTKSOURCEHOVER (NspGtkSourceHover*) 0


/* from NspGtkSourceHoverObj.c */

extern NspGtkSourceHover *nsp_gtksourcehover_object (NspObject *O);
extern int IsGtkSourceHoverObj (Stack stack, int i);
extern int IsGtkSourceHover(NspObject *O);
extern NspGtkSourceHover *GetGtkSourceHoverCopy (Stack stack, int i);
extern NspGtkSourceHover *GetGtkSourceHover (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceHover */ 

#ifdef NspGtkSourceHover_Private 
static int init_gtksourcehover(NspGtkSourceHover *o,NspTypeGtkSourceHover *type);
static char *nsp_gtksourcehover_type_as_string(void);
static char *nsp_gtksourcehover_type_short_string(NspObject *v);
static AttrTab gtksourcehover_attrs[];
static NspMethods *gtksourcehover_get_methods(void);
/* static int int_gtksourcehover_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceHover_Private */
