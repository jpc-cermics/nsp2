/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkVideo
#define NSP_INC_NspGtkVideo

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

/* NspGtkVideo */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkVideo inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkVideo ;
typedef NspTypeGtkWidget NspTypeGtkVideo ;

extern int nsp_type_gtkvideo_id;
extern NspTypeGtkVideo *nsp_type_gtkvideo;

/* type instances for gtkwidget */

NspTypeGtkVideo *new_type_gtkvideo(type_mode mode);

/* instance for NspGtkVideo */

NspGtkVideo *new_gtkvideo();

/*
 * Object methods redefined for gtkvideo 
 */

#define NULLGTKVIDEO (NspGtkVideo*) 0


/* from NspGtkVideoObj.c */

extern NspGtkVideo *nsp_gtkvideo_object (NspObject *O);
extern int IsGtkVideoObj (Stack stack, int i);
extern int IsGtkVideo(NspObject *O);
extern NspGtkVideo *GetGtkVideoCopy (Stack stack, int i);
extern NspGtkVideo *GetGtkVideo (Stack stack, int i);

#endif /* NSP_INC_NspGtkVideo */ 

#ifdef NspGtkVideo_Private 
static int init_gtkvideo(NspGtkVideo *o,NspTypeGtkVideo *type);
static char *nsp_gtkvideo_type_as_string(void);
static char *nsp_gtkvideo_type_short_string(NspObject *v);
static AttrTab gtkvideo_attrs[];
static NspMethods *gtkvideo_get_methods(void);
/* static int int_gtkvideo_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkVideo_Private */
