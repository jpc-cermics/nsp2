/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGtkSourceStyleSchemePreview
#define NSP_INC_NspGtkSourceStyleSchemePreview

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

/* NspGtkSourceStyleSchemePreview */

#include <nsp/gtk/gtkwidget.h>

/*
 * NspGtkSourceStyleSchemePreview inherits from GtkWidget
 * just change some type attributes 
 */

typedef NspGtkWidget NspGtkSourceStyleSchemePreview ;
typedef NspTypeGtkWidget NspTypeGtkSourceStyleSchemePreview ;

extern int nsp_type_gtksourcestyleschemepreview_id;
extern NspTypeGtkSourceStyleSchemePreview *nsp_type_gtksourcestyleschemepreview;

/* type instances for gtkwidget */

NspTypeGtkSourceStyleSchemePreview *new_type_gtksourcestyleschemepreview(type_mode mode);

/* instance for NspGtkSourceStyleSchemePreview */

NspGtkSourceStyleSchemePreview *new_gtksourcestyleschemepreview();

/*
 * Object methods redefined for gtksourcestyleschemepreview 
 */

#define NULLGTKSOURCESTYLESCHEMEPREVIEW (NspGtkSourceStyleSchemePreview*) 0


/* from NspGtkSourceStyleSchemePreviewObj.c */

extern NspGtkSourceStyleSchemePreview *nsp_gtksourcestyleschemepreview_object (NspObject *O);
extern int IsGtkSourceStyleSchemePreviewObj (Stack stack, int i);
extern int IsGtkSourceStyleSchemePreview(NspObject *O);
extern NspGtkSourceStyleSchemePreview *GetGtkSourceStyleSchemePreviewCopy (Stack stack, int i);
extern NspGtkSourceStyleSchemePreview *GetGtkSourceStyleSchemePreview (Stack stack, int i);

#endif /* NSP_INC_NspGtkSourceStyleSchemePreview */ 

#ifdef NspGtkSourceStyleSchemePreview_Private 
static int init_gtksourcestyleschemepreview(NspGtkSourceStyleSchemePreview *o,NspTypeGtkSourceStyleSchemePreview *type);
static char *nsp_gtksourcestyleschemepreview_type_as_string(void);
static char *nsp_gtksourcestyleschemepreview_type_short_string(NspObject *v);
static AttrTab gtksourcestyleschemepreview_attrs[];
static NspMethods *gtksourcestyleschemepreview_get_methods(void);
/* static int int_gtksourcestyleschemepreview_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGtkSourceStyleSchemePreview_Private */
