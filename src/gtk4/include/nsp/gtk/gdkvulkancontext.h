/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGdkVulkanContext
#define NSP_INC_NspGdkVulkanContext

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

/* NspGdkVulkanContext */

#include <nsp/gtk/gdkdrawcontext.h>

/*
 * NspGdkVulkanContext inherits from GdkDrawContext
 * just change some type attributes 
 */

typedef NspGdkDrawContext NspGdkVulkanContext ;
typedef NspTypeGdkDrawContext NspTypeGdkVulkanContext ;

extern int nsp_type_gdkvulkancontext_id;
extern NspTypeGdkVulkanContext *nsp_type_gdkvulkancontext;

/* type instances for gdkdrawcontext */

NspTypeGdkVulkanContext *new_type_gdkvulkancontext(type_mode mode);

/* instance for NspGdkVulkanContext */

NspGdkVulkanContext *new_gdkvulkancontext();

/*
 * Object methods redefined for gdkvulkancontext 
 */

#define NULLGDKVULKANCONTEXT (NspGdkVulkanContext*) 0


/* from NspGdkVulkanContextObj.c */

extern NspGdkVulkanContext *nsp_gdkvulkancontext_object (NspObject *O);
extern int IsGdkVulkanContextObj (Stack stack, int i);
extern int IsGdkVulkanContext(NspObject *O);
extern NspGdkVulkanContext *GetGdkVulkanContextCopy (Stack stack, int i);
extern NspGdkVulkanContext *GetGdkVulkanContext (Stack stack, int i);

#endif /* NSP_INC_NspGdkVulkanContext */ 

#ifdef NspGdkVulkanContext_Private 
static int init_gdkvulkancontext(NspGdkVulkanContext *o,NspTypeGdkVulkanContext *type);
static char *nsp_gdkvulkancontext_type_as_string(void);
static char *nsp_gdkvulkancontext_type_short_string(NspObject *v);
static AttrTab gdkvulkancontext_attrs[];
static NspMethods *gdkvulkancontext_get_methods(void);
/* static int int_gdkvulkancontext_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGdkVulkanContext_Private */
