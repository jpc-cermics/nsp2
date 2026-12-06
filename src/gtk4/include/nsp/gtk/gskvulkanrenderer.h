/* -*- Mode: C -*- */
#ifndef NSP_INC_NspGskVulkanRenderer
#define NSP_INC_NspGskVulkanRenderer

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

/* NspGskVulkanRenderer */

#include <nsp/gtk/gskrenderer.h>

/*
 * NspGskVulkanRenderer inherits from GskRenderer
 * just change some type attributes 
 */

typedef NspGskRenderer NspGskVulkanRenderer ;
typedef NspTypeGskRenderer NspTypeGskVulkanRenderer ;

extern int nsp_type_gskvulkanrenderer_id;
extern NspTypeGskVulkanRenderer *nsp_type_gskvulkanrenderer;

/* type instances for gskrenderer */

NspTypeGskVulkanRenderer *new_type_gskvulkanrenderer(type_mode mode);

/* instance for NspGskVulkanRenderer */

NspGskVulkanRenderer *new_gskvulkanrenderer();

/*
 * Object methods redefined for gskvulkanrenderer 
 */

#define NULLGSKVULKANRENDERER (NspGskVulkanRenderer*) 0


/* from NspGskVulkanRendererObj.c */

extern NspGskVulkanRenderer *nsp_gskvulkanrenderer_object (NspObject *O);
extern int IsGskVulkanRendererObj (Stack stack, int i);
extern int IsGskVulkanRenderer(NspObject *O);
extern NspGskVulkanRenderer *GetGskVulkanRendererCopy (Stack stack, int i);
extern NspGskVulkanRenderer *GetGskVulkanRenderer (Stack stack, int i);

#endif /* NSP_INC_NspGskVulkanRenderer */ 

#ifdef NspGskVulkanRenderer_Private 
static int init_gskvulkanrenderer(NspGskVulkanRenderer *o,NspTypeGskVulkanRenderer *type);
static char *nsp_gskvulkanrenderer_type_as_string(void);
static char *nsp_gskvulkanrenderer_type_short_string(NspObject *v);
static AttrTab gskvulkanrenderer_attrs[];
static NspMethods *gskvulkanrenderer_get_methods(void);
/* static int int_gskvulkanrenderer_create(Stack stack, int rhs, int opt, int lhs);*/ 
#endif /* NspGskVulkanRenderer_Private */
