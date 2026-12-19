/* -*- Mode: C -*- */

/* This file is generated, please do not edit */
/* Nsp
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





#line 4 "codegen-4.0/gtksource.override"
#include <gtk/gtk.h>
#include <gtksourceview/gtksource.h>
#include <graphene-gobject.h>
#include <cairo/cairo.h>
#include <cairo/cairo-gobject.h>
#include <nsp/nsp.h>
#include <nsp/none.h>
#include <nsp/gtk/gboxed.h>
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/gobject-util.h>
#include <nsp/gtk/cairo_t.h>
#include <nsp/gtk/gerror.h>
#include <nsp/all-glib.h>
#include <nsp/gvariant.h>
#include <nsp/gvarianttype.h>
#line 44 "gtksource.c"
/* ---------- types from other modules ---------- */
#include <nsp/gtk/gobject.h>
#include <nsp/gtk/gdkpaintable.h>
#include <nsp/gtk/gdkrgba.h>
#include <nsp/gtk/gdkrectangle.h>
#include <nsp/gtk/gdkpixbuf.h>
#include <nsp/gtk/gasyncresult.h>
#include <nsp/gtk/gcancellable.h>
#include <nsp/gtk/gfile.h>
#include <nsp/gtk/gicon.h>
#include <nsp/gtk/ginputstream.h>
#include <nsp/gtk/glistmodel.h>
#include <nsp/gtk/gsettings.h>
#include <nsp/gtk/gtkaccessible.h>
#include <nsp/gtk/gtkaccessibletext.h>
#include <nsp/gtk/gtkactionable.h>
#include <nsp/gtk/gtkbuildable.h>
#include <nsp/gtk/gtkbutton.h>
#include <nsp/gtk/gtkconstrainttarget.h>
#include <nsp/gtk/gtkimcontext.h>
#include <nsp/gtk/gtkprintcontext.h>
#include <nsp/gtk/gtkscrollable.h>
#include <nsp/gtk/gtktextbuffer.h>
#include <nsp/gtk/gtktextiter.h>
#include <nsp/gtk/gtktextmark.h>
#include <nsp/gtk/gtktexttag.h>
#include <nsp/gtk/gtktexttagtable.h>
#include <nsp/gtk/gtktextview.h>
#include <nsp/gtk/gtkwidget.h>
#include <nsp/gtk/pangoattrlist.h>
/* ---------- forward type declarations ---------- */
#include <nsp/gtk/gtksourceencoding.h>
#include <nsp/gtk/gtksourceannotation.h>
#include <nsp/gtk/gtksourceannotationprovider.h>
#include <nsp/gtk/gtksourceannotations.h>
#include <nsp/gtk/gtksourcebuffer.h>
#include <nsp/gtk/gtksourcecompletion.h>
#include <nsp/gtk/gtksourcecompletioncell.h>
#include <nsp/gtk/gtksourcecompletioncontext.h>
#include <nsp/gtk/gtksourcecompletionsnippets.h>
#include <nsp/gtk/gtksourcecompletionwords.h>
#include <nsp/gtk/gtksourcefile.h>
#include <nsp/gtk/gtksourcefileloader.h>
#include <nsp/gtk/gtksourcefilesaver.h>
#include <nsp/gtk/gtksourcegutter.h>
#include <nsp/gtk/gtksourcegutterlines.h>
#include <nsp/gtk/gtksourcegutterrenderer.h>
#include <nsp/gtk/gtksourcegutterrendererpixbuf.h>
#include <nsp/gtk/gtksourcegutterrenderertext.h>
#include <nsp/gtk/gtksourcehover.h>
#include <nsp/gtk/gtksourcehovercontext.h>
#include <nsp/gtk/gtksourcehoverdisplay.h>
#include <nsp/gtk/gtksourcelanguage.h>
#include <nsp/gtk/gtksourcelanguagemanager.h>
#include <nsp/gtk/gtksourcemap.h>
#include <nsp/gtk/gtksourcemark.h>
#include <nsp/gtk/gtksourcemarkattributes.h>
#include <nsp/gtk/gtksourceprintcompositor.h>
#include <nsp/gtk/gtksourceregion.h>
#include <nsp/gtk/gtksourcesearchcontext.h>
#include <nsp/gtk/gtksourcesearchsettings.h>
#include <nsp/gtk/gtksourcesnippet.h>
#include <nsp/gtk/gtksourcesnippetchunk.h>
#include <nsp/gtk/gtksourcesnippetcontext.h>
#include <nsp/gtk/gtksourcesnippetmanager.h>
#include <nsp/gtk/gtksourcespacedrawer.h>
#include <nsp/gtk/gtksourcestyle.h>
#include <nsp/gtk/gtksourcestylescheme.h>
#include <nsp/gtk/gtksourcestyleschemechooserbutton.h>
#include <nsp/gtk/gtksourcestyleschemechooserwidget.h>
#include <nsp/gtk/gtksourcestyleschememanager.h>
#include <nsp/gtk/gtksourcestyleschemepreview.h>
#include <nsp/gtk/gtksourcetag.h>
#include <nsp/gtk/gtksourceview.h>
#include <nsp/gtk/gtksourcevimimcontext.h>
#include <nsp/gtk/gtksourcecompletionproposal.h>
#include <nsp/gtk/gtksourcecompletionprovider.h>
#include <nsp/gtk/gtksourcehoverprovider.h>
#include <nsp/gtk/gtksourceindenter.h>
#include <nsp/gtk/gtksourcestyleschemechooser.h>


/* -----------NspGtkSourceEncoding ----------- */


#define  NspGtkSourceEncoding_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceencoding.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceEncoding inherits from GBoxed 
 */

int nsp_type_gtksourceencoding_id=0;
NspTypeGtkSourceEncoding *nsp_type_gtksourceencoding=NULL;

/*
 * Type object for NspGtkSourceEncoding 
 * all the instance of NspTypeGtkSourceEncoding share the same id. 
 * nsp_type_gtksourceencoding: is an instance of NspTypeGtkSourceEncoding 
 *    used for objects of NspGtkSourceEncoding type (i.e built with new_gtksourceencoding) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceEncoding *new_type_gtksourceencoding(type_mode mode)
{
  NspTypeGtkSourceEncoding *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceencoding != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceencoding;
    }
  if (( type =  malloc(sizeof(NspTypeGBoxed))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gboxed(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceencoding_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceencoding_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceencoding;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceencoding */ 

  top->s_type =  (s_type_func *) nsp_gtksourceencoding_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceencoding_type_short_string;
  /* top->create = (create_func*) int_gtksourceencoding_create;*/

  /* specific methods for gtksourceencoding */

  type->init = (init_func *) init_gtksourceencoding;

  /* 
   * NspGtkSourceEncoding interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceencoding_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceEncoding called nsp_type_gtksourceencoding
       */
      type->id =  nsp_type_gtksourceencoding_id = nsp_new_type_id();
      nsp_type_gtksourceencoding = type;
      if ( nsp_register_type(nsp_type_gtksourceencoding) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceencoding, GTK_SOURCE_TYPE_ENCODING);
      return ( mode == T_BASE ) ? type : new_type_gtksourceencoding(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceencoding_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceEncoding instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceencoding(NspGtkSourceEncoding *Obj,NspTypeGtkSourceEncoding *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceEncoding 
 */

NspGtkSourceEncoding *new_gtksourceencoding() 
{
  NspGtkSourceEncoding *loc;
  /* type must exists */
  nsp_type_gtksourceencoding = new_type_gtksourceencoding(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceEncoding)))== NULLGTKSOURCEENCODING) return loc;
  /* initialize object */
  if ( init_gtksourceencoding(loc,nsp_type_gtksourceencoding) == FAIL) return NULLGTKSOURCEENCODING;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceEncoding 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceencoding_type_name[]="GtkSourceEncoding";
static char gtksourceencoding_short_type_name[]="GtkSourceEncoding";

static char *nsp_gtksourceencoding_type_as_string(void)
{
  return(gtksourceencoding_type_name);
}

static char *nsp_gtksourceencoding_type_short_string(NspObject *v)
{
  return(gtksourceencoding_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceEncoding objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceEncoding   *nsp_gtksourceencoding_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceencoding_id)  == TRUE  ) return ((NspGtkSourceEncoding *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceencoding));
  return NULL;
}

int IsGtkSourceEncodingObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceencoding_id);
}

int IsGtkSourceEncoding(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceencoding_id);
}

NspGtkSourceEncoding  *GetGtkSourceEncodingCopy(Stack stack, int i)
{
  if (  GetGtkSourceEncoding(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceEncoding  *GetGtkSourceEncoding(Stack stack, int i)
{
  NspGtkSourceEncoding *M;
  if (( M = nsp_gtksourceencoding_object(NthObj(i))) == NULLGTKSOURCEENCODING)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for boxed 
 */

NspGtkSourceEncoding *gtksourceencoding_copy(NspGtkSourceEncoding *self)
{
  return gboxed_create(NVOID,((NspGBoxed *) self)->gtype,((NspGBoxed *) self)->boxed, TRUE, TRUE,
                              (NspTypeBase *) nsp_type_gtksourceencoding);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceEncoding
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_encoding_copy(NspGtkSourceEncoding *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
  ret =gtk_source_encoding_copy(NSP_GBOXED_GET(self, GtkSourceEncoding));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_encoding_free(NspGtkSourceEncoding *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
  gtk_source_encoding_free(NSP_GBOXED_GET(self, GtkSourceEncoding));
  return 0;
}

static int _wrap_gtk_source_encoding_get_charset(NspGtkSourceEncoding *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
  ret =gtk_source_encoding_get_charset(NSP_GBOXED_GET(self, GtkSourceEncoding));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_encoding_get_name(NspGtkSourceEncoding *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
  ret =gtk_source_encoding_get_name(NSP_GBOXED_GET(self, GtkSourceEncoding));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_encoding_to_string(NspGtkSourceEncoding *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
  ret =gtk_source_encoding_to_string(NSP_GBOXED_GET(self, GtkSourceEncoding));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static NspMethods gtksourceencoding_methods[] = {
  {"copy",(nsp_method *) _wrap_gtk_source_encoding_copy},
  {"free",(nsp_method *) _wrap_gtk_source_encoding_free},
  {"get_charset",(nsp_method *) _wrap_gtk_source_encoding_get_charset},
  {"get_name",(nsp_method *) _wrap_gtk_source_encoding_get_name},
  {"to_string",(nsp_method *) _wrap_gtk_source_encoding_to_string},
  { NULL, NULL}
};

static NspMethods *gtksourceencoding_get_methods(void) { return gtksourceencoding_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceencoding_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionProposal ----------- */


#define  NspGtkSourceCompletionProposal_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletionproposal.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionProposal inherits from GObject 
 */

int nsp_type_gtksourcecompletionproposal_id=0;
NspTypeGtkSourceCompletionProposal *nsp_type_gtksourcecompletionproposal=NULL;

/*
 * Type object for NspGtkSourceCompletionProposal 
 * all the instance of NspTypeGtkSourceCompletionProposal share the same id. 
 * nsp_type_gtksourcecompletionproposal: is an instance of NspTypeGtkSourceCompletionProposal 
 *    used for objects of NspGtkSourceCompletionProposal type (i.e built with new_gtksourcecompletionproposal) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionProposal *new_type_gtksourcecompletionproposal(type_mode mode)
{
  NspTypeGtkSourceCompletionProposal *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletionproposal != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletionproposal;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletionproposal_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletionproposal_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletionproposal;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletionproposal */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletionproposal_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletionproposal_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletionproposal_create;*/

  /* specific methods for gtksourcecompletionproposal */

  type->init = (init_func *) init_gtksourcecompletionproposal;

  /* 
   * NspGtkSourceCompletionProposal interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcecompletionproposal_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionProposal called nsp_type_gtksourcecompletionproposal
       */
      type->id =  nsp_type_gtksourcecompletionproposal_id = nsp_new_type_id();
      nsp_type_gtksourcecompletionproposal = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletionproposal) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletionproposal, GTK_SOURCE_TYPE_COMPLETION_PROPOSAL);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletionproposal(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletionproposal_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionProposal instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletionproposal(NspGtkSourceCompletionProposal *Obj,NspTypeGtkSourceCompletionProposal *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionProposal 
 */

NspGtkSourceCompletionProposal *new_gtksourcecompletionproposal() 
{
  NspGtkSourceCompletionProposal *loc;
  /* type must exists */
  nsp_type_gtksourcecompletionproposal = new_type_gtksourcecompletionproposal(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionProposal)))== NULLGTKSOURCECOMPLETIONPROPOSAL) return loc;
  /* initialize object */
  if ( init_gtksourcecompletionproposal(loc,nsp_type_gtksourcecompletionproposal) == FAIL) return NULLGTKSOURCECOMPLETIONPROPOSAL;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionProposal 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletionproposal_type_name[]="GtkSourceCompletionProposal";
static char gtksourcecompletionproposal_short_type_name[]="GtkSourceCompletionProposal";

static char *nsp_gtksourcecompletionproposal_type_as_string(void)
{
  return(gtksourcecompletionproposal_type_name);
}

static char *nsp_gtksourcecompletionproposal_type_short_string(NspObject *v)
{
  return(gtksourcecompletionproposal_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionProposal objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionProposal   *nsp_gtksourcecompletionproposal_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gtksourcecompletionproposal_id)   ) return ((NspGtkSourceCompletionProposal *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletionproposal));
  return NULL;
}

int IsGtkSourceCompletionProposalObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gtksourcecompletionproposal_id);
}

int IsGtkSourceCompletionProposal(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gtksourcecompletionproposal_id);
}

NspGtkSourceCompletionProposal  *GetGtkSourceCompletionProposalCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionProposal(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionProposal  *GetGtkSourceCompletionProposal(Stack stack, int i)
{
  NspGtkSourceCompletionProposal *M;
  if (( M = nsp_gtksourcecompletionproposal_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONPROPOSAL)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionProposal *gtksourcecompletionproposal_copy(NspGtkSourceCompletionProposal *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionproposal);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionproposal);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionProposal
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_completion_proposal_get_typed_text(NspGtkSourceCompletionProposal *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_proposal_get_typed_text(GTK_SOURCE_COMPLETION_PROPOSAL(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static NspMethods gtksourcecompletionproposal_methods[] = {
  {"get_typed_text",(nsp_method *) _wrap_gtk_source_completion_proposal_get_typed_text},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletionproposal_get_methods(void) { return gtksourcecompletionproposal_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletionproposal_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionProvider ----------- */


#define  NspGtkSourceCompletionProvider_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletionprovider.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionProvider inherits from GObject 
 */

int nsp_type_gtksourcecompletionprovider_id=0;
NspTypeGtkSourceCompletionProvider *nsp_type_gtksourcecompletionprovider=NULL;

/*
 * Type object for NspGtkSourceCompletionProvider 
 * all the instance of NspTypeGtkSourceCompletionProvider share the same id. 
 * nsp_type_gtksourcecompletionprovider: is an instance of NspTypeGtkSourceCompletionProvider 
 *    used for objects of NspGtkSourceCompletionProvider type (i.e built with new_gtksourcecompletionprovider) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionProvider *new_type_gtksourcecompletionprovider(type_mode mode)
{
  NspTypeGtkSourceCompletionProvider *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletionprovider != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletionprovider;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletionprovider_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletionprovider_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletionprovider;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletionprovider */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletionprovider_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletionprovider_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletionprovider_create;*/

  /* specific methods for gtksourcecompletionprovider */

  type->init = (init_func *) init_gtksourcecompletionprovider;

  /* 
   * NspGtkSourceCompletionProvider interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcecompletionprovider_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionProvider called nsp_type_gtksourcecompletionprovider
       */
      type->id =  nsp_type_gtksourcecompletionprovider_id = nsp_new_type_id();
      nsp_type_gtksourcecompletionprovider = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletionprovider) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletionprovider, GTK_SOURCE_TYPE_COMPLETION_PROVIDER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletionprovider(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletionprovider_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionProvider instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletionprovider(NspGtkSourceCompletionProvider *Obj,NspTypeGtkSourceCompletionProvider *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionProvider 
 */

NspGtkSourceCompletionProvider *new_gtksourcecompletionprovider() 
{
  NspGtkSourceCompletionProvider *loc;
  /* type must exists */
  nsp_type_gtksourcecompletionprovider = new_type_gtksourcecompletionprovider(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionProvider)))== NULLGTKSOURCECOMPLETIONPROVIDER) return loc;
  /* initialize object */
  if ( init_gtksourcecompletionprovider(loc,nsp_type_gtksourcecompletionprovider) == FAIL) return NULLGTKSOURCECOMPLETIONPROVIDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionProvider 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletionprovider_type_name[]="GtkSourceCompletionProvider";
static char gtksourcecompletionprovider_short_type_name[]="GtkSourceCompletionProvider";

static char *nsp_gtksourcecompletionprovider_type_as_string(void)
{
  return(gtksourcecompletionprovider_type_name);
}

static char *nsp_gtksourcecompletionprovider_type_short_string(NspObject *v)
{
  return(gtksourcecompletionprovider_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionProvider objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionProvider   *nsp_gtksourcecompletionprovider_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gtksourcecompletionprovider_id)   ) return ((NspGtkSourceCompletionProvider *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletionprovider));
  return NULL;
}

int IsGtkSourceCompletionProviderObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gtksourcecompletionprovider_id);
}

int IsGtkSourceCompletionProvider(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gtksourcecompletionprovider_id);
}

NspGtkSourceCompletionProvider  *GetGtkSourceCompletionProviderCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionProvider(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionProvider  *GetGtkSourceCompletionProvider(Stack stack, int i)
{
  NspGtkSourceCompletionProvider *M;
  if (( M = nsp_gtksourcecompletionprovider_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONPROVIDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionProvider *gtksourcecompletionprovider_copy(NspGtkSourceCompletionProvider *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionprovider);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionprovider);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionProvider
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_completion_provider_activate(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *context, *proposal;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletioncontext, &context, &nsp_type_gtksourcecompletionproposal, &proposal) == FAIL) return RET_BUG;
    gtk_source_completion_provider_activate(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),GTK_SOURCE_COMPLETION_CONTEXT(context->obj),GTK_SOURCE_COMPLETION_PROPOSAL(proposal->obj));
  return 0;
}

static int _wrap_gtk_source_completion_provider_display(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check,obj_check, t_end};
  NspGObject *context, *proposal, *cell;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletioncontext, &context, &nsp_type_gtksourcecompletionproposal, &proposal, &nsp_type_gtksourcecompletioncell, &cell) == FAIL) return RET_BUG;
    gtk_source_completion_provider_display(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),GTK_SOURCE_COMPLETION_CONTEXT(context->obj),GTK_SOURCE_COMPLETION_PROPOSAL(proposal->obj),GTK_SOURCE_COMPLETION_CELL(cell->obj));
  return 0;
}

static int _wrap_gtk_source_completion_provider_get_priority(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *context;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletioncontext, &context) == FAIL) return RET_BUG;
    ret =gtk_source_completion_provider_get_priority(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),GTK_SOURCE_COMPLETION_CONTEXT(context->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_provider_get_title(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_provider_get_title(GTK_SOURCE_COMPLETION_PROVIDER(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_completion_provider_is_trigger(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,s_int, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL;
  gunichar ch;
  int nsp_ch = 0, ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter, &nsp_ch) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
  ch = (gunichar)nsp_ch;
    ret =gtk_source_completion_provider_is_trigger(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),iter,ch);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_provider_key_activates(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check,s_int,obj, t_end};
  NspGObject *context, *proposal;
  int keyval, ret;
  GdkModifierType state;
  NspObject *nsp_state = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletioncontext, &context, &nsp_type_gtksourcecompletionproposal, &proposal, &keyval, &nsp_state) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_MODIFIER_TYPE, nsp_state, &state)==FAIL)
      return RET_BUG;
    ret =gtk_source_completion_provider_key_activates(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),GTK_SOURCE_COMPLETION_CONTEXT(context->obj),GTK_SOURCE_COMPLETION_PROPOSAL(proposal->obj),keyval,state);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_provider_populate_finish(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  GListModel *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gtk_source_completion_provider_populate_finish(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_provider_refilter(NspGtkSourceCompletionProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *context, *model;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletioncontext, &context, &nsp_type_glistmodel, &model) == FAIL) return RET_BUG;
    gtk_source_completion_provider_refilter(GTK_SOURCE_COMPLETION_PROVIDER(self->obj),GTK_SOURCE_COMPLETION_CONTEXT(context->obj),G_LIST_MODEL(model->obj));
  return 0;
}

static NspMethods gtksourcecompletionprovider_methods[] = {
  {"activate",(nsp_method *) _wrap_gtk_source_completion_provider_activate},
  {"display",(nsp_method *) _wrap_gtk_source_completion_provider_display},
  {"get_priority",(nsp_method *) _wrap_gtk_source_completion_provider_get_priority},
  {"get_title",(nsp_method *) _wrap_gtk_source_completion_provider_get_title},
  {"is_trigger",(nsp_method *) _wrap_gtk_source_completion_provider_is_trigger},
  {"key_activates",(nsp_method *) _wrap_gtk_source_completion_provider_key_activates},
  {"populate_finish",(nsp_method *) _wrap_gtk_source_completion_provider_populate_finish},
  {"refilter",(nsp_method *) _wrap_gtk_source_completion_provider_refilter},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletionprovider_get_methods(void) { return gtksourcecompletionprovider_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletionprovider_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceHoverProvider ----------- */


#define  NspGtkSourceHoverProvider_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcehoverprovider.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceHoverProvider inherits from GObject 
 */

int nsp_type_gtksourcehoverprovider_id=0;
NspTypeGtkSourceHoverProvider *nsp_type_gtksourcehoverprovider=NULL;

/*
 * Type object for NspGtkSourceHoverProvider 
 * all the instance of NspTypeGtkSourceHoverProvider share the same id. 
 * nsp_type_gtksourcehoverprovider: is an instance of NspTypeGtkSourceHoverProvider 
 *    used for objects of NspGtkSourceHoverProvider type (i.e built with new_gtksourcehoverprovider) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceHoverProvider *new_type_gtksourcehoverprovider(type_mode mode)
{
  NspTypeGtkSourceHoverProvider *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcehoverprovider != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcehoverprovider;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcehoverprovider_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcehoverprovider_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcehoverprovider;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcehoverprovider */ 

  top->s_type =  (s_type_func *) nsp_gtksourcehoverprovider_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcehoverprovider_type_short_string;
  /* top->create = (create_func*) int_gtksourcehoverprovider_create;*/

  /* specific methods for gtksourcehoverprovider */

  type->init = (init_func *) init_gtksourcehoverprovider;

  /* 
   * NspGtkSourceHoverProvider interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcehoverprovider_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceHoverProvider called nsp_type_gtksourcehoverprovider
       */
      type->id =  nsp_type_gtksourcehoverprovider_id = nsp_new_type_id();
      nsp_type_gtksourcehoverprovider = type;
      if ( nsp_register_type(nsp_type_gtksourcehoverprovider) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcehoverprovider, GTK_SOURCE_TYPE_HOVER_PROVIDER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcehoverprovider(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcehoverprovider_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceHoverProvider instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcehoverprovider(NspGtkSourceHoverProvider *Obj,NspTypeGtkSourceHoverProvider *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceHoverProvider 
 */

NspGtkSourceHoverProvider *new_gtksourcehoverprovider() 
{
  NspGtkSourceHoverProvider *loc;
  /* type must exists */
  nsp_type_gtksourcehoverprovider = new_type_gtksourcehoverprovider(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceHoverProvider)))== NULLGTKSOURCEHOVERPROVIDER) return loc;
  /* initialize object */
  if ( init_gtksourcehoverprovider(loc,nsp_type_gtksourcehoverprovider) == FAIL) return NULLGTKSOURCEHOVERPROVIDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceHoverProvider 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcehoverprovider_type_name[]="GtkSourceHoverProvider";
static char gtksourcehoverprovider_short_type_name[]="GtkSourceHoverProvider";

static char *nsp_gtksourcehoverprovider_type_as_string(void)
{
  return(gtksourcehoverprovider_type_name);
}

static char *nsp_gtksourcehoverprovider_type_short_string(NspObject *v)
{
  return(gtksourcehoverprovider_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceHoverProvider objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceHoverProvider   *nsp_gtksourcehoverprovider_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gtksourcehoverprovider_id)   ) return ((NspGtkSourceHoverProvider *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcehoverprovider));
  return NULL;
}

int IsGtkSourceHoverProviderObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gtksourcehoverprovider_id);
}

int IsGtkSourceHoverProvider(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gtksourcehoverprovider_id);
}

NspGtkSourceHoverProvider  *GetGtkSourceHoverProviderCopy(Stack stack, int i)
{
  if (  GetGtkSourceHoverProvider(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceHoverProvider  *GetGtkSourceHoverProvider(Stack stack, int i)
{
  NspGtkSourceHoverProvider *M;
  if (( M = nsp_gtksourcehoverprovider_object(NthObj(i))) == NULLGTKSOURCEHOVERPROVIDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceHoverProvider *gtksourcehoverprovider_copy(NspGtkSourceHoverProvider *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehoverprovider);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehoverprovider);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceHoverProvider
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_hover_provider_populate_finish(NspGtkSourceHoverProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gtk_source_hover_provider_populate_finish(GTK_SOURCE_HOVER_PROVIDER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourcehoverprovider_methods[] = {
  {"populate_finish",(nsp_method *) _wrap_gtk_source_hover_provider_populate_finish},
  { NULL, NULL}
};

static NspMethods *gtksourcehoverprovider_get_methods(void) { return gtksourcehoverprovider_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcehoverprovider_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceIndenter ----------- */


#define  NspGtkSourceIndenter_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceindenter.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceIndenter inherits from GObject 
 */

int nsp_type_gtksourceindenter_id=0;
NspTypeGtkSourceIndenter *nsp_type_gtksourceindenter=NULL;

/*
 * Type object for NspGtkSourceIndenter 
 * all the instance of NspTypeGtkSourceIndenter share the same id. 
 * nsp_type_gtksourceindenter: is an instance of NspTypeGtkSourceIndenter 
 *    used for objects of NspGtkSourceIndenter type (i.e built with new_gtksourceindenter) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceIndenter *new_type_gtksourceindenter(type_mode mode)
{
  NspTypeGtkSourceIndenter *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceindenter != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceindenter;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceindenter_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceindenter_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceindenter;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceindenter */ 

  top->s_type =  (s_type_func *) nsp_gtksourceindenter_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceindenter_type_short_string;
  /* top->create = (create_func*) int_gtksourceindenter_create;*/

  /* specific methods for gtksourceindenter */

  type->init = (init_func *) init_gtksourceindenter;

  /* 
   * NspGtkSourceIndenter interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceindenter_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceIndenter called nsp_type_gtksourceindenter
       */
      type->id =  nsp_type_gtksourceindenter_id = nsp_new_type_id();
      nsp_type_gtksourceindenter = type;
      if ( nsp_register_type(nsp_type_gtksourceindenter) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceindenter, GTK_SOURCE_TYPE_INDENTER);
      return ( mode == T_BASE ) ? type : new_type_gtksourceindenter(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceindenter_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceIndenter instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceindenter(NspGtkSourceIndenter *Obj,NspTypeGtkSourceIndenter *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceIndenter 
 */

NspGtkSourceIndenter *new_gtksourceindenter() 
{
  NspGtkSourceIndenter *loc;
  /* type must exists */
  nsp_type_gtksourceindenter = new_type_gtksourceindenter(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceIndenter)))== NULLGTKSOURCEINDENTER) return loc;
  /* initialize object */
  if ( init_gtksourceindenter(loc,nsp_type_gtksourceindenter) == FAIL) return NULLGTKSOURCEINDENTER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceIndenter 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceindenter_type_name[]="GtkSourceIndenter";
static char gtksourceindenter_short_type_name[]="GtkSourceIndenter";

static char *nsp_gtksourceindenter_type_as_string(void)
{
  return(gtksourceindenter_type_name);
}

static char *nsp_gtksourceindenter_type_short_string(NspObject *v)
{
  return(gtksourceindenter_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceIndenter objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceIndenter   *nsp_gtksourceindenter_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gtksourceindenter_id)   ) return ((NspGtkSourceIndenter *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceindenter));
  return NULL;
}

int IsGtkSourceIndenterObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gtksourceindenter_id);
}

int IsGtkSourceIndenter(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gtksourceindenter_id);
}

NspGtkSourceIndenter  *GetGtkSourceIndenterCopy(Stack stack, int i)
{
  if (  GetGtkSourceIndenter(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceIndenter  *GetGtkSourceIndenter(Stack stack, int i)
{
  NspGtkSourceIndenter *M;
  if (( M = nsp_gtksourceindenter_object(NthObj(i))) == NULLGTKSOURCEINDENTER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceIndenter *gtksourceindenter_copy(NspGtkSourceIndenter *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceindenter);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceindenter);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceIndenter
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 537 "codegen-4.0/gtksource.override"
#line 538 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_indenter_indent(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *p_view;
  NspGBoxed *p_iter;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceview, &p_view, &nsp_type_gtktextiter, &p_iter) == FAIL) return RET_BUG;
  gtk_source_indenter_indent((GtkSourceIndenter *) self->obj, (GtkSourceView *) p_view->obj, NSP_GBOXED_GET(p_iter, GtkTextIter));
  return 0;
}
#line 1336 "gtksource.c"


static int _wrap_gtk_source_indenter_is_trigger(NspGtkSourceIndenter *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj,obj,s_int, t_end};
  NspGObject *view;
  GtkTextIter *location = NULL;
  NspObject *nsp_location = NULL, *nsp_state = NULL;
  GdkModifierType state;
  int keyval, ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceview, &view, &nsp_location, &nsp_state, &keyval) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_location, GTK_TYPE_TEXT_ITER))
      location = nspg_boxed_get(nsp_location, GtkTextIter);
  else {
      Scierror( "Error: location should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_flags_get_value(GDK_TYPE_MODIFIER_TYPE, nsp_state, &state)==FAIL)
      return RET_BUG;
    ret =gtk_source_indenter_is_trigger(GTK_SOURCE_INDENTER(self->obj),GTK_SOURCE_VIEW(view->obj),location,state,keyval);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourceindenter_methods[] = {
  {"indent",(nsp_method *) _wrap_gtk_source_indenter_indent},
  {"is_trigger",(nsp_method *) _wrap_gtk_source_indenter_is_trigger},
  { NULL, NULL}
};

static NspMethods *gtksourceindenter_get_methods(void) { return gtksourceindenter_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceindenter_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleSchemeChooser ----------- */


#define  NspGtkSourceStyleSchemeChooser_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyleschemechooser.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleSchemeChooser inherits from GObject 
 */

int nsp_type_gtksourcestyleschemechooser_id=0;
NspTypeGtkSourceStyleSchemeChooser *nsp_type_gtksourcestyleschemechooser=NULL;

/*
 * Type object for NspGtkSourceStyleSchemeChooser 
 * all the instance of NspTypeGtkSourceStyleSchemeChooser share the same id. 
 * nsp_type_gtksourcestyleschemechooser: is an instance of NspTypeGtkSourceStyleSchemeChooser 
 *    used for objects of NspGtkSourceStyleSchemeChooser type (i.e built with new_gtksourcestyleschemechooser) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleSchemeChooser *new_type_gtksourcestyleschemechooser(type_mode mode)
{
  NspTypeGtkSourceStyleSchemeChooser *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyleschemechooser != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyleschemechooser;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyleschemechooser_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyleschemechooser_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyleschemechooser;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyleschemechooser */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyleschemechooser_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyleschemechooser_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyleschemechooser_create;*/

  /* specific methods for gtksourcestyleschemechooser */

  type->init = (init_func *) init_gtksourcestyleschemechooser;

  /* 
   * NspGtkSourceStyleSchemeChooser interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcestyleschemechooser_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleSchemeChooser called nsp_type_gtksourcestyleschemechooser
       */
      type->id =  nsp_type_gtksourcestyleschemechooser_id = nsp_new_type_id();
      nsp_type_gtksourcestyleschemechooser = type;
      if ( nsp_register_type(nsp_type_gtksourcestyleschemechooser) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyleschemechooser, GTK_SOURCE_TYPE_STYLE_SCHEME_CHOOSER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyleschemechooser(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyleschemechooser_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleSchemeChooser instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyleschemechooser(NspGtkSourceStyleSchemeChooser *Obj,NspTypeGtkSourceStyleSchemeChooser *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleSchemeChooser 
 */

NspGtkSourceStyleSchemeChooser *new_gtksourcestyleschemechooser() 
{
  NspGtkSourceStyleSchemeChooser *loc;
  /* type must exists */
  nsp_type_gtksourcestyleschemechooser = new_type_gtksourcestyleschemechooser(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleSchemeChooser)))== NULLGTKSOURCESTYLESCHEMECHOOSER) return loc;
  /* initialize object */
  if ( init_gtksourcestyleschemechooser(loc,nsp_type_gtksourcestyleschemechooser) == FAIL) return NULLGTKSOURCESTYLESCHEMECHOOSER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleSchemeChooser 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyleschemechooser_type_name[]="GtkSourceStyleSchemeChooser";
static char gtksourcestyleschemechooser_short_type_name[]="GtkSourceStyleSchemeChooser";

static char *nsp_gtksourcestyleschemechooser_type_as_string(void)
{
  return(gtksourcestyleschemechooser_type_name);
}

static char *nsp_gtksourcestyleschemechooser_type_short_string(NspObject *v)
{
  return(gtksourcestyleschemechooser_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleSchemeChooser objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleSchemeChooser   *nsp_gtksourcestyleschemechooser_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_implements (O,nsp_type_gtksourcestyleschemechooser_id)   ) return ((NspGtkSourceStyleSchemeChooser *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyleschemechooser));
  return NULL;
}

int IsGtkSourceStyleSchemeChooserObj(Stack stack, int i)
{
  return nsp_object_implements(NthObj(i),nsp_type_gtksourcestyleschemechooser_id);
}

int IsGtkSourceStyleSchemeChooser(NspObject *O)
{
  return nsp_object_implements(O,nsp_type_gtksourcestyleschemechooser_id);
}

NspGtkSourceStyleSchemeChooser  *GetGtkSourceStyleSchemeChooserCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleSchemeChooser(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleSchemeChooser  *GetGtkSourceStyleSchemeChooser(Stack stack, int i)
{
  NspGtkSourceStyleSchemeChooser *M;
  if (( M = nsp_gtksourcestyleschemechooser_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEMECHOOSER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleSchemeChooser *gtksourcestyleschemechooser_copy(NspGtkSourceStyleSchemeChooser *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooser);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooser);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleSchemeChooser
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_style_scheme_chooser_get_style_scheme(NspGtkSourceStyleSchemeChooser *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceStyleScheme *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_chooser_get_style_scheme(GTK_SOURCE_STYLE_SCHEME_CHOOSER(self->obj));
  nsp_type_gtksourcestylescheme = new_type_gtksourcestylescheme(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestylescheme))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_chooser_set_style_scheme(NspGtkSourceStyleSchemeChooser *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *scheme;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcestylescheme, &scheme) == FAIL) return RET_BUG;
    gtk_source_style_scheme_chooser_set_style_scheme(GTK_SOURCE_STYLE_SCHEME_CHOOSER(self->obj),GTK_SOURCE_STYLE_SCHEME(scheme->obj));
  return 0;
}

static NspMethods gtksourcestyleschemechooser_methods[] = {
  {"get_style_scheme",(nsp_method *) _wrap_gtk_source_style_scheme_chooser_get_style_scheme},
  {"set_style_scheme",(nsp_method *) _wrap_gtk_source_style_scheme_chooser_set_style_scheme},
  { NULL, NULL}
};

static NspMethods *gtksourcestyleschemechooser_get_methods(void) { return gtksourcestyleschemechooser_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyleschemechooser_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceAnnotation ----------- */


#define  NspGtkSourceAnnotation_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceannotation.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceAnnotation inherits from GObject 
 */

int nsp_type_gtksourceannotation_id=0;
NspTypeGtkSourceAnnotation *nsp_type_gtksourceannotation=NULL;

/*
 * Type object for NspGtkSourceAnnotation 
 * all the instance of NspTypeGtkSourceAnnotation share the same id. 
 * nsp_type_gtksourceannotation: is an instance of NspTypeGtkSourceAnnotation 
 *    used for objects of NspGtkSourceAnnotation type (i.e built with new_gtksourceannotation) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceAnnotation *new_type_gtksourceannotation(type_mode mode)
{
  NspTypeGtkSourceAnnotation *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceannotation != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceannotation;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceannotation_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceannotation_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceannotation;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceannotation */ 

  top->s_type =  (s_type_func *) nsp_gtksourceannotation_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceannotation_type_short_string;
  /* top->create = (create_func*) int_gtksourceannotation_create;*/

  /* specific methods for gtksourceannotation */

  type->init = (init_func *) init_gtksourceannotation;

  /* 
   * NspGtkSourceAnnotation interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceannotation_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceAnnotation called nsp_type_gtksourceannotation
       */
      type->id =  nsp_type_gtksourceannotation_id = nsp_new_type_id();
      nsp_type_gtksourceannotation = type;
      if ( nsp_register_type(nsp_type_gtksourceannotation) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceannotation, GTK_SOURCE_TYPE_ANNOTATION);
      return ( mode == T_BASE ) ? type : new_type_gtksourceannotation(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceannotation_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceAnnotation instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceannotation(NspGtkSourceAnnotation *Obj,NspTypeGtkSourceAnnotation *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceAnnotation 
 */

NspGtkSourceAnnotation *new_gtksourceannotation() 
{
  NspGtkSourceAnnotation *loc;
  /* type must exists */
  nsp_type_gtksourceannotation = new_type_gtksourceannotation(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceAnnotation)))== NULLGTKSOURCEANNOTATION) return loc;
  /* initialize object */
  if ( init_gtksourceannotation(loc,nsp_type_gtksourceannotation) == FAIL) return NULLGTKSOURCEANNOTATION;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceAnnotation 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceannotation_type_name[]="GtkSourceAnnotation";
static char gtksourceannotation_short_type_name[]="GtkSourceAnnotation";

static char *nsp_gtksourceannotation_type_as_string(void)
{
  return(gtksourceannotation_type_name);
}

static char *nsp_gtksourceannotation_type_short_string(NspObject *v)
{
  return(gtksourceannotation_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceAnnotation objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceAnnotation   *nsp_gtksourceannotation_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceannotation_id)  == TRUE  ) return ((NspGtkSourceAnnotation *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceannotation));
  return NULL;
}

int IsGtkSourceAnnotationObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceannotation_id);
}

int IsGtkSourceAnnotation(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceannotation_id);
}

NspGtkSourceAnnotation  *GetGtkSourceAnnotationCopy(Stack stack, int i)
{
  if (  GetGtkSourceAnnotation(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceAnnotation  *GetGtkSourceAnnotation(Stack stack, int i)
{
  NspGtkSourceAnnotation *M;
  if (( M = nsp_gtksourceannotation_object(NthObj(i))) == NULLGTKSOURCEANNOTATION)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceAnnotation *gtksourceannotation_copy(NspGtkSourceAnnotation *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotation);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotation);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceAnnotation
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_annotation_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,obj_check,s_int,obj, t_end};
  char *description;
  NspGObject *icon;
  int line;
  GtkSourceAnnotationStyle style;
  NspObject *nsp_style = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&description, &nsp_type_gicon, &icon, &line, &nsp_style) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_ANNOTATION_STYLE, nsp_style, &style)== FAIL)
      return RET_BUG;
  if ((ret = (GObject *)gtk_source_annotation_new(description,G_ICON(icon->obj),line,style))== NULL) return RET_BUG;

  nsp_type_gtksourceannotation = new_type_gtksourceannotation(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceannotation);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_annotation_get_description(NspGtkSourceAnnotation *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_annotation_get_description(GTK_SOURCE_ANNOTATION(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_annotation_get_icon(NspGtkSourceAnnotation *self,Stack stack,int rhs,int opt,int lhs)
{
  GIcon *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_annotation_get_icon(GTK_SOURCE_ANNOTATION(self->obj));
  nsp_type_gicon = new_type_gicon(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gicon))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_annotation_get_line(NspGtkSourceAnnotation *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_annotation_get_line(GTK_SOURCE_ANNOTATION(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_annotation_get_style(NspGtkSourceAnnotation *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_annotation_get_style(GTK_SOURCE_ANNOTATION(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourceannotation_methods[] = {
  {"get_description",(nsp_method *) _wrap_gtk_source_annotation_get_description},
  {"get_icon",(nsp_method *) _wrap_gtk_source_annotation_get_icon},
  {"get_line",(nsp_method *) _wrap_gtk_source_annotation_get_line},
  {"get_style",(nsp_method *) _wrap_gtk_source_annotation_get_style},
  { NULL, NULL}
};

static NspMethods *gtksourceannotation_get_methods(void) { return gtksourceannotation_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceannotation_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceAnnotationProvider ----------- */


#define  NspGtkSourceAnnotationProvider_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceannotationprovider.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceAnnotationProvider inherits from GObject 
 */

int nsp_type_gtksourceannotationprovider_id=0;
NspTypeGtkSourceAnnotationProvider *nsp_type_gtksourceannotationprovider=NULL;

/*
 * Type object for NspGtkSourceAnnotationProvider 
 * all the instance of NspTypeGtkSourceAnnotationProvider share the same id. 
 * nsp_type_gtksourceannotationprovider: is an instance of NspTypeGtkSourceAnnotationProvider 
 *    used for objects of NspGtkSourceAnnotationProvider type (i.e built with new_gtksourceannotationprovider) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceAnnotationProvider *new_type_gtksourceannotationprovider(type_mode mode)
{
  NspTypeGtkSourceAnnotationProvider *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceannotationprovider != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceannotationprovider;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceannotationprovider_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceannotationprovider_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceannotationprovider;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceannotationprovider */ 

  top->s_type =  (s_type_func *) nsp_gtksourceannotationprovider_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceannotationprovider_type_short_string;
  /* top->create = (create_func*) int_gtksourceannotationprovider_create;*/

  /* specific methods for gtksourceannotationprovider */

  type->init = (init_func *) init_gtksourceannotationprovider;

  /* 
   * NspGtkSourceAnnotationProvider interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceannotationprovider_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceAnnotationProvider called nsp_type_gtksourceannotationprovider
       */
      type->id =  nsp_type_gtksourceannotationprovider_id = nsp_new_type_id();
      nsp_type_gtksourceannotationprovider = type;
      if ( nsp_register_type(nsp_type_gtksourceannotationprovider) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceannotationprovider, GTK_SOURCE_TYPE_ANNOTATION_PROVIDER);
      return ( mode == T_BASE ) ? type : new_type_gtksourceannotationprovider(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceannotationprovider_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceAnnotationProvider instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceannotationprovider(NspGtkSourceAnnotationProvider *Obj,NspTypeGtkSourceAnnotationProvider *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceAnnotationProvider 
 */

NspGtkSourceAnnotationProvider *new_gtksourceannotationprovider() 
{
  NspGtkSourceAnnotationProvider *loc;
  /* type must exists */
  nsp_type_gtksourceannotationprovider = new_type_gtksourceannotationprovider(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceAnnotationProvider)))== NULLGTKSOURCEANNOTATIONPROVIDER) return loc;
  /* initialize object */
  if ( init_gtksourceannotationprovider(loc,nsp_type_gtksourceannotationprovider) == FAIL) return NULLGTKSOURCEANNOTATIONPROVIDER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceAnnotationProvider 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceannotationprovider_type_name[]="GtkSourceAnnotationProvider";
static char gtksourceannotationprovider_short_type_name[]="GtkSourceAnnotationProvider";

static char *nsp_gtksourceannotationprovider_type_as_string(void)
{
  return(gtksourceannotationprovider_type_name);
}

static char *nsp_gtksourceannotationprovider_type_short_string(NspObject *v)
{
  return(gtksourceannotationprovider_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceAnnotationProvider objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceAnnotationProvider   *nsp_gtksourceannotationprovider_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceannotationprovider_id)  == TRUE  ) return ((NspGtkSourceAnnotationProvider *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceannotationprovider));
  return NULL;
}

int IsGtkSourceAnnotationProviderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceannotationprovider_id);
}

int IsGtkSourceAnnotationProvider(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceannotationprovider_id);
}

NspGtkSourceAnnotationProvider  *GetGtkSourceAnnotationProviderCopy(Stack stack, int i)
{
  if (  GetGtkSourceAnnotationProvider(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceAnnotationProvider  *GetGtkSourceAnnotationProvider(Stack stack, int i)
{
  NspGtkSourceAnnotationProvider *M;
  if (( M = nsp_gtksourceannotationprovider_object(NthObj(i))) == NULLGTKSOURCEANNOTATIONPROVIDER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceAnnotationProvider *gtksourceannotationprovider_copy(NspGtkSourceAnnotationProvider *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotationprovider);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotationprovider);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceAnnotationProvider
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_annotation_provider_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_annotation_provider_new())== NULL) return RET_BUG;

  nsp_type_gtksourceannotationprovider = new_type_gtksourceannotationprovider(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceannotationprovider);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_annotation_provider_add_annotation(NspGtkSourceAnnotationProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *annotation;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceannotation, &annotation) == FAIL) return RET_BUG;
    gtk_source_annotation_provider_add_annotation(GTK_SOURCE_ANNOTATION_PROVIDER(self->obj),GTK_SOURCE_ANNOTATION(annotation->obj));
  return 0;
}

static int _wrap_gtk_source_annotation_provider_populate_hover_finish(NspGtkSourceAnnotationProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gtk_source_annotation_provider_populate_hover_finish(GTK_SOURCE_ANNOTATION_PROVIDER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_annotation_provider_remove_all(NspGtkSourceAnnotationProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_annotation_provider_remove_all(GTK_SOURCE_ANNOTATION_PROVIDER(self->obj));
  return 0;
}

static int _wrap_gtk_source_annotation_provider_remove_annotation(NspGtkSourceAnnotationProvider *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *annotation;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceannotation, &annotation) == FAIL) return RET_BUG;
    ret =gtk_source_annotation_provider_remove_annotation(GTK_SOURCE_ANNOTATION_PROVIDER(self->obj),GTK_SOURCE_ANNOTATION(annotation->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourceannotationprovider_methods[] = {
  {"add_annotation",(nsp_method *) _wrap_gtk_source_annotation_provider_add_annotation},
  {"populate_hover_finish",(nsp_method *) _wrap_gtk_source_annotation_provider_populate_hover_finish},
  {"remove_all",(nsp_method *) _wrap_gtk_source_annotation_provider_remove_all},
  {"remove_annotation",(nsp_method *) _wrap_gtk_source_annotation_provider_remove_annotation},
  { NULL, NULL}
};

static NspMethods *gtksourceannotationprovider_get_methods(void) { return gtksourceannotationprovider_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceannotationprovider_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceAnnotations ----------- */


#define  NspGtkSourceAnnotations_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceannotations.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceAnnotations inherits from GObject 
 */

int nsp_type_gtksourceannotations_id=0;
NspTypeGtkSourceAnnotations *nsp_type_gtksourceannotations=NULL;

/*
 * Type object for NspGtkSourceAnnotations 
 * all the instance of NspTypeGtkSourceAnnotations share the same id. 
 * nsp_type_gtksourceannotations: is an instance of NspTypeGtkSourceAnnotations 
 *    used for objects of NspGtkSourceAnnotations type (i.e built with new_gtksourceannotations) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceAnnotations *new_type_gtksourceannotations(type_mode mode)
{
  NspTypeGtkSourceAnnotations *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceannotations != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceannotations;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceannotations_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceannotations_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceannotations;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceannotations */ 

  top->s_type =  (s_type_func *) nsp_gtksourceannotations_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceannotations_type_short_string;
  /* top->create = (create_func*) int_gtksourceannotations_create;*/

  /* specific methods for gtksourceannotations */

  type->init = (init_func *) init_gtksourceannotations;

  /* 
   * NspGtkSourceAnnotations interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceannotations_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceAnnotations called nsp_type_gtksourceannotations
       */
      type->id =  nsp_type_gtksourceannotations_id = nsp_new_type_id();
      nsp_type_gtksourceannotations = type;
      if ( nsp_register_type(nsp_type_gtksourceannotations) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceannotations, GTK_SOURCE_TYPE_ANNOTATIONS);
      return ( mode == T_BASE ) ? type : new_type_gtksourceannotations(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceannotations_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceAnnotations instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceannotations(NspGtkSourceAnnotations *Obj,NspTypeGtkSourceAnnotations *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceAnnotations 
 */

NspGtkSourceAnnotations *new_gtksourceannotations() 
{
  NspGtkSourceAnnotations *loc;
  /* type must exists */
  nsp_type_gtksourceannotations = new_type_gtksourceannotations(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceAnnotations)))== NULLGTKSOURCEANNOTATIONS) return loc;
  /* initialize object */
  if ( init_gtksourceannotations(loc,nsp_type_gtksourceannotations) == FAIL) return NULLGTKSOURCEANNOTATIONS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceAnnotations 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceannotations_type_name[]="GtkSourceAnnotations";
static char gtksourceannotations_short_type_name[]="GtkSourceAnnotations";

static char *nsp_gtksourceannotations_type_as_string(void)
{
  return(gtksourceannotations_type_name);
}

static char *nsp_gtksourceannotations_type_short_string(NspObject *v)
{
  return(gtksourceannotations_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceAnnotations objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceAnnotations   *nsp_gtksourceannotations_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceannotations_id)  == TRUE  ) return ((NspGtkSourceAnnotations *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceannotations));
  return NULL;
}

int IsGtkSourceAnnotationsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceannotations_id);
}

int IsGtkSourceAnnotations(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceannotations_id);
}

NspGtkSourceAnnotations  *GetGtkSourceAnnotationsCopy(Stack stack, int i)
{
  if (  GetGtkSourceAnnotations(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceAnnotations  *GetGtkSourceAnnotations(Stack stack, int i)
{
  NspGtkSourceAnnotations *M;
  if (( M = nsp_gtksourceannotations_object(NthObj(i))) == NULLGTKSOURCEANNOTATIONS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceAnnotations *gtksourceannotations_copy(NspGtkSourceAnnotations *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotations);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceannotations);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceAnnotations
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_annotations_add_provider(NspGtkSourceAnnotations *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceannotationprovider, &provider) == FAIL) return RET_BUG;
    gtk_source_annotations_add_provider(GTK_SOURCE_ANNOTATIONS(self->obj),GTK_SOURCE_ANNOTATION_PROVIDER(provider->obj));
  return 0;
}

static int _wrap_gtk_source_annotations_remove_provider(NspGtkSourceAnnotations *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceannotationprovider, &provider) == FAIL) return RET_BUG;
    ret =gtk_source_annotations_remove_provider(GTK_SOURCE_ANNOTATIONS(self->obj),GTK_SOURCE_ANNOTATION_PROVIDER(provider->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourceannotations_methods[] = {
  {"add_provider",(nsp_method *) _wrap_gtk_source_annotations_add_provider},
  {"remove_provider",(nsp_method *) _wrap_gtk_source_annotations_remove_provider},
  { NULL, NULL}
};

static NspMethods *gtksourceannotations_get_methods(void) { return gtksourceannotations_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceannotations_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceBuffer ----------- */


#define  NspGtkSourceBuffer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcebuffer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceBuffer inherits from GtkTextBuffer 
 */

int nsp_type_gtksourcebuffer_id=0;
NspTypeGtkSourceBuffer *nsp_type_gtksourcebuffer=NULL;

/*
 * Type object for NspGtkSourceBuffer 
 * all the instance of NspTypeGtkSourceBuffer share the same id. 
 * nsp_type_gtksourcebuffer: is an instance of NspTypeGtkSourceBuffer 
 *    used for objects of NspGtkSourceBuffer type (i.e built with new_gtksourcebuffer) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceBuffer *new_type_gtksourcebuffer(type_mode mode)
{
  NspTypeGtkSourceBuffer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcebuffer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcebuffer;
    }
  if (( type =  malloc(sizeof(NspTypeGtkTextBuffer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtktextbuffer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcebuffer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcebuffer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcebuffer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcebuffer */ 

  top->s_type =  (s_type_func *) nsp_gtksourcebuffer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcebuffer_type_short_string;
  /* top->create = (create_func*) int_gtksourcebuffer_create;*/

  /* specific methods for gtksourcebuffer */

  type->init = (init_func *) init_gtksourcebuffer;

  /* 
   * NspGtkSourceBuffer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcebuffer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceBuffer called nsp_type_gtksourcebuffer
       */
      type->id =  nsp_type_gtksourcebuffer_id = nsp_new_type_id();
      nsp_type_gtksourcebuffer = type;
      if ( nsp_register_type(nsp_type_gtksourcebuffer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcebuffer, GTK_SOURCE_TYPE_BUFFER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcebuffer(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcebuffer_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceBuffer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcebuffer(NspGtkSourceBuffer *Obj,NspTypeGtkSourceBuffer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceBuffer 
 */

NspGtkSourceBuffer *new_gtksourcebuffer() 
{
  NspGtkSourceBuffer *loc;
  /* type must exists */
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceBuffer)))== NULLGTKSOURCEBUFFER) return loc;
  /* initialize object */
  if ( init_gtksourcebuffer(loc,nsp_type_gtksourcebuffer) == FAIL) return NULLGTKSOURCEBUFFER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceBuffer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcebuffer_type_name[]="GtkSourceBuffer";
static char gtksourcebuffer_short_type_name[]="GtkSourceBuffer";

static char *nsp_gtksourcebuffer_type_as_string(void)
{
  return(gtksourcebuffer_type_name);
}

static char *nsp_gtksourcebuffer_type_short_string(NspObject *v)
{
  return(gtksourcebuffer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceBuffer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceBuffer   *nsp_gtksourcebuffer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcebuffer_id)  == TRUE  ) return ((NspGtkSourceBuffer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcebuffer));
  return NULL;
}

int IsGtkSourceBufferObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcebuffer_id);
}

int IsGtkSourceBuffer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcebuffer_id);
}

NspGtkSourceBuffer  *GetGtkSourceBufferCopy(Stack stack, int i)
{
  if (  GetGtkSourceBuffer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceBuffer  *GetGtkSourceBuffer(Stack stack, int i)
{
  NspGtkSourceBuffer *M;
  if (( M = nsp_gtksourcebuffer_object(NthObj(i))) == NULLGTKSOURCEBUFFER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceBuffer *gtksourcebuffer_copy(NspGtkSourceBuffer *self)
{
  /* return gtktextbuffer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcebuffer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcebuffer);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceBuffer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_buffer_new_with_language (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *language;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcelanguage, &language) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_buffer_new_with_language(GTK_SOURCE_LANGUAGE(language->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_buffer_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {new_opts, t_end};
  nsp_option opts[] = {
	{"table",obj,NULLOBJ,-1},
	{NULL,t_end,NULLOBJ,-1} };
  GtkTextTagTable *table = NULL;
  NspGObject *nsp_table = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,opts, &nsp_table) == FAIL) return RET_BUG;
  if ( nsp_table != NULL ) {
    if ( IsGtkTextTagTable((NspObject *)nsp_table))
      table = GTK_TEXT_TAG_TABLE(nsp_table->obj);
    else if (! IsNone((NspObject *)nsp_table)) {
         Scierror( "Error: table should be a GtkTextTagTable or None\n");
         return RET_BUG;
    }
  }
  if ((ret = (GObject *)gtk_source_buffer_new(table))== NULL) return RET_BUG;

  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 6 "codegen-4.0/gtksource.override"
#line 7 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_buffer_backward_iter_to_source_mark(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,string, t_end};
  NspGBoxed *p_iter;
  char *p_category;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter, &p_category) == FAIL) return RET_BUG;
  ret = gtk_source_buffer_backward_iter_to_source_mark((GtkSourceBuffer *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), p_category);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 2610 "gtksource.c"


static int _wrap_gtk_source_buffer_change_case(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj, t_end};
  GtkSourceChangeCaseType case_type;
  NspObject *nsp_case_type = NULL, *nsp_start = NULL, *nsp_end = NULL;
  GtkTextIter *start = NULL, *end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_case_type, &nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_CHANGE_CASE_TYPE, nsp_case_type, &case_type)== FAIL)
      return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_buffer_change_case(GTK_SOURCE_BUFFER(self->obj),case_type,start,end);
  return 0;
}

static int _wrap_gtk_source_buffer_create_source_mark(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string,obj, t_end};
  char *name, *category;
  GtkTextIter *where = NULL;
  NspObject *nsp_where = NULL, *nsp_ret;
  GtkSourceMark *ret;
  if ( GetArgs(stack,rhs,opt,T,&name, &category, &nsp_where) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_where, GTK_TYPE_TEXT_ITER))
      where = nspg_boxed_get(nsp_where, GtkTextIter);
  else {
      Scierror( "Error: where should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_buffer_create_source_mark(GTK_SOURCE_BUFFER(self->obj),name,category,where);
  nsp_type_gtksourcemark = new_type_gtksourcemark(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemark))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_buffer_ensure_highlight(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_buffer_ensure_highlight(GTK_SOURCE_BUFFER(self->obj),start,end);
  return 0;
}

#line 24 "codegen-4.0/gtksource.override"
#line 25 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_buffer_forward_iter_to_source_mark(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,string, t_end};
  NspGBoxed *p_iter;
  char *p_category;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter, &p_category) == FAIL) return RET_BUG;
  ret = gtk_source_buffer_forward_iter_to_source_mark((GtkSourceBuffer *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), p_category);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 2698 "gtksource.c"


static int _wrap_gtk_source_buffer_get_context_classes_at_iter(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL, *nsp_ret;
  gchar **ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_buffer_get_context_classes_at_iter(GTK_SOURCE_BUFFER(self->obj),iter);
  nsp_ret = (NspObject *) nsp_smatrix_create_from_table(ret);
  g_strfreev(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_buffer_get_highlight_matching_brackets(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_highlight_matching_brackets(GTK_SOURCE_BUFFER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_buffer_get_highlight_syntax(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_highlight_syntax(GTK_SOURCE_BUFFER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_buffer_get_implicit_trailing_newline(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_implicit_trailing_newline(GTK_SOURCE_BUFFER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_buffer_get_language(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceLanguage *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_language(GTK_SOURCE_BUFFER(self->obj));
  nsp_type_gtksourcelanguage = new_type_gtksourcelanguage(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguage))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_buffer_get_loading(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_loading(GTK_SOURCE_BUFFER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_buffer_get_markup(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_buffer_get_markup(GTK_SOURCE_BUFFER(self->obj),start,end);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_buffer_get_source_marks_at_iter(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,string, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL;
  char *category;
  GSList *ret, *tmp;
  NspList *nsp_list;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter, &category) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_buffer_get_source_marks_at_iter(GTK_SOURCE_BUFFER(self->obj),iter,category);
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

static int _wrap_gtk_source_buffer_get_source_marks_at_line(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,string, t_end};
  int line;
  char *category;
  GSList *ret, *tmp;
  NspList *nsp_list;
  if ( GetArgs(stack,rhs,opt,T,&line, &category) == FAIL) return RET_BUG;
    ret =gtk_source_buffer_get_source_marks_at_line(GTK_SOURCE_BUFFER(self->obj),line,category);
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

static int _wrap_gtk_source_buffer_get_style_scheme(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceStyleScheme *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_buffer_get_style_scheme(GTK_SOURCE_BUFFER(self->obj));
  nsp_type_gtksourcestylescheme = new_type_gtksourcestylescheme(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestylescheme))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 42 "codegen-4.0/gtksource.override"
#line 43 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_buffer_iter_backward_to_context_class_toggle(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,string, t_end};
  NspGBoxed *p_iter;
  char *p_context_class;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter, &p_context_class) == FAIL) return RET_BUG;
  ret = gtk_source_buffer_iter_backward_to_context_class_toggle((GtkSourceBuffer *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), p_context_class);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 2857 "gtksource.c"


#line 60 "codegen-4.0/gtksource.override"
#line 61 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_buffer_iter_forward_to_context_class_toggle(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check,string, t_end};
  NspGBoxed *p_iter;
  char *p_context_class;
  gboolean ret;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter, &p_context_class) == FAIL) return RET_BUG;
  ret = gtk_source_buffer_iter_forward_to_context_class_toggle((GtkSourceBuffer *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), p_context_class);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  return Max(lhs,1);
}

#line 2877 "gtksource.c"


static int _wrap_gtk_source_buffer_iter_has_context_class(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,string, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL;
  char *context_class;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter, &context_class) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_buffer_iter_has_context_class(GTK_SOURCE_BUFFER(self->obj),iter,context_class);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_buffer_join_lines(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_buffer_join_lines(GTK_SOURCE_BUFFER(self->obj),start,end);
  return 0;
}

static int _wrap_gtk_source_buffer_remove_source_marks(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,string, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  char *category;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end, &category) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_buffer_remove_source_marks(GTK_SOURCE_BUFFER(self->obj),start,end,category);
  return 0;
}

static int _wrap_gtk_source_buffer_set_highlight_matching_brackets(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int highlight;
  if ( GetArgs(stack,rhs,opt,T,&highlight) == FAIL) return RET_BUG;
    gtk_source_buffer_set_highlight_matching_brackets(GTK_SOURCE_BUFFER(self->obj),highlight);
  return 0;
}

static int _wrap_gtk_source_buffer_set_highlight_syntax(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int highlight;
  if ( GetArgs(stack,rhs,opt,T,&highlight) == FAIL) return RET_BUG;
    gtk_source_buffer_set_highlight_syntax(GTK_SOURCE_BUFFER(self->obj),highlight);
  return 0;
}

static int _wrap_gtk_source_buffer_set_implicit_trailing_newline(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int implicit_trailing_newline;
  if ( GetArgs(stack,rhs,opt,T,&implicit_trailing_newline) == FAIL) return RET_BUG;
    gtk_source_buffer_set_implicit_trailing_newline(GTK_SOURCE_BUFFER(self->obj),implicit_trailing_newline);
  return 0;
}

static int _wrap_gtk_source_buffer_set_language(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *language;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcelanguage, &language) == FAIL) return RET_BUG;
    gtk_source_buffer_set_language(GTK_SOURCE_BUFFER(self->obj),GTK_SOURCE_LANGUAGE(language->obj));
  return 0;
}

static int _wrap_gtk_source_buffer_set_style_scheme(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *scheme;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcestylescheme, &scheme) == FAIL) return RET_BUG;
    gtk_source_buffer_set_style_scheme(GTK_SOURCE_BUFFER(self->obj),GTK_SOURCE_STYLE_SCHEME(scheme->obj));
  return 0;
}

static int _wrap_gtk_source_buffer_sort_lines(NspGtkSourceBuffer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,obj,s_int, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL, *nsp_flags = NULL;
  GtkSourceSortFlags flags;
  int column;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end, &nsp_flags, &column) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_flags_get_value(GTK_SOURCE_TYPE_SORT_FLAGS, nsp_flags, &flags)==FAIL)
      return RET_BUG;
    gtk_source_buffer_sort_lines(GTK_SOURCE_BUFFER(self->obj),start,end,flags,column);
  return 0;
}

static NspMethods gtksourcebuffer_methods[] = {
  {"backward_iter_to_source_mark",(nsp_method *) _wrap_gtk_source_buffer_backward_iter_to_source_mark},
  {"change_case",(nsp_method *) _wrap_gtk_source_buffer_change_case},
  {"create_source_mark",(nsp_method *) _wrap_gtk_source_buffer_create_source_mark},
  {"ensure_highlight",(nsp_method *) _wrap_gtk_source_buffer_ensure_highlight},
  {"forward_iter_to_source_mark",(nsp_method *) _wrap_gtk_source_buffer_forward_iter_to_source_mark},
  {"get_context_classes_at_iter",(nsp_method *) _wrap_gtk_source_buffer_get_context_classes_at_iter},
  {"get_highlight_matching_brackets",(nsp_method *) _wrap_gtk_source_buffer_get_highlight_matching_brackets},
  {"get_highlight_syntax",(nsp_method *) _wrap_gtk_source_buffer_get_highlight_syntax},
  {"get_implicit_trailing_newline",(nsp_method *) _wrap_gtk_source_buffer_get_implicit_trailing_newline},
  {"get_language",(nsp_method *) _wrap_gtk_source_buffer_get_language},
  {"get_loading",(nsp_method *) _wrap_gtk_source_buffer_get_loading},
  {"get_markup",(nsp_method *) _wrap_gtk_source_buffer_get_markup},
  {"get_source_marks_at_iter",(nsp_method *) _wrap_gtk_source_buffer_get_source_marks_at_iter},
  {"get_source_marks_at_line",(nsp_method *) _wrap_gtk_source_buffer_get_source_marks_at_line},
  {"get_style_scheme",(nsp_method *) _wrap_gtk_source_buffer_get_style_scheme},
  {"iter_backward_to_context_class_toggle",(nsp_method *) _wrap_gtk_source_buffer_iter_backward_to_context_class_toggle},
  {"iter_forward_to_context_class_toggle",(nsp_method *) _wrap_gtk_source_buffer_iter_forward_to_context_class_toggle},
  {"iter_has_context_class",(nsp_method *) _wrap_gtk_source_buffer_iter_has_context_class},
  {"join_lines",(nsp_method *) _wrap_gtk_source_buffer_join_lines},
  {"remove_source_marks",(nsp_method *) _wrap_gtk_source_buffer_remove_source_marks},
  {"set_highlight_matching_brackets",(nsp_method *) _wrap_gtk_source_buffer_set_highlight_matching_brackets},
  {"set_highlight_syntax",(nsp_method *) _wrap_gtk_source_buffer_set_highlight_syntax},
  {"set_implicit_trailing_newline",(nsp_method *) _wrap_gtk_source_buffer_set_implicit_trailing_newline},
  {"set_language",(nsp_method *) _wrap_gtk_source_buffer_set_language},
  {"set_style_scheme",(nsp_method *) _wrap_gtk_source_buffer_set_style_scheme},
  {"sort_lines",(nsp_method *) _wrap_gtk_source_buffer_sort_lines},
  { NULL, NULL}
};

static NspMethods *gtksourcebuffer_get_methods(void) { return gtksourcebuffer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcebuffer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletion ----------- */


#define  NspGtkSourceCompletion_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletion.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletion inherits from GObject 
 */

int nsp_type_gtksourcecompletion_id=0;
NspTypeGtkSourceCompletion *nsp_type_gtksourcecompletion=NULL;

/*
 * Type object for NspGtkSourceCompletion 
 * all the instance of NspTypeGtkSourceCompletion share the same id. 
 * nsp_type_gtksourcecompletion: is an instance of NspTypeGtkSourceCompletion 
 *    used for objects of NspGtkSourceCompletion type (i.e built with new_gtksourcecompletion) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletion *new_type_gtksourcecompletion(type_mode mode)
{
  NspTypeGtkSourceCompletion *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletion != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletion;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletion_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletion_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletion;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletion */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletion_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletion_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletion_create;*/

  /* specific methods for gtksourcecompletion */

  type->init = (init_func *) init_gtksourcecompletion;

  /* 
   * NspGtkSourceCompletion interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcecompletion_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletion called nsp_type_gtksourcecompletion
       */
      type->id =  nsp_type_gtksourcecompletion_id = nsp_new_type_id();
      nsp_type_gtksourcecompletion = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletion) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletion, GTK_SOURCE_TYPE_COMPLETION);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletion(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletion_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletion instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletion(NspGtkSourceCompletion *Obj,NspTypeGtkSourceCompletion *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletion 
 */

NspGtkSourceCompletion *new_gtksourcecompletion() 
{
  NspGtkSourceCompletion *loc;
  /* type must exists */
  nsp_type_gtksourcecompletion = new_type_gtksourcecompletion(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletion)))== NULLGTKSOURCECOMPLETION) return loc;
  /* initialize object */
  if ( init_gtksourcecompletion(loc,nsp_type_gtksourcecompletion) == FAIL) return NULLGTKSOURCECOMPLETION;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletion 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletion_type_name[]="GtkSourceCompletion";
static char gtksourcecompletion_short_type_name[]="GtkSourceCompletion";

static char *nsp_gtksourcecompletion_type_as_string(void)
{
  return(gtksourcecompletion_type_name);
}

static char *nsp_gtksourcecompletion_type_short_string(NspObject *v)
{
  return(gtksourcecompletion_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletion objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletion   *nsp_gtksourcecompletion_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcecompletion_id)  == TRUE  ) return ((NspGtkSourceCompletion *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletion));
  return NULL;
}

int IsGtkSourceCompletionObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcecompletion_id);
}

int IsGtkSourceCompletion(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcecompletion_id);
}

NspGtkSourceCompletion  *GetGtkSourceCompletionCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletion(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletion  *GetGtkSourceCompletion(Stack stack, int i)
{
  NspGtkSourceCompletion *M;
  if (( M = nsp_gtksourcecompletion_object(NthObj(i))) == NULLGTKSOURCECOMPLETION)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletion *gtksourcecompletion_copy(NspGtkSourceCompletion *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletion);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletion);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletion
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_completion_add_provider(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletionprovider, &provider) == FAIL) return RET_BUG;
    gtk_source_completion_add_provider(GTK_SOURCE_COMPLETION(self->obj),GTK_SOURCE_COMPLETION_PROVIDER(provider->obj));
  return 0;
}

static int _wrap_gtk_source_completion_block_interactive(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_completion_block_interactive(GTK_SOURCE_COMPLETION(self->obj));
  return 0;
}

static int _wrap_gtk_source_completion_get_buffer(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_get_buffer(GTK_SOURCE_COMPLETION(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_get_page_size(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_get_page_size(GTK_SOURCE_COMPLETION(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_get_view(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_get_view(GTK_SOURCE_COMPLETION(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_hide(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_completion_hide(GTK_SOURCE_COMPLETION(self->obj));
  return 0;
}

static int _wrap_gtk_source_completion_remove_provider(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletionprovider, &provider) == FAIL) return RET_BUG;
    gtk_source_completion_remove_provider(GTK_SOURCE_COMPLETION(self->obj),GTK_SOURCE_COMPLETION_PROVIDER(provider->obj));
  return 0;
}

static int _wrap_gtk_source_completion_set_page_size(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int page_size;
  if ( GetArgs(stack,rhs,opt,T,&page_size) == FAIL) return RET_BUG;
    gtk_source_completion_set_page_size(GTK_SOURCE_COMPLETION(self->obj),page_size);
  return 0;
}

static int _wrap_gtk_source_completion_show(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_completion_show(GTK_SOURCE_COMPLETION(self->obj));
  return 0;
}

static int _wrap_gtk_source_completion_unblock_interactive(NspGtkSourceCompletion *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_completion_unblock_interactive(GTK_SOURCE_COMPLETION(self->obj));
  return 0;
}

static NspMethods gtksourcecompletion_methods[] = {
  {"add_provider",(nsp_method *) _wrap_gtk_source_completion_add_provider},
  {"block_interactive",(nsp_method *) _wrap_gtk_source_completion_block_interactive},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_completion_get_buffer},
  {"get_page_size",(nsp_method *) _wrap_gtk_source_completion_get_page_size},
  {"get_view",(nsp_method *) _wrap_gtk_source_completion_get_view},
  {"hide",(nsp_method *) _wrap_gtk_source_completion_hide},
  {"remove_provider",(nsp_method *) _wrap_gtk_source_completion_remove_provider},
  {"set_page_size",(nsp_method *) _wrap_gtk_source_completion_set_page_size},
  {"show",(nsp_method *) _wrap_gtk_source_completion_show},
  {"unblock_interactive",(nsp_method *) _wrap_gtk_source_completion_unblock_interactive},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletion_get_methods(void) { return gtksourcecompletion_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletion_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionCell ----------- */


#define  NspGtkSourceCompletionCell_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletioncell.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionCell inherits from GtkWidget 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcecompletioncell_id=0;
NspTypeGtkSourceCompletionCell *nsp_type_gtksourcecompletioncell=NULL;

/*
 * Type object for NspGtkSourceCompletionCell 
 * all the instance of NspTypeGtkSourceCompletionCell share the same id. 
 * nsp_type_gtksourcecompletioncell: is an instance of NspTypeGtkSourceCompletionCell 
 *    used for objects of NspGtkSourceCompletionCell type (i.e built with new_gtksourcecompletioncell) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionCell *new_type_gtksourcecompletioncell(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceCompletionCell *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletioncell != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletioncell;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletioncell_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletioncell_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletioncell;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletioncell */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletioncell_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletioncell_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletioncell_create;*/

  /* specific methods for gtksourcecompletioncell */

  type->init = (init_func *) init_gtksourcecompletioncell;

  /* 
   * NspGtkSourceCompletionCell interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcecompletioncell_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionCell called nsp_type_gtksourcecompletioncell
       */
      type->id =  nsp_type_gtksourcecompletioncell_id = nsp_new_type_id();
      nsp_type_gtksourcecompletioncell = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletioncell) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletioncell, GTK_SOURCE_TYPE_COMPLETION_CELL);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletioncell(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletioncell_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionCell instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletioncell(NspGtkSourceCompletionCell *Obj,NspTypeGtkSourceCompletionCell *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionCell 
 */

NspGtkSourceCompletionCell *new_gtksourcecompletioncell() 
{
  NspGtkSourceCompletionCell *loc;
  /* type must exists */
  nsp_type_gtksourcecompletioncell = new_type_gtksourcecompletioncell(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionCell)))== NULLGTKSOURCECOMPLETIONCELL) return loc;
  /* initialize object */
  if ( init_gtksourcecompletioncell(loc,nsp_type_gtksourcecompletioncell) == FAIL) return NULLGTKSOURCECOMPLETIONCELL;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionCell 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletioncell_type_name[]="GtkSourceCompletionCell";
static char gtksourcecompletioncell_short_type_name[]="GtkSourceCompletionCell";

static char *nsp_gtksourcecompletioncell_type_as_string(void)
{
  return(gtksourcecompletioncell_type_name);
}

static char *nsp_gtksourcecompletioncell_type_short_string(NspObject *v)
{
  return(gtksourcecompletioncell_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionCell objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionCell   *nsp_gtksourcecompletioncell_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcecompletioncell_id)  == TRUE  ) return ((NspGtkSourceCompletionCell *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletioncell));
  return NULL;
}

int IsGtkSourceCompletionCellObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcecompletioncell_id);
}

int IsGtkSourceCompletionCell(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcecompletioncell_id);
}

NspGtkSourceCompletionCell  *GetGtkSourceCompletionCellCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionCell(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionCell  *GetGtkSourceCompletionCell(Stack stack, int i)
{
  NspGtkSourceCompletionCell *M;
  if (( M = nsp_gtksourcecompletioncell_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONCELL)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionCell *gtksourcecompletioncell_copy(NspGtkSourceCompletionCell *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletioncell);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletioncell);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionCell
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_completion_cell_get_column(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_cell_get_column(GTK_SOURCE_COMPLETION_CELL(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_cell_get_widget(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkWidget *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_cell_get_widget(GTK_SOURCE_COMPLETION_CELL(self->obj));
  nsp_type_gtkwidget = new_type_gtkwidget(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtkwidget))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_cell_set_gicon(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *gicon;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gicon, &gicon) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_gicon(GTK_SOURCE_COMPLETION_CELL(self->obj),G_ICON(gicon->obj));
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_icon_name(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *icon_name;
  if ( GetArgs(stack,rhs,opt,T,&icon_name) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_icon_name(GTK_SOURCE_COMPLETION_CELL(self->obj),icon_name);
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_markup(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *markup;
  if ( GetArgs(stack,rhs,opt,T,&markup) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_markup(GTK_SOURCE_COMPLETION_CELL(self->obj),markup);
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_paintable(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *paintable;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpaintable, &paintable) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_paintable(GTK_SOURCE_COMPLETION_CELL(self->obj),GDK_PAINTABLE(paintable->obj));
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_text(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *text;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_text(GTK_SOURCE_COMPLETION_CELL(self->obj),text);
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_text_with_attributes(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,obj, t_end};
  char *text;
  PangoAttrList *attrs = NULL;
  NspObject *nsp_attrs = NULL;
  if ( GetArgs(stack,rhs,opt,T,&text, &nsp_attrs) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_attrs, PANGO_TYPE_ATTR_LIST))
      attrs = nspg_boxed_get(nsp_attrs, PangoAttrList);
  else {
      Scierror( "Error: attrs should be a PangoAttrList\n");
      return RET_BUG;
  }
    gtk_source_completion_cell_set_text_with_attributes(GTK_SOURCE_COMPLETION_CELL(self->obj),text,attrs);
  return 0;
}

static int _wrap_gtk_source_completion_cell_set_widget(NspGtkSourceCompletionCell *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *child;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &child) == FAIL) return RET_BUG;
    gtk_source_completion_cell_set_widget(GTK_SOURCE_COMPLETION_CELL(self->obj),GTK_WIDGET(child->obj));
  return 0;
}

static NspMethods gtksourcecompletioncell_methods[] = {
  {"get_column",(nsp_method *) _wrap_gtk_source_completion_cell_get_column},
  {"get_widget",(nsp_method *) _wrap_gtk_source_completion_cell_get_widget},
  {"set_gicon",(nsp_method *) _wrap_gtk_source_completion_cell_set_gicon},
  {"set_icon_name",(nsp_method *) _wrap_gtk_source_completion_cell_set_icon_name},
  {"set_markup",(nsp_method *) _wrap_gtk_source_completion_cell_set_markup},
  {"set_paintable",(nsp_method *) _wrap_gtk_source_completion_cell_set_paintable},
  {"set_text",(nsp_method *) _wrap_gtk_source_completion_cell_set_text},
  {"set_text_with_attributes",(nsp_method *) _wrap_gtk_source_completion_cell_set_text_with_attributes},
  {"set_widget",(nsp_method *) _wrap_gtk_source_completion_cell_set_widget},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletioncell_get_methods(void) { return gtksourcecompletioncell_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletioncell_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionContext ----------- */


#define  NspGtkSourceCompletionContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletioncontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionContext inherits from GObject 
 * and implements GListModel
 */

int nsp_type_gtksourcecompletioncontext_id=0;
NspTypeGtkSourceCompletionContext *nsp_type_gtksourcecompletioncontext=NULL;

/*
 * Type object for NspGtkSourceCompletionContext 
 * all the instance of NspTypeGtkSourceCompletionContext share the same id. 
 * nsp_type_gtksourcecompletioncontext: is an instance of NspTypeGtkSourceCompletionContext 
 *    used for objects of NspGtkSourceCompletionContext type (i.e built with new_gtksourcecompletioncontext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionContext *new_type_gtksourcecompletioncontext(type_mode mode)
{
  NspTypeGListModel *t_glistmodel;
  NspTypeGtkSourceCompletionContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletioncontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletioncontext;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletioncontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletioncontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletioncontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletioncontext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletioncontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletioncontext_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletioncontext_create;*/

  /* specific methods for gtksourcecompletioncontext */

  type->init = (init_func *) init_gtksourcecompletioncontext;

  /* 
   * NspGtkSourceCompletionContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_glistmodel = new_type_glistmodel(T_DERIVED);
  type->interface = (NspTypeBase * ) t_glistmodel;
  if ( nsp_type_gtksourcecompletioncontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionContext called nsp_type_gtksourcecompletioncontext
       */
      type->id =  nsp_type_gtksourcecompletioncontext_id = nsp_new_type_id();
      nsp_type_gtksourcecompletioncontext = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletioncontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletioncontext, GTK_SOURCE_TYPE_COMPLETION_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletioncontext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletioncontext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletioncontext(NspGtkSourceCompletionContext *Obj,NspTypeGtkSourceCompletionContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionContext 
 */

NspGtkSourceCompletionContext *new_gtksourcecompletioncontext() 
{
  NspGtkSourceCompletionContext *loc;
  /* type must exists */
  nsp_type_gtksourcecompletioncontext = new_type_gtksourcecompletioncontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionContext)))== NULLGTKSOURCECOMPLETIONCONTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcecompletioncontext(loc,nsp_type_gtksourcecompletioncontext) == FAIL) return NULLGTKSOURCECOMPLETIONCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletioncontext_type_name[]="GtkSourceCompletionContext";
static char gtksourcecompletioncontext_short_type_name[]="GtkSourceCompletionContext";

static char *nsp_gtksourcecompletioncontext_type_as_string(void)
{
  return(gtksourcecompletioncontext_type_name);
}

static char *nsp_gtksourcecompletioncontext_type_short_string(NspObject *v)
{
  return(gtksourcecompletioncontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionContext   *nsp_gtksourcecompletioncontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcecompletioncontext_id)  == TRUE  ) return ((NspGtkSourceCompletionContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletioncontext));
  return NULL;
}

int IsGtkSourceCompletionContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcecompletioncontext_id);
}

int IsGtkSourceCompletionContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcecompletioncontext_id);
}

NspGtkSourceCompletionContext  *GetGtkSourceCompletionContextCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionContext  *GetGtkSourceCompletionContext(Stack stack, int i)
{
  NspGtkSourceCompletionContext *M;
  if (( M = nsp_gtksourcecompletioncontext_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionContext *gtksourcecompletioncontext_copy(NspGtkSourceCompletionContext *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletioncontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletioncontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_completion_context_get_activation(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_activation(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 101 "codegen-4.0/gtksource.override"
#line 102 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_completion_context_get_bounds(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GtkTextIter p_begin;
  GtkTextIter p_end;
  gboolean ret;
  CheckLhs(0,3);
  CheckRhs(0,0);
  ret = gtk_source_completion_context_get_bounds((GtkSourceCompletionContext *) self->obj, &p_begin, &p_end);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_begin,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  return Max(lhs,1);
}

#line 3901 "gtksource.c"


static int _wrap_gtk_source_completion_context_get_buffer(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_buffer(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_get_busy(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_busy(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_context_get_completion(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceCompletion *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_completion(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  nsp_type_gtksourcecompletion = new_type_gtksourcecompletion(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcecompletion))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_get_empty(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_empty(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_completion_context_get_language(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceLanguage *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_language(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  nsp_type_gtksourcelanguage = new_type_gtksourcelanguage(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguage))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_get_proposals_for_provider(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  GListModel *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletionprovider, &provider) == FAIL) return RET_BUG;
    ret =gtk_source_completion_context_get_proposals_for_provider(GTK_SOURCE_COMPLETION_CONTEXT(self->obj),GTK_SOURCE_COMPLETION_PROVIDER(provider->obj));
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_get_view(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_view(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_get_word(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_get_word(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_list_providers(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GListModel *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_completion_context_list_providers(GTK_SOURCE_COMPLETION_CONTEXT(self->obj));
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_context_set_proposals_for_provider(NspGtkSourceCompletionContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *provider, *results;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcecompletionprovider, &provider, &nsp_type_glistmodel, &results) == FAIL) return RET_BUG;
    gtk_source_completion_context_set_proposals_for_provider(GTK_SOURCE_COMPLETION_CONTEXT(self->obj),GTK_SOURCE_COMPLETION_PROVIDER(provider->obj),G_LIST_MODEL(results->obj));
  return 0;
}

static NspMethods gtksourcecompletioncontext_methods[] = {
  {"get_activation",(nsp_method *) _wrap_gtk_source_completion_context_get_activation},
  {"get_bounds",(nsp_method *) _wrap_gtk_source_completion_context_get_bounds},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_completion_context_get_buffer},
  {"get_busy",(nsp_method *) _wrap_gtk_source_completion_context_get_busy},
  {"get_completion",(nsp_method *) _wrap_gtk_source_completion_context_get_completion},
  {"get_empty",(nsp_method *) _wrap_gtk_source_completion_context_get_empty},
  {"get_language",(nsp_method *) _wrap_gtk_source_completion_context_get_language},
  {"get_proposals_for_provider",(nsp_method *) _wrap_gtk_source_completion_context_get_proposals_for_provider},
  {"get_view",(nsp_method *) _wrap_gtk_source_completion_context_get_view},
  {"get_word",(nsp_method *) _wrap_gtk_source_completion_context_get_word},
  {"list_providers",(nsp_method *) _wrap_gtk_source_completion_context_list_providers},
  {"set_proposals_for_provider",(nsp_method *) _wrap_gtk_source_completion_context_set_proposals_for_provider},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletioncontext_get_methods(void) { return gtksourcecompletioncontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletioncontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionSnippets ----------- */


#define  NspGtkSourceCompletionSnippets_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletionsnippets.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionSnippets inherits from GObject 
 * and implements GtkSourceCompletionProvider
 */

int nsp_type_gtksourcecompletionsnippets_id=0;
NspTypeGtkSourceCompletionSnippets *nsp_type_gtksourcecompletionsnippets=NULL;

/*
 * Type object for NspGtkSourceCompletionSnippets 
 * all the instance of NspTypeGtkSourceCompletionSnippets share the same id. 
 * nsp_type_gtksourcecompletionsnippets: is an instance of NspTypeGtkSourceCompletionSnippets 
 *    used for objects of NspGtkSourceCompletionSnippets type (i.e built with new_gtksourcecompletionsnippets) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionSnippets *new_type_gtksourcecompletionsnippets(type_mode mode)
{
  NspTypeGtkSourceCompletionProvider *t_gtksourcecompletionprovider;
  NspTypeGtkSourceCompletionSnippets *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletionsnippets != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletionsnippets;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletionsnippets_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletionsnippets_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletionsnippets;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletionsnippets */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletionsnippets_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletionsnippets_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletionsnippets_create;*/

  /* specific methods for gtksourcecompletionsnippets */

  type->init = (init_func *) init_gtksourcecompletionsnippets;

  /* 
   * NspGtkSourceCompletionSnippets interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtksourcecompletionprovider = new_type_gtksourcecompletionprovider(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtksourcecompletionprovider;
  if ( nsp_type_gtksourcecompletionsnippets_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionSnippets called nsp_type_gtksourcecompletionsnippets
       */
      type->id =  nsp_type_gtksourcecompletionsnippets_id = nsp_new_type_id();
      nsp_type_gtksourcecompletionsnippets = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletionsnippets) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletionsnippets, GTK_SOURCE_TYPE_COMPLETION_SNIPPETS);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletionsnippets(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletionsnippets_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionSnippets instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletionsnippets(NspGtkSourceCompletionSnippets *Obj,NspTypeGtkSourceCompletionSnippets *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionSnippets 
 */

NspGtkSourceCompletionSnippets *new_gtksourcecompletionsnippets() 
{
  NspGtkSourceCompletionSnippets *loc;
  /* type must exists */
  nsp_type_gtksourcecompletionsnippets = new_type_gtksourcecompletionsnippets(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionSnippets)))== NULLGTKSOURCECOMPLETIONSNIPPETS) return loc;
  /* initialize object */
  if ( init_gtksourcecompletionsnippets(loc,nsp_type_gtksourcecompletionsnippets) == FAIL) return NULLGTKSOURCECOMPLETIONSNIPPETS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionSnippets 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletionsnippets_type_name[]="GtkSourceCompletionSnippets";
static char gtksourcecompletionsnippets_short_type_name[]="GtkSourceCompletionSnippets";

static char *nsp_gtksourcecompletionsnippets_type_as_string(void)
{
  return(gtksourcecompletionsnippets_type_name);
}

static char *nsp_gtksourcecompletionsnippets_type_short_string(NspObject *v)
{
  return(gtksourcecompletionsnippets_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionSnippets objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionSnippets   *nsp_gtksourcecompletionsnippets_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcecompletionsnippets_id)  == TRUE  ) return ((NspGtkSourceCompletionSnippets *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletionsnippets));
  return NULL;
}

int IsGtkSourceCompletionSnippetsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcecompletionsnippets_id);
}

int IsGtkSourceCompletionSnippets(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcecompletionsnippets_id);
}

NspGtkSourceCompletionSnippets  *GetGtkSourceCompletionSnippetsCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionSnippets(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionSnippets  *GetGtkSourceCompletionSnippets(Stack stack, int i)
{
  NspGtkSourceCompletionSnippets *M;
  if (( M = nsp_gtksourcecompletionsnippets_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONSNIPPETS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionSnippets *gtksourcecompletionsnippets_copy(NspGtkSourceCompletionSnippets *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionsnippets);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionsnippets);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionSnippets
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_completion_snippets_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_completion_snippets_new())== NULL) return RET_BUG;

  nsp_type_gtksourcecompletionsnippets = new_type_gtksourcecompletionsnippets(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcecompletionsnippets);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gtksourcecompletionsnippets_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletionsnippets_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceCompletionWords ----------- */


#define  NspGtkSourceCompletionWords_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcecompletionwords.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceCompletionWords inherits from GObject 
 * and implements GtkSourceCompletionProvider
 */

int nsp_type_gtksourcecompletionwords_id=0;
NspTypeGtkSourceCompletionWords *nsp_type_gtksourcecompletionwords=NULL;

/*
 * Type object for NspGtkSourceCompletionWords 
 * all the instance of NspTypeGtkSourceCompletionWords share the same id. 
 * nsp_type_gtksourcecompletionwords: is an instance of NspTypeGtkSourceCompletionWords 
 *    used for objects of NspGtkSourceCompletionWords type (i.e built with new_gtksourcecompletionwords) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceCompletionWords *new_type_gtksourcecompletionwords(type_mode mode)
{
  NspTypeGtkSourceCompletionProvider *t_gtksourcecompletionprovider;
  NspTypeGtkSourceCompletionWords *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcecompletionwords != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcecompletionwords;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcecompletionwords_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcecompletionwords_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcecompletionwords;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcecompletionwords */ 

  top->s_type =  (s_type_func *) nsp_gtksourcecompletionwords_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcecompletionwords_type_short_string;
  /* top->create = (create_func*) int_gtksourcecompletionwords_create;*/

  /* specific methods for gtksourcecompletionwords */

  type->init = (init_func *) init_gtksourcecompletionwords;

  /* 
   * NspGtkSourceCompletionWords interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtksourcecompletionprovider = new_type_gtksourcecompletionprovider(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtksourcecompletionprovider;
  if ( nsp_type_gtksourcecompletionwords_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceCompletionWords called nsp_type_gtksourcecompletionwords
       */
      type->id =  nsp_type_gtksourcecompletionwords_id = nsp_new_type_id();
      nsp_type_gtksourcecompletionwords = type;
      if ( nsp_register_type(nsp_type_gtksourcecompletionwords) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcecompletionwords, GTK_SOURCE_TYPE_COMPLETION_WORDS);
      return ( mode == T_BASE ) ? type : new_type_gtksourcecompletionwords(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcecompletionwords_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceCompletionWords instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcecompletionwords(NspGtkSourceCompletionWords *Obj,NspTypeGtkSourceCompletionWords *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceCompletionWords 
 */

NspGtkSourceCompletionWords *new_gtksourcecompletionwords() 
{
  NspGtkSourceCompletionWords *loc;
  /* type must exists */
  nsp_type_gtksourcecompletionwords = new_type_gtksourcecompletionwords(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceCompletionWords)))== NULLGTKSOURCECOMPLETIONWORDS) return loc;
  /* initialize object */
  if ( init_gtksourcecompletionwords(loc,nsp_type_gtksourcecompletionwords) == FAIL) return NULLGTKSOURCECOMPLETIONWORDS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceCompletionWords 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcecompletionwords_type_name[]="GtkSourceCompletionWords";
static char gtksourcecompletionwords_short_type_name[]="GtkSourceCompletionWords";

static char *nsp_gtksourcecompletionwords_type_as_string(void)
{
  return(gtksourcecompletionwords_type_name);
}

static char *nsp_gtksourcecompletionwords_type_short_string(NspObject *v)
{
  return(gtksourcecompletionwords_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceCompletionWords objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceCompletionWords   *nsp_gtksourcecompletionwords_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcecompletionwords_id)  == TRUE  ) return ((NspGtkSourceCompletionWords *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcecompletionwords));
  return NULL;
}

int IsGtkSourceCompletionWordsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcecompletionwords_id);
}

int IsGtkSourceCompletionWords(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcecompletionwords_id);
}

NspGtkSourceCompletionWords  *GetGtkSourceCompletionWordsCopy(Stack stack, int i)
{
  if (  GetGtkSourceCompletionWords(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceCompletionWords  *GetGtkSourceCompletionWords(Stack stack, int i)
{
  NspGtkSourceCompletionWords *M;
  if (( M = nsp_gtksourcecompletionwords_object(NthObj(i))) == NULLGTKSOURCECOMPLETIONWORDS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceCompletionWords *gtksourcecompletionwords_copy(NspGtkSourceCompletionWords *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionwords);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcecompletionwords);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceCompletionWords
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_completion_words_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *title;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&title) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_completion_words_new(title))== NULL) return RET_BUG;

  nsp_type_gtksourcecompletionwords = new_type_gtksourcecompletionwords(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcecompletionwords);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_completion_words_register(NspGtkSourceCompletionWords *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *buffer;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextbuffer, &buffer) == FAIL) return RET_BUG;
    gtk_source_completion_words_register(GTK_SOURCE_COMPLETION_WORDS(self->obj),GTK_TEXT_BUFFER(buffer->obj));
  return 0;
}

static int _wrap_gtk_source_completion_words_unregister(NspGtkSourceCompletionWords *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *buffer;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextbuffer, &buffer) == FAIL) return RET_BUG;
    gtk_source_completion_words_unregister(GTK_SOURCE_COMPLETION_WORDS(self->obj),GTK_TEXT_BUFFER(buffer->obj));
  return 0;
}

static NspMethods gtksourcecompletionwords_methods[] = {
  {"register",(nsp_method *) _wrap_gtk_source_completion_words_register},
  {"unregister",(nsp_method *) _wrap_gtk_source_completion_words_unregister},
  { NULL, NULL}
};

static NspMethods *gtksourcecompletionwords_get_methods(void) { return gtksourcecompletionwords_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcecompletionwords_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceFile ----------- */


#define  NspGtkSourceFile_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcefile.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceFile inherits from GObject 
 */

int nsp_type_gtksourcefile_id=0;
NspTypeGtkSourceFile *nsp_type_gtksourcefile=NULL;

/*
 * Type object for NspGtkSourceFile 
 * all the instance of NspTypeGtkSourceFile share the same id. 
 * nsp_type_gtksourcefile: is an instance of NspTypeGtkSourceFile 
 *    used for objects of NspGtkSourceFile type (i.e built with new_gtksourcefile) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceFile *new_type_gtksourcefile(type_mode mode)
{
  NspTypeGtkSourceFile *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcefile != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcefile;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcefile_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcefile_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcefile;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcefile */ 

  top->s_type =  (s_type_func *) nsp_gtksourcefile_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcefile_type_short_string;
  /* top->create = (create_func*) int_gtksourcefile_create;*/

  /* specific methods for gtksourcefile */

  type->init = (init_func *) init_gtksourcefile;

  /* 
   * NspGtkSourceFile interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcefile_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceFile called nsp_type_gtksourcefile
       */
      type->id =  nsp_type_gtksourcefile_id = nsp_new_type_id();
      nsp_type_gtksourcefile = type;
      if ( nsp_register_type(nsp_type_gtksourcefile) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcefile, GTK_SOURCE_TYPE_FILE);
      return ( mode == T_BASE ) ? type : new_type_gtksourcefile(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcefile_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceFile instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcefile(NspGtkSourceFile *Obj,NspTypeGtkSourceFile *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceFile 
 */

NspGtkSourceFile *new_gtksourcefile() 
{
  NspGtkSourceFile *loc;
  /* type must exists */
  nsp_type_gtksourcefile = new_type_gtksourcefile(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceFile)))== NULLGTKSOURCEFILE) return loc;
  /* initialize object */
  if ( init_gtksourcefile(loc,nsp_type_gtksourcefile) == FAIL) return NULLGTKSOURCEFILE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceFile 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcefile_type_name[]="GtkSourceFile";
static char gtksourcefile_short_type_name[]="GtkSourceFile";

static char *nsp_gtksourcefile_type_as_string(void)
{
  return(gtksourcefile_type_name);
}

static char *nsp_gtksourcefile_type_short_string(NspObject *v)
{
  return(gtksourcefile_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceFile objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceFile   *nsp_gtksourcefile_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcefile_id)  == TRUE  ) return ((NspGtkSourceFile *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcefile));
  return NULL;
}

int IsGtkSourceFileObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcefile_id);
}

int IsGtkSourceFile(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcefile_id);
}

NspGtkSourceFile  *GetGtkSourceFileCopy(Stack stack, int i)
{
  if (  GetGtkSourceFile(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceFile  *GetGtkSourceFile(Stack stack, int i)
{
  NspGtkSourceFile *M;
  if (( M = nsp_gtksourcefile_object(NthObj(i))) == NULLGTKSOURCEFILE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceFile *gtksourcefile_copy(NspGtkSourceFile *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefile);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefile);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceFile
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_file_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_file_new())== NULL) return RET_BUG;

  nsp_type_gtksourcefile = new_type_gtksourcefile(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefile);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_check_file_on_disk(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_file_check_file_on_disk(GTK_SOURCE_FILE(self->obj));
  return 0;
}

static int _wrap_gtk_source_file_get_compression_type(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_get_compression_type(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_get_encoding(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_get_encoding(GTK_SOURCE_FILE(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_get_location(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  GFile *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_get_location(GTK_SOURCE_FILE(self->obj));
  nsp_type_gfile = new_type_gfile(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gfile))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_get_newline_type(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_get_newline_type(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_is_deleted(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_file_is_deleted(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_is_externally_modified(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_file_is_externally_modified(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_is_local(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_file_is_local(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_is_readonly(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_file_is_readonly(GTK_SOURCE_FILE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_set_location(NspGtkSourceFile *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *location;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gfile, &location) == FAIL) return RET_BUG;
    gtk_source_file_set_location(GTK_SOURCE_FILE(self->obj),G_FILE(location->obj));
  return 0;
}

static NspMethods gtksourcefile_methods[] = {
  {"check_file_on_disk",(nsp_method *) _wrap_gtk_source_file_check_file_on_disk},
  {"get_compression_type",(nsp_method *) _wrap_gtk_source_file_get_compression_type},
  {"get_encoding",(nsp_method *) _wrap_gtk_source_file_get_encoding},
  {"get_location",(nsp_method *) _wrap_gtk_source_file_get_location},
  {"get_newline_type",(nsp_method *) _wrap_gtk_source_file_get_newline_type},
  {"is_deleted",(nsp_method *) _wrap_gtk_source_file_is_deleted},
  {"is_externally_modified",(nsp_method *) _wrap_gtk_source_file_is_externally_modified},
  {"is_local",(nsp_method *) _wrap_gtk_source_file_is_local},
  {"is_readonly",(nsp_method *) _wrap_gtk_source_file_is_readonly},
  {"set_location",(nsp_method *) _wrap_gtk_source_file_set_location},
  { NULL, NULL}
};

static NspMethods *gtksourcefile_get_methods(void) { return gtksourcefile_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcefile_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceFileLoader ----------- */


#define  NspGtkSourceFileLoader_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcefileloader.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceFileLoader inherits from GObject 
 */

int nsp_type_gtksourcefileloader_id=0;
NspTypeGtkSourceFileLoader *nsp_type_gtksourcefileloader=NULL;

/*
 * Type object for NspGtkSourceFileLoader 
 * all the instance of NspTypeGtkSourceFileLoader share the same id. 
 * nsp_type_gtksourcefileloader: is an instance of NspTypeGtkSourceFileLoader 
 *    used for objects of NspGtkSourceFileLoader type (i.e built with new_gtksourcefileloader) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceFileLoader *new_type_gtksourcefileloader(type_mode mode)
{
  NspTypeGtkSourceFileLoader *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcefileloader != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcefileloader;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcefileloader_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcefileloader_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcefileloader;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcefileloader */ 

  top->s_type =  (s_type_func *) nsp_gtksourcefileloader_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcefileloader_type_short_string;
  /* top->create = (create_func*) int_gtksourcefileloader_create;*/

  /* specific methods for gtksourcefileloader */

  type->init = (init_func *) init_gtksourcefileloader;

  /* 
   * NspGtkSourceFileLoader interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcefileloader_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceFileLoader called nsp_type_gtksourcefileloader
       */
      type->id =  nsp_type_gtksourcefileloader_id = nsp_new_type_id();
      nsp_type_gtksourcefileloader = type;
      if ( nsp_register_type(nsp_type_gtksourcefileloader) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcefileloader, GTK_SOURCE_TYPE_FILE_LOADER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcefileloader(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcefileloader_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceFileLoader instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcefileloader(NspGtkSourceFileLoader *Obj,NspTypeGtkSourceFileLoader *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceFileLoader 
 */

NspGtkSourceFileLoader *new_gtksourcefileloader() 
{
  NspGtkSourceFileLoader *loc;
  /* type must exists */
  nsp_type_gtksourcefileloader = new_type_gtksourcefileloader(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceFileLoader)))== NULLGTKSOURCEFILELOADER) return loc;
  /* initialize object */
  if ( init_gtksourcefileloader(loc,nsp_type_gtksourcefileloader) == FAIL) return NULLGTKSOURCEFILELOADER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceFileLoader 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcefileloader_type_name[]="GtkSourceFileLoader";
static char gtksourcefileloader_short_type_name[]="GtkSourceFileLoader";

static char *nsp_gtksourcefileloader_type_as_string(void)
{
  return(gtksourcefileloader_type_name);
}

static char *nsp_gtksourcefileloader_type_short_string(NspObject *v)
{
  return(gtksourcefileloader_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceFileLoader objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceFileLoader   *nsp_gtksourcefileloader_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcefileloader_id)  == TRUE  ) return ((NspGtkSourceFileLoader *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcefileloader));
  return NULL;
}

int IsGtkSourceFileLoaderObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcefileloader_id);
}

int IsGtkSourceFileLoader(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcefileloader_id);
}

NspGtkSourceFileLoader  *GetGtkSourceFileLoaderCopy(Stack stack, int i)
{
  if (  GetGtkSourceFileLoader(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceFileLoader  *GetGtkSourceFileLoader(Stack stack, int i)
{
  NspGtkSourceFileLoader *M;
  if (( M = nsp_gtksourcefileloader_object(NthObj(i))) == NULLGTKSOURCEFILELOADER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceFileLoader *gtksourcefileloader_copy(NspGtkSourceFileLoader *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefileloader);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefileloader);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceFileLoader
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_file_loader_new_from_stream (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check,obj_check, t_end};
  NspGObject *buffer, *file, *stream;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer, &nsp_type_gtksourcefile, &file, &nsp_type_ginputstream, &stream) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_file_loader_new_from_stream(GTK_SOURCE_BUFFER(buffer->obj),GTK_SOURCE_FILE(file->obj),G_INPUT_STREAM(stream->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcefileloader = new_type_gtksourcefileloader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefileloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_file_loader_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *buffer, *file;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer, &nsp_type_gtksourcefile, &file) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_file_loader_new(GTK_SOURCE_BUFFER(buffer->obj),GTK_SOURCE_FILE(file->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcefileloader = new_type_gtksourcefileloader(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefileloader);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_buffer(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_buffer(GTK_SOURCE_FILE_LOADER(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_compression_type(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_compression_type(GTK_SOURCE_FILE_LOADER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_loader_get_encoding(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_encoding(GTK_SOURCE_FILE_LOADER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_file(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceFile *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_file(GTK_SOURCE_FILE_LOADER(self->obj));
  nsp_type_gtksourcefile = new_type_gtksourcefile(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefile))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_input_stream(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GInputStream *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_input_stream(GTK_SOURCE_FILE_LOADER(self->obj));
  nsp_type_ginputstream = new_type_ginputstream(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_ginputstream))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_location(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  GFile *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_location(GTK_SOURCE_FILE_LOADER(self->obj));
  nsp_type_gfile = new_type_gfile(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gfile))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_loader_get_newline_type(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_loader_get_newline_type(GTK_SOURCE_FILE_LOADER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_loader_load_finish(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gtk_source_file_loader_load_finish(GTK_SOURCE_FILE_LOADER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_loader_set_candidate_encodings(NspGtkSourceFileLoader *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {list, t_end};
  NspList *nsp_candidate_encodings;
  GSList *candidate_encodings;
  if ( GetArgs(stack,rhs,opt,T,&nsp_candidate_encodings) == FAIL) return RET_BUG;
  candidate_encodings=nsp_gslist_from_nsplist(stack,nsp_candidate_encodings);
  if (candidate_encodings== NULL) return RET_BUG;
    gtk_source_file_loader_set_candidate_encodings(GTK_SOURCE_FILE_LOADER(self->obj),candidate_encodings);
  return 0;
}

static NspMethods gtksourcefileloader_methods[] = {
  {"get_buffer",(nsp_method *) _wrap_gtk_source_file_loader_get_buffer},
  {"get_compression_type",(nsp_method *) _wrap_gtk_source_file_loader_get_compression_type},
  {"get_encoding",(nsp_method *) _wrap_gtk_source_file_loader_get_encoding},
  {"get_file",(nsp_method *) _wrap_gtk_source_file_loader_get_file},
  {"get_input_stream",(nsp_method *) _wrap_gtk_source_file_loader_get_input_stream},
  {"get_location",(nsp_method *) _wrap_gtk_source_file_loader_get_location},
  {"get_newline_type",(nsp_method *) _wrap_gtk_source_file_loader_get_newline_type},
  {"load_finish",(nsp_method *) _wrap_gtk_source_file_loader_load_finish},
  {"set_candidate_encodings",(nsp_method *) _wrap_gtk_source_file_loader_set_candidate_encodings},
  { NULL, NULL}
};

static NspMethods *gtksourcefileloader_get_methods(void) { return gtksourcefileloader_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcefileloader_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceFileSaver ----------- */


#define  NspGtkSourceFileSaver_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcefilesaver.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceFileSaver inherits from GObject 
 */

int nsp_type_gtksourcefilesaver_id=0;
NspTypeGtkSourceFileSaver *nsp_type_gtksourcefilesaver=NULL;

/*
 * Type object for NspGtkSourceFileSaver 
 * all the instance of NspTypeGtkSourceFileSaver share the same id. 
 * nsp_type_gtksourcefilesaver: is an instance of NspTypeGtkSourceFileSaver 
 *    used for objects of NspGtkSourceFileSaver type (i.e built with new_gtksourcefilesaver) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceFileSaver *new_type_gtksourcefilesaver(type_mode mode)
{
  NspTypeGtkSourceFileSaver *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcefilesaver != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcefilesaver;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcefilesaver_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcefilesaver_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcefilesaver;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcefilesaver */ 

  top->s_type =  (s_type_func *) nsp_gtksourcefilesaver_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcefilesaver_type_short_string;
  /* top->create = (create_func*) int_gtksourcefilesaver_create;*/

  /* specific methods for gtksourcefilesaver */

  type->init = (init_func *) init_gtksourcefilesaver;

  /* 
   * NspGtkSourceFileSaver interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcefilesaver_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceFileSaver called nsp_type_gtksourcefilesaver
       */
      type->id =  nsp_type_gtksourcefilesaver_id = nsp_new_type_id();
      nsp_type_gtksourcefilesaver = type;
      if ( nsp_register_type(nsp_type_gtksourcefilesaver) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcefilesaver, GTK_SOURCE_TYPE_FILE_SAVER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcefilesaver(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcefilesaver_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceFileSaver instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcefilesaver(NspGtkSourceFileSaver *Obj,NspTypeGtkSourceFileSaver *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceFileSaver 
 */

NspGtkSourceFileSaver *new_gtksourcefilesaver() 
{
  NspGtkSourceFileSaver *loc;
  /* type must exists */
  nsp_type_gtksourcefilesaver = new_type_gtksourcefilesaver(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceFileSaver)))== NULLGTKSOURCEFILESAVER) return loc;
  /* initialize object */
  if ( init_gtksourcefilesaver(loc,nsp_type_gtksourcefilesaver) == FAIL) return NULLGTKSOURCEFILESAVER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceFileSaver 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcefilesaver_type_name[]="GtkSourceFileSaver";
static char gtksourcefilesaver_short_type_name[]="GtkSourceFileSaver";

static char *nsp_gtksourcefilesaver_type_as_string(void)
{
  return(gtksourcefilesaver_type_name);
}

static char *nsp_gtksourcefilesaver_type_short_string(NspObject *v)
{
  return(gtksourcefilesaver_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceFileSaver objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceFileSaver   *nsp_gtksourcefilesaver_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcefilesaver_id)  == TRUE  ) return ((NspGtkSourceFileSaver *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcefilesaver));
  return NULL;
}

int IsGtkSourceFileSaverObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcefilesaver_id);
}

int IsGtkSourceFileSaver(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcefilesaver_id);
}

NspGtkSourceFileSaver  *GetGtkSourceFileSaverCopy(Stack stack, int i)
{
  if (  GetGtkSourceFileSaver(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceFileSaver  *GetGtkSourceFileSaver(Stack stack, int i)
{
  NspGtkSourceFileSaver *M;
  if (( M = nsp_gtksourcefilesaver_object(NthObj(i))) == NULLGTKSOURCEFILESAVER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceFileSaver *gtksourcefilesaver_copy(NspGtkSourceFileSaver *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefilesaver);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcefilesaver);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceFileSaver
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_file_saver_new_with_target (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check,obj_check, t_end};
  NspGObject *buffer, *file, *target_location;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer, &nsp_type_gtksourcefile, &file, &nsp_type_gfile, &target_location) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_file_saver_new_with_target(GTK_SOURCE_BUFFER(buffer->obj),GTK_SOURCE_FILE(file->obj),G_FILE(target_location->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcefilesaver = new_type_gtksourcefilesaver(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefilesaver);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_file_saver_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *buffer, *file;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer, &nsp_type_gtksourcefile, &file) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_file_saver_new(GTK_SOURCE_BUFFER(buffer->obj),GTK_SOURCE_FILE(file->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcefilesaver = new_type_gtksourcefilesaver(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefilesaver);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_saver_get_buffer(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_buffer(GTK_SOURCE_FILE_SAVER(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_saver_get_compression_type(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_compression_type(GTK_SOURCE_FILE_SAVER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_saver_get_encoding(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_encoding(GTK_SOURCE_FILE_SAVER(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_saver_get_file(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceFile *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_file(GTK_SOURCE_FILE_SAVER(self->obj));
  nsp_type_gtksourcefile = new_type_gtksourcefile(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcefile))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_saver_get_flags(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  guint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_flags(GTK_SOURCE_FILE_SAVER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_saver_get_location(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  GFile *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_location(GTK_SOURCE_FILE_SAVER(self->obj));
  nsp_type_gfile = new_type_gfile(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gfile))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_file_saver_get_newline_type(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_file_saver_get_newline_type(GTK_SOURCE_FILE_SAVER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_saver_save_finish(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *result;
  GError *error = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &result) == FAIL) return RET_BUG;
    ret =gtk_source_file_saver_save_finish(GTK_SOURCE_FILE_SAVER(self->obj),G_ASYNC_RESULT(result->obj),&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_file_saver_set_compression_type(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceCompressionType compression_type;
  NspObject *nsp_compression_type = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_compression_type) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_COMPRESSION_TYPE, nsp_compression_type, &compression_type)== FAIL)
      return RET_BUG;
    gtk_source_file_saver_set_compression_type(GTK_SOURCE_FILE_SAVER(self->obj),compression_type);
  return 0;
}

static int _wrap_gtk_source_file_saver_set_encoding(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceEncoding *encoding = NULL;
  NspObject *nsp_encoding = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_encoding) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_encoding, GTK_SOURCE_TYPE_ENCODING))
      encoding = nspg_boxed_get(nsp_encoding, GtkSourceEncoding);
  else {
      Scierror( "Error: encoding should be a GtkSourceEncoding\n");
      return RET_BUG;
  }
    gtk_source_file_saver_set_encoding(GTK_SOURCE_FILE_SAVER(self->obj),encoding);
  return 0;
}

static int _wrap_gtk_source_file_saver_set_flags(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceFileSaverFlags flags;
  NspObject *nsp_flags = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_flags) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GTK_SOURCE_TYPE_FILE_SAVER_FLAGS, nsp_flags, &flags)==FAIL)
      return RET_BUG;
    gtk_source_file_saver_set_flags(GTK_SOURCE_FILE_SAVER(self->obj),flags);
  return 0;
}

static int _wrap_gtk_source_file_saver_set_newline_type(NspGtkSourceFileSaver *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceNewlineType newline_type;
  NspObject *nsp_newline_type = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_newline_type) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_NEWLINE_TYPE, nsp_newline_type, &newline_type)== FAIL)
      return RET_BUG;
    gtk_source_file_saver_set_newline_type(GTK_SOURCE_FILE_SAVER(self->obj),newline_type);
  return 0;
}

static NspMethods gtksourcefilesaver_methods[] = {
  {"get_buffer",(nsp_method *) _wrap_gtk_source_file_saver_get_buffer},
  {"get_compression_type",(nsp_method *) _wrap_gtk_source_file_saver_get_compression_type},
  {"get_encoding",(nsp_method *) _wrap_gtk_source_file_saver_get_encoding},
  {"get_file",(nsp_method *) _wrap_gtk_source_file_saver_get_file},
  {"get_flags",(nsp_method *) _wrap_gtk_source_file_saver_get_flags},
  {"get_location",(nsp_method *) _wrap_gtk_source_file_saver_get_location},
  {"get_newline_type",(nsp_method *) _wrap_gtk_source_file_saver_get_newline_type},
  {"save_finish",(nsp_method *) _wrap_gtk_source_file_saver_save_finish},
  {"set_compression_type",(nsp_method *) _wrap_gtk_source_file_saver_set_compression_type},
  {"set_encoding",(nsp_method *) _wrap_gtk_source_file_saver_set_encoding},
  {"set_flags",(nsp_method *) _wrap_gtk_source_file_saver_set_flags},
  {"set_newline_type",(nsp_method *) _wrap_gtk_source_file_saver_set_newline_type},
  { NULL, NULL}
};

static NspMethods *gtksourcefilesaver_get_methods(void) { return gtksourcefilesaver_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcefilesaver_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceGutter ----------- */


#define  NspGtkSourceGutter_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcegutter.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceGutter inherits from GtkWidget 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcegutter_id=0;
NspTypeGtkSourceGutter *nsp_type_gtksourcegutter=NULL;

/*
 * Type object for NspGtkSourceGutter 
 * all the instance of NspTypeGtkSourceGutter share the same id. 
 * nsp_type_gtksourcegutter: is an instance of NspTypeGtkSourceGutter 
 *    used for objects of NspGtkSourceGutter type (i.e built with new_gtksourcegutter) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceGutter *new_type_gtksourcegutter(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceGutter *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcegutter != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcegutter;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcegutter_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcegutter_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcegutter;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcegutter */ 

  top->s_type =  (s_type_func *) nsp_gtksourcegutter_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcegutter_type_short_string;
  /* top->create = (create_func*) int_gtksourcegutter_create;*/

  /* specific methods for gtksourcegutter */

  type->init = (init_func *) init_gtksourcegutter;

  /* 
   * NspGtkSourceGutter interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcegutter_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceGutter called nsp_type_gtksourcegutter
       */
      type->id =  nsp_type_gtksourcegutter_id = nsp_new_type_id();
      nsp_type_gtksourcegutter = type;
      if ( nsp_register_type(nsp_type_gtksourcegutter) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcegutter, GTK_SOURCE_TYPE_GUTTER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcegutter(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcegutter_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceGutter instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcegutter(NspGtkSourceGutter *Obj,NspTypeGtkSourceGutter *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceGutter 
 */

NspGtkSourceGutter *new_gtksourcegutter() 
{
  NspGtkSourceGutter *loc;
  /* type must exists */
  nsp_type_gtksourcegutter = new_type_gtksourcegutter(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceGutter)))== NULLGTKSOURCEGUTTER) return loc;
  /* initialize object */
  if ( init_gtksourcegutter(loc,nsp_type_gtksourcegutter) == FAIL) return NULLGTKSOURCEGUTTER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceGutter 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcegutter_type_name[]="GtkSourceGutter";
static char gtksourcegutter_short_type_name[]="GtkSourceGutter";

static char *nsp_gtksourcegutter_type_as_string(void)
{
  return(gtksourcegutter_type_name);
}

static char *nsp_gtksourcegutter_type_short_string(NspObject *v)
{
  return(gtksourcegutter_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceGutter objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceGutter   *nsp_gtksourcegutter_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcegutter_id)  == TRUE  ) return ((NspGtkSourceGutter *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcegutter));
  return NULL;
}

int IsGtkSourceGutterObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcegutter_id);
}

int IsGtkSourceGutter(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcegutter_id);
}

NspGtkSourceGutter  *GetGtkSourceGutterCopy(Stack stack, int i)
{
  if (  GetGtkSourceGutter(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceGutter  *GetGtkSourceGutter(Stack stack, int i)
{
  NspGtkSourceGutter *M;
  if (( M = nsp_gtksourcegutter_object(NthObj(i))) == NULLGTKSOURCEGUTTER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceGutter *gtksourcegutter_copy(NspGtkSourceGutter *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutter);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutter);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceGutter
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_gutter_get_view(NspGtkSourceGutter *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_get_view(GTK_SOURCE_GUTTER(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_insert(NspGtkSourceGutter *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int, t_end};
  NspGObject *renderer;
  int position, ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcegutterrenderer, &renderer, &position) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_insert(GTK_SOURCE_GUTTER(self->obj),GTK_SOURCE_GUTTER_RENDERER(renderer->obj),position);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_remove(NspGtkSourceGutter *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *renderer;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcegutterrenderer, &renderer) == FAIL) return RET_BUG;
    gtk_source_gutter_remove(GTK_SOURCE_GUTTER(self->obj),GTK_SOURCE_GUTTER_RENDERER(renderer->obj));
  return 0;
}

static int _wrap_gtk_source_gutter_reorder(NspGtkSourceGutter *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int, t_end};
  NspGObject *renderer;
  int position;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcegutterrenderer, &renderer, &position) == FAIL) return RET_BUG;
    gtk_source_gutter_reorder(GTK_SOURCE_GUTTER(self->obj),GTK_SOURCE_GUTTER_RENDERER(renderer->obj),position);
  return 0;
}

static NspMethods gtksourcegutter_methods[] = {
  {"get_view",(nsp_method *) _wrap_gtk_source_gutter_get_view},
  {"insert",(nsp_method *) _wrap_gtk_source_gutter_insert},
  {"remove",(nsp_method *) _wrap_gtk_source_gutter_remove},
  {"reorder",(nsp_method *) _wrap_gtk_source_gutter_reorder},
  { NULL, NULL}
};

static NspMethods *gtksourcegutter_get_methods(void) { return gtksourcegutter_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcegutter_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceGutterLines ----------- */


#define  NspGtkSourceGutterLines_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcegutterlines.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceGutterLines inherits from GObject 
 */

int nsp_type_gtksourcegutterlines_id=0;
NspTypeGtkSourceGutterLines *nsp_type_gtksourcegutterlines=NULL;

/*
 * Type object for NspGtkSourceGutterLines 
 * all the instance of NspTypeGtkSourceGutterLines share the same id. 
 * nsp_type_gtksourcegutterlines: is an instance of NspTypeGtkSourceGutterLines 
 *    used for objects of NspGtkSourceGutterLines type (i.e built with new_gtksourcegutterlines) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceGutterLines *new_type_gtksourcegutterlines(type_mode mode)
{
  NspTypeGtkSourceGutterLines *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcegutterlines != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcegutterlines;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcegutterlines_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcegutterlines_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcegutterlines;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcegutterlines */ 

  top->s_type =  (s_type_func *) nsp_gtksourcegutterlines_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcegutterlines_type_short_string;
  /* top->create = (create_func*) int_gtksourcegutterlines_create;*/

  /* specific methods for gtksourcegutterlines */

  type->init = (init_func *) init_gtksourcegutterlines;

  /* 
   * NspGtkSourceGutterLines interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcegutterlines_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceGutterLines called nsp_type_gtksourcegutterlines
       */
      type->id =  nsp_type_gtksourcegutterlines_id = nsp_new_type_id();
      nsp_type_gtksourcegutterlines = type;
      if ( nsp_register_type(nsp_type_gtksourcegutterlines) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcegutterlines, GTK_SOURCE_TYPE_GUTTER_LINES);
      return ( mode == T_BASE ) ? type : new_type_gtksourcegutterlines(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcegutterlines_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceGutterLines instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcegutterlines(NspGtkSourceGutterLines *Obj,NspTypeGtkSourceGutterLines *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceGutterLines 
 */

NspGtkSourceGutterLines *new_gtksourcegutterlines() 
{
  NspGtkSourceGutterLines *loc;
  /* type must exists */
  nsp_type_gtksourcegutterlines = new_type_gtksourcegutterlines(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceGutterLines)))== NULLGTKSOURCEGUTTERLINES) return loc;
  /* initialize object */
  if ( init_gtksourcegutterlines(loc,nsp_type_gtksourcegutterlines) == FAIL) return NULLGTKSOURCEGUTTERLINES;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceGutterLines 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcegutterlines_type_name[]="GtkSourceGutterLines";
static char gtksourcegutterlines_short_type_name[]="GtkSourceGutterLines";

static char *nsp_gtksourcegutterlines_type_as_string(void)
{
  return(gtksourcegutterlines_type_name);
}

static char *nsp_gtksourcegutterlines_type_short_string(NspObject *v)
{
  return(gtksourcegutterlines_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceGutterLines objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceGutterLines   *nsp_gtksourcegutterlines_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcegutterlines_id)  == TRUE  ) return ((NspGtkSourceGutterLines *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcegutterlines));
  return NULL;
}

int IsGtkSourceGutterLinesObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcegutterlines_id);
}

int IsGtkSourceGutterLines(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcegutterlines_id);
}

NspGtkSourceGutterLines  *GetGtkSourceGutterLinesCopy(Stack stack, int i)
{
  if (  GetGtkSourceGutterLines(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceGutterLines  *GetGtkSourceGutterLines(Stack stack, int i)
{
  NspGtkSourceGutterLines *M;
  if (( M = nsp_gtksourcegutterlines_object(NthObj(i))) == NULLGTKSOURCEGUTTERLINES)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceGutterLines *gtksourcegutterlines_copy(NspGtkSourceGutterLines *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterlines);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterlines);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceGutterLines
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_gutter_lines_add_class(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,string, t_end};
  int line;
  char *name;
  if ( GetArgs(stack,rhs,opt,T,&line, &name) == FAIL) return RET_BUG;
    gtk_source_gutter_lines_add_class(GTK_SOURCE_GUTTER_LINES(self->obj),line,name);
  return 0;
}

static int _wrap_gtk_source_gutter_lines_get_buffer(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkTextBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_lines_get_buffer(GTK_SOURCE_GUTTER_LINES(self->obj));
  nsp_type_gtktextbuffer = new_type_gtktextbuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtktextbuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_lines_get_first(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_lines_get_first(GTK_SOURCE_GUTTER_LINES(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 131 "codegen-4.0/gtksource.override"
#line 132 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_lines_get_iter_at_line(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int, t_end};
  NspObject *nsp_o = NULL;
  GtkTextIter p_iter;
  int p_line;
  CheckLhs(0,1);
  if ( GetArgs(stack,rhs,opt,T,&p_line) == FAIL) return RET_BUG;
  gtk_source_gutter_lines_get_iter_at_line((GtkSourceGutterLines *) self->obj, &p_iter, p_line);
  nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
  if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_iter,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_o);
  return Max(lhs,1);
}

#line 6064 "gtksource.c"


static int _wrap_gtk_source_gutter_lines_get_last(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_lines_get_last(GTK_SOURCE_GUTTER_LINES(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

#line 151 "codegen-4.0/gtksource.override"
#line 152 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_lines_get_line_extent(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int,obj, t_end};
  int p_line;
  GtkSourceGutterRendererAlignmentMode p_mode;
  NspObject *nsp_p_mode = NULL;
  double p_y = 0;
  double p_height = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_line, &nsp_p_mode) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_GUTTER_RENDERER_ALIGNMENT_MODE, nsp_p_mode, &p_mode) == FAIL) return RET_BUG;
  gtk_source_gutter_lines_get_line_extent((GtkSourceGutterLines *) self->obj, p_line, p_mode, &p_y, &p_height);
  if ( nsp_move_double(stack,1,(double) p_y) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 6100 "gtksource.c"


#line 176 "codegen-4.0/gtksource.override"
#line 177 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_lines_get_line_yrange(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int,obj, t_end};
  int p_line;
  GtkSourceGutterRendererAlignmentMode p_mode;
  NspObject *nsp_p_mode = NULL;
  gint p_y = 0;
  gint p_height = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_line, &nsp_p_mode) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_GUTTER_RENDERER_ALIGNMENT_MODE, nsp_p_mode, &p_mode) == FAIL) return RET_BUG;
  gtk_source_gutter_lines_get_line_yrange((GtkSourceGutterLines *) self->obj, p_line, p_mode, &p_y, &p_height);
  if ( nsp_move_double(stack,1,(double) p_y) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 6127 "gtksource.c"


static int _wrap_gtk_source_gutter_lines_get_view(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkTextView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_lines_get_view(GTK_SOURCE_GUTTER_LINES(self->obj));
  nsp_type_gtktextview = new_type_gtktextview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtktextview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_lines_has_any_class(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int line, ret;
  if ( GetArgs(stack,rhs,opt,T,&line) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_lines_has_any_class(GTK_SOURCE_GUTTER_LINES(self->obj),line);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_lines_has_class(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,string, t_end};
  int line, ret;
  char *name;
  if ( GetArgs(stack,rhs,opt,T,&line, &name) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_lines_has_class(GTK_SOURCE_GUTTER_LINES(self->obj),line,name);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_lines_is_cursor(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int line, ret;
  if ( GetArgs(stack,rhs,opt,T,&line) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_lines_is_cursor(GTK_SOURCE_GUTTER_LINES(self->obj),line);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_lines_is_prelit(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int line, ret;
  if ( GetArgs(stack,rhs,opt,T,&line) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_lines_is_prelit(GTK_SOURCE_GUTTER_LINES(self->obj),line);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_lines_is_selected(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int line, ret;
  if ( GetArgs(stack,rhs,opt,T,&line) == FAIL) return RET_BUG;
    ret =gtk_source_gutter_lines_is_selected(GTK_SOURCE_GUTTER_LINES(self->obj),line);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_lines_remove_class(NspGtkSourceGutterLines *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int,string, t_end};
  int line;
  char *name;
  if ( GetArgs(stack,rhs,opt,T,&line, &name) == FAIL) return RET_BUG;
    gtk_source_gutter_lines_remove_class(GTK_SOURCE_GUTTER_LINES(self->obj),line,name);
  return 0;
}

static NspMethods gtksourcegutterlines_methods[] = {
  {"add_class",(nsp_method *) _wrap_gtk_source_gutter_lines_add_class},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_gutter_lines_get_buffer},
  {"get_first",(nsp_method *) _wrap_gtk_source_gutter_lines_get_first},
  {"get_iter_at_line",(nsp_method *) _wrap_gtk_source_gutter_lines_get_iter_at_line},
  {"get_last",(nsp_method *) _wrap_gtk_source_gutter_lines_get_last},
  {"get_line_extent",(nsp_method *) _wrap_gtk_source_gutter_lines_get_line_extent},
  {"get_line_yrange",(nsp_method *) _wrap_gtk_source_gutter_lines_get_line_yrange},
  {"get_view",(nsp_method *) _wrap_gtk_source_gutter_lines_get_view},
  {"has_any_class",(nsp_method *) _wrap_gtk_source_gutter_lines_has_any_class},
  {"has_class",(nsp_method *) _wrap_gtk_source_gutter_lines_has_class},
  {"is_cursor",(nsp_method *) _wrap_gtk_source_gutter_lines_is_cursor},
  {"is_prelit",(nsp_method *) _wrap_gtk_source_gutter_lines_is_prelit},
  {"is_selected",(nsp_method *) _wrap_gtk_source_gutter_lines_is_selected},
  {"remove_class",(nsp_method *) _wrap_gtk_source_gutter_lines_remove_class},
  { NULL, NULL}
};

static NspMethods *gtksourcegutterlines_get_methods(void) { return gtksourcegutterlines_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcegutterlines_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceGutterRenderer ----------- */


#define  NspGtkSourceGutterRenderer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcegutterrenderer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceGutterRenderer inherits from GtkWidget 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcegutterrenderer_id=0;
NspTypeGtkSourceGutterRenderer *nsp_type_gtksourcegutterrenderer=NULL;

/*
 * Type object for NspGtkSourceGutterRenderer 
 * all the instance of NspTypeGtkSourceGutterRenderer share the same id. 
 * nsp_type_gtksourcegutterrenderer: is an instance of NspTypeGtkSourceGutterRenderer 
 *    used for objects of NspGtkSourceGutterRenderer type (i.e built with new_gtksourcegutterrenderer) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceGutterRenderer *new_type_gtksourcegutterrenderer(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceGutterRenderer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcegutterrenderer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcegutterrenderer;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcegutterrenderer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcegutterrenderer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcegutterrenderer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcegutterrenderer */ 

  top->s_type =  (s_type_func *) nsp_gtksourcegutterrenderer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcegutterrenderer_type_short_string;
  /* top->create = (create_func*) int_gtksourcegutterrenderer_create;*/

  /* specific methods for gtksourcegutterrenderer */

  type->init = (init_func *) init_gtksourcegutterrenderer;

  /* 
   * NspGtkSourceGutterRenderer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcegutterrenderer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceGutterRenderer called nsp_type_gtksourcegutterrenderer
       */
      type->id =  nsp_type_gtksourcegutterrenderer_id = nsp_new_type_id();
      nsp_type_gtksourcegutterrenderer = type;
      if ( nsp_register_type(nsp_type_gtksourcegutterrenderer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcegutterrenderer, GTK_SOURCE_TYPE_GUTTER_RENDERER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcegutterrenderer(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcegutterrenderer_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceGutterRenderer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcegutterrenderer(NspGtkSourceGutterRenderer *Obj,NspTypeGtkSourceGutterRenderer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceGutterRenderer 
 */

NspGtkSourceGutterRenderer *new_gtksourcegutterrenderer() 
{
  NspGtkSourceGutterRenderer *loc;
  /* type must exists */
  nsp_type_gtksourcegutterrenderer = new_type_gtksourcegutterrenderer(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceGutterRenderer)))== NULLGTKSOURCEGUTTERRENDERER) return loc;
  /* initialize object */
  if ( init_gtksourcegutterrenderer(loc,nsp_type_gtksourcegutterrenderer) == FAIL) return NULLGTKSOURCEGUTTERRENDERER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceGutterRenderer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcegutterrenderer_type_name[]="GtkSourceGutterRenderer";
static char gtksourcegutterrenderer_short_type_name[]="GtkSourceGutterRenderer";

static char *nsp_gtksourcegutterrenderer_type_as_string(void)
{
  return(gtksourcegutterrenderer_type_name);
}

static char *nsp_gtksourcegutterrenderer_type_short_string(NspObject *v)
{
  return(gtksourcegutterrenderer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceGutterRenderer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceGutterRenderer   *nsp_gtksourcegutterrenderer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcegutterrenderer_id)  == TRUE  ) return ((NspGtkSourceGutterRenderer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcegutterrenderer));
  return NULL;
}

int IsGtkSourceGutterRendererObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcegutterrenderer_id);
}

int IsGtkSourceGutterRenderer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcegutterrenderer_id);
}

NspGtkSourceGutterRenderer  *GetGtkSourceGutterRendererCopy(Stack stack, int i)
{
  if (  GetGtkSourceGutterRenderer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceGutterRenderer  *GetGtkSourceGutterRenderer(Stack stack, int i)
{
  NspGtkSourceGutterRenderer *M;
  if (( M = nsp_gtksourcegutterrenderer_object(NthObj(i))) == NULLGTKSOURCEGUTTERRENDERER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceGutterRenderer *gtksourcegutterrenderer_copy(NspGtkSourceGutterRenderer *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrenderer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrenderer);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceGutterRenderer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_gutter_renderer_activate(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,s_int,obj,s_int, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL, *nsp_area, *nsp_state = NULL;
  GdkRectangle area = { 0, 0, 0, 0 };
  int button, n_presses;
  GdkModifierType state;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter, &nsp_area, &button, &nsp_state, &n_presses) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (!nsp_gdk_rectangle_from_object(nsp_area, &area))
      return RET_BUG;
  if (nspg_flags_get_value(GDK_TYPE_MODIFIER_TYPE, nsp_state, &state)==FAIL)
      return RET_BUG;
    gtk_source_gutter_renderer_activate(GTK_SOURCE_GUTTER_RENDERER(self->obj),iter,&area,button,state,n_presses);
  return 0;
}

#line 201 "codegen-4.0/gtksource.override"
#line 202 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_renderer_align_cell(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {s_int,s_double,s_double, t_end};
  int p_line;
  double p_width;
  double p_height;
  gfloat p_x = 0;
  gfloat p_y = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_line, &p_width, &p_height) == FAIL) return RET_BUG;
  gtk_source_gutter_renderer_align_cell((GtkSourceGutterRenderer *) self->obj, p_line, p_width, p_height, &p_x, &p_y);
  if ( nsp_move_double(stack,1,(double) p_x) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_y) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 6476 "gtksource.c"


static int _wrap_gtk_source_gutter_renderer_get_alignment_mode(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_alignment_mode(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_buffer(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_buffer(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_view(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_view(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_xalign(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_xalign(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_xpad(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_xpad(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_yalign(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_yalign(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_get_ypad(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_get_ypad(GTK_SOURCE_GUTTER_RENDERER(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_query_activatable(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL, *nsp_area;
  GdkRectangle area = { 0, 0, 0, 0 };
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter, &nsp_area) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (!nsp_gdk_rectangle_from_object(nsp_area, &area))
      return RET_BUG;
    ret =gtk_source_gutter_renderer_query_activatable(GTK_SOURCE_GUTTER_RENDERER(self->obj),iter,&area);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_set_alignment_mode(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceGutterRendererAlignmentMode mode;
  NspObject *nsp_mode = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_mode) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_GUTTER_RENDERER_ALIGNMENT_MODE, nsp_mode, &mode)== FAIL)
      return RET_BUG;
    gtk_source_gutter_renderer_set_alignment_mode(GTK_SOURCE_GUTTER_RENDERER(self->obj),mode);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_set_xalign(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double xalign;
  if ( GetArgs(stack,rhs,opt,T,&xalign) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_set_xalign(GTK_SOURCE_GUTTER_RENDERER(self->obj),xalign);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_set_xpad(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int xpad;
  if ( GetArgs(stack,rhs,opt,T,&xpad) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_set_xpad(GTK_SOURCE_GUTTER_RENDERER(self->obj),xpad);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_set_yalign(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double, t_end};
  double yalign;
  if ( GetArgs(stack,rhs,opt,T,&yalign) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_set_yalign(GTK_SOURCE_GUTTER_RENDERER(self->obj),yalign);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_set_ypad(NspGtkSourceGutterRenderer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int ypad;
  if ( GetArgs(stack,rhs,opt,T,&ypad) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_set_ypad(GTK_SOURCE_GUTTER_RENDERER(self->obj),ypad);
  return 0;
}

static NspMethods gtksourcegutterrenderer_methods[] = {
  {"activate",(nsp_method *) _wrap_gtk_source_gutter_renderer_activate},
  {"align_cell",(nsp_method *) _wrap_gtk_source_gutter_renderer_align_cell},
  {"get_alignment_mode",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_alignment_mode},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_buffer},
  {"get_view",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_view},
  {"get_xalign",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_xalign},
  {"get_xpad",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_xpad},
  {"get_yalign",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_yalign},
  {"get_ypad",(nsp_method *) _wrap_gtk_source_gutter_renderer_get_ypad},
  {"query_activatable",(nsp_method *) _wrap_gtk_source_gutter_renderer_query_activatable},
  {"set_alignment_mode",(nsp_method *) _wrap_gtk_source_gutter_renderer_set_alignment_mode},
  {"set_xalign",(nsp_method *) _wrap_gtk_source_gutter_renderer_set_xalign},
  {"set_xpad",(nsp_method *) _wrap_gtk_source_gutter_renderer_set_xpad},
  {"set_yalign",(nsp_method *) _wrap_gtk_source_gutter_renderer_set_yalign},
  {"set_ypad",(nsp_method *) _wrap_gtk_source_gutter_renderer_set_ypad},
  { NULL, NULL}
};

static NspMethods *gtksourcegutterrenderer_get_methods(void) { return gtksourcegutterrenderer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcegutterrenderer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceGutterRendererPixbuf ----------- */


#define  NspGtkSourceGutterRendererPixbuf_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcegutterrendererpixbuf.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceGutterRendererPixbuf inherits from GtkSourceGutterRenderer 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcegutterrendererpixbuf_id=0;
NspTypeGtkSourceGutterRendererPixbuf *nsp_type_gtksourcegutterrendererpixbuf=NULL;

/*
 * Type object for NspGtkSourceGutterRendererPixbuf 
 * all the instance of NspTypeGtkSourceGutterRendererPixbuf share the same id. 
 * nsp_type_gtksourcegutterrendererpixbuf: is an instance of NspTypeGtkSourceGutterRendererPixbuf 
 *    used for objects of NspGtkSourceGutterRendererPixbuf type (i.e built with new_gtksourcegutterrendererpixbuf) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceGutterRendererPixbuf *new_type_gtksourcegutterrendererpixbuf(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceGutterRendererPixbuf *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcegutterrendererpixbuf != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcegutterrendererpixbuf;
    }
  if (( type =  malloc(sizeof(NspTypeGtkSourceGutterRenderer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtksourcegutterrenderer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcegutterrendererpixbuf_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcegutterrendererpixbuf_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcegutterrendererpixbuf;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcegutterrendererpixbuf */ 

  top->s_type =  (s_type_func *) nsp_gtksourcegutterrendererpixbuf_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcegutterrendererpixbuf_type_short_string;
  /* top->create = (create_func*) int_gtksourcegutterrendererpixbuf_create;*/

  /* specific methods for gtksourcegutterrendererpixbuf */

  type->init = (init_func *) init_gtksourcegutterrendererpixbuf;

  /* 
   * NspGtkSourceGutterRendererPixbuf interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcegutterrendererpixbuf_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceGutterRendererPixbuf called nsp_type_gtksourcegutterrendererpixbuf
       */
      type->id =  nsp_type_gtksourcegutterrendererpixbuf_id = nsp_new_type_id();
      nsp_type_gtksourcegutterrendererpixbuf = type;
      if ( nsp_register_type(nsp_type_gtksourcegutterrendererpixbuf) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcegutterrendererpixbuf, GTK_SOURCE_TYPE_GUTTER_RENDERER_PIXBUF);
      return ( mode == T_BASE ) ? type : new_type_gtksourcegutterrendererpixbuf(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcegutterrendererpixbuf_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceGutterRendererPixbuf instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcegutterrendererpixbuf(NspGtkSourceGutterRendererPixbuf *Obj,NspTypeGtkSourceGutterRendererPixbuf *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceGutterRendererPixbuf 
 */

NspGtkSourceGutterRendererPixbuf *new_gtksourcegutterrendererpixbuf() 
{
  NspGtkSourceGutterRendererPixbuf *loc;
  /* type must exists */
  nsp_type_gtksourcegutterrendererpixbuf = new_type_gtksourcegutterrendererpixbuf(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceGutterRendererPixbuf)))== NULLGTKSOURCEGUTTERRENDERERPIXBUF) return loc;
  /* initialize object */
  if ( init_gtksourcegutterrendererpixbuf(loc,nsp_type_gtksourcegutterrendererpixbuf) == FAIL) return NULLGTKSOURCEGUTTERRENDERERPIXBUF;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceGutterRendererPixbuf 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcegutterrendererpixbuf_type_name[]="GtkSourceGutterRendererPixbuf";
static char gtksourcegutterrendererpixbuf_short_type_name[]="GtkSourceGutterRendererPixbuf";

static char *nsp_gtksourcegutterrendererpixbuf_type_as_string(void)
{
  return(gtksourcegutterrendererpixbuf_type_name);
}

static char *nsp_gtksourcegutterrendererpixbuf_type_short_string(NspObject *v)
{
  return(gtksourcegutterrendererpixbuf_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceGutterRendererPixbuf objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceGutterRendererPixbuf   *nsp_gtksourcegutterrendererpixbuf_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcegutterrendererpixbuf_id)  == TRUE  ) return ((NspGtkSourceGutterRendererPixbuf *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcegutterrendererpixbuf));
  return NULL;
}

int IsGtkSourceGutterRendererPixbufObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcegutterrendererpixbuf_id);
}

int IsGtkSourceGutterRendererPixbuf(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcegutterrendererpixbuf_id);
}

NspGtkSourceGutterRendererPixbuf  *GetGtkSourceGutterRendererPixbufCopy(Stack stack, int i)
{
  if (  GetGtkSourceGutterRendererPixbuf(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceGutterRendererPixbuf  *GetGtkSourceGutterRendererPixbuf(Stack stack, int i)
{
  NspGtkSourceGutterRendererPixbuf *M;
  if (( M = nsp_gtksourcegutterrendererpixbuf_object(NthObj(i))) == NULLGTKSOURCEGUTTERRENDERERPIXBUF)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceGutterRendererPixbuf *gtksourcegutterrendererpixbuf_copy(NspGtkSourceGutterRendererPixbuf *self)
{
  /* return gtksourcegutterrenderer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrendererpixbuf);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrendererpixbuf);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceGutterRendererPixbuf
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_gutter_renderer_pixbuf_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_gutter_renderer_pixbuf_new())== NULL) return RET_BUG;

  nsp_type_gtksourcegutterrendererpixbuf = new_type_gtksourcegutterrendererpixbuf(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcegutterrendererpixbuf);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_get_gicon(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  GIcon *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_pixbuf_get_gicon(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj));
  nsp_type_gicon = new_type_gicon(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gicon))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_get_icon_name(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_pixbuf_get_icon_name(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_get_paintable(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  GdkPaintable *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_gutter_renderer_pixbuf_get_paintable(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj));
  nsp_type_gdkpaintable = new_type_gdkpaintable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpaintable))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_overlay_paintable(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *paintable;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpaintable, &paintable) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_pixbuf_overlay_paintable(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj),GDK_PAINTABLE(paintable->obj));
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_set_gicon(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *icon;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gicon, &icon) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_pixbuf_set_gicon(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj),G_ICON(icon->obj));
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_set_icon_name(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *icon_name;
  if ( GetArgs(stack,rhs,opt,T,&icon_name) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_pixbuf_set_icon_name(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj),icon_name);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_pixbuf_set_paintable(NspGtkSourceGutterRendererPixbuf *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *paintable;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gdkpaintable, &paintable) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_pixbuf_set_paintable(GTK_SOURCE_GUTTER_RENDERER_PIXBUF(self->obj),GDK_PAINTABLE(paintable->obj));
  return 0;
}

static NspMethods gtksourcegutterrendererpixbuf_methods[] = {
  {"get_gicon",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_get_gicon},
  {"get_icon_name",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_get_icon_name},
  {"get_paintable",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_get_paintable},
  {"overlay_paintable",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_overlay_paintable},
  {"set_gicon",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_set_gicon},
  {"set_icon_name",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_set_icon_name},
  {"set_paintable",(nsp_method *) _wrap_gtk_source_gutter_renderer_pixbuf_set_paintable},
  { NULL, NULL}
};

static NspMethods *gtksourcegutterrendererpixbuf_get_methods(void) { return gtksourcegutterrendererpixbuf_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcegutterrendererpixbuf_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceGutterRendererText ----------- */


#define  NspGtkSourceGutterRendererText_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcegutterrenderertext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceGutterRendererText inherits from GtkSourceGutterRenderer 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcegutterrenderertext_id=0;
NspTypeGtkSourceGutterRendererText *nsp_type_gtksourcegutterrenderertext=NULL;

/*
 * Type object for NspGtkSourceGutterRendererText 
 * all the instance of NspTypeGtkSourceGutterRendererText share the same id. 
 * nsp_type_gtksourcegutterrenderertext: is an instance of NspTypeGtkSourceGutterRendererText 
 *    used for objects of NspGtkSourceGutterRendererText type (i.e built with new_gtksourcegutterrenderertext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceGutterRendererText *new_type_gtksourcegutterrenderertext(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceGutterRendererText *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcegutterrenderertext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcegutterrenderertext;
    }
  if (( type =  malloc(sizeof(NspTypeGtkSourceGutterRenderer))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtksourcegutterrenderer(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcegutterrenderertext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcegutterrenderertext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcegutterrenderertext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcegutterrenderertext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcegutterrenderertext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcegutterrenderertext_type_short_string;
  /* top->create = (create_func*) int_gtksourcegutterrenderertext_create;*/

  /* specific methods for gtksourcegutterrenderertext */

  type->init = (init_func *) init_gtksourcegutterrenderertext;

  /* 
   * NspGtkSourceGutterRendererText interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcegutterrenderertext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceGutterRendererText called nsp_type_gtksourcegutterrenderertext
       */
      type->id =  nsp_type_gtksourcegutterrenderertext_id = nsp_new_type_id();
      nsp_type_gtksourcegutterrenderertext = type;
      if ( nsp_register_type(nsp_type_gtksourcegutterrenderertext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcegutterrenderertext, GTK_SOURCE_TYPE_GUTTER_RENDERER_TEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcegutterrenderertext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcegutterrenderertext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceGutterRendererText instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcegutterrenderertext(NspGtkSourceGutterRendererText *Obj,NspTypeGtkSourceGutterRendererText *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceGutterRendererText 
 */

NspGtkSourceGutterRendererText *new_gtksourcegutterrenderertext() 
{
  NspGtkSourceGutterRendererText *loc;
  /* type must exists */
  nsp_type_gtksourcegutterrenderertext = new_type_gtksourcegutterrenderertext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceGutterRendererText)))== NULLGTKSOURCEGUTTERRENDERERTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcegutterrenderertext(loc,nsp_type_gtksourcegutterrenderertext) == FAIL) return NULLGTKSOURCEGUTTERRENDERERTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceGutterRendererText 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcegutterrenderertext_type_name[]="GtkSourceGutterRendererText";
static char gtksourcegutterrenderertext_short_type_name[]="GtkSourceGutterRendererText";

static char *nsp_gtksourcegutterrenderertext_type_as_string(void)
{
  return(gtksourcegutterrenderertext_type_name);
}

static char *nsp_gtksourcegutterrenderertext_type_short_string(NspObject *v)
{
  return(gtksourcegutterrenderertext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceGutterRendererText objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceGutterRendererText   *nsp_gtksourcegutterrenderertext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcegutterrenderertext_id)  == TRUE  ) return ((NspGtkSourceGutterRendererText *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcegutterrenderertext));
  return NULL;
}

int IsGtkSourceGutterRendererTextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcegutterrenderertext_id);
}

int IsGtkSourceGutterRendererText(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcegutterrenderertext_id);
}

NspGtkSourceGutterRendererText  *GetGtkSourceGutterRendererTextCopy(Stack stack, int i)
{
  if (  GetGtkSourceGutterRendererText(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceGutterRendererText  *GetGtkSourceGutterRendererText(Stack stack, int i)
{
  NspGtkSourceGutterRendererText *M;
  if (( M = nsp_gtksourcegutterrenderertext_object(NthObj(i))) == NULLGTKSOURCEGUTTERRENDERERTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceGutterRendererText *gtksourcegutterrenderertext_copy(NspGtkSourceGutterRendererText *self)
{
  /* return gtksourcegutterrenderer_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrenderertext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcegutterrenderertext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceGutterRendererText
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_gutter_renderer_text_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_gutter_renderer_text_new())== NULL) return RET_BUG;

  nsp_type_gtksourcegutterrenderertext = new_type_gtksourcegutterrenderertext(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcegutterrenderertext);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 225 "codegen-4.0/gtksource.override"
#line 226 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_renderer_text_measure(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {string, t_end};
  char *p_text;
  gint p_width = 0;
  gint p_height = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_text) == FAIL) return RET_BUG;
  gtk_source_gutter_renderer_text_measure((GtkSourceGutterRendererText *) self->obj, p_text, &p_width, &p_height);
  if ( nsp_move_double(stack,1,(double) p_width) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 7183 "gtksource.c"


#line 247 "codegen-4.0/gtksource.override"
#line 248 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_gutter_renderer_text_measure_markup(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {string, t_end};
  char *p_markup;
  gint p_width = 0;
  gint p_height = 0;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_markup) == FAIL) return RET_BUG;
  gtk_source_gutter_renderer_text_measure_markup((GtkSourceGutterRendererText *) self->obj, p_markup, &p_width, &p_height);
  if ( nsp_move_double(stack,1,(double) p_width) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_height) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 7207 "gtksource.c"


static int _wrap_gtk_source_gutter_renderer_text_set_markup(NspGtkSourceGutterRendererText *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  char *markup;
  int length;
  if ( GetArgs(stack,rhs,opt,T,&markup, &length) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_text_set_markup(GTK_SOURCE_GUTTER_RENDERER_TEXT(self->obj),markup,length);
  return 0;
}

static int _wrap_gtk_source_gutter_renderer_text_set_text(NspGtkSourceGutterRendererText *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  char *text;
  int length;
  if ( GetArgs(stack,rhs,opt,T,&text, &length) == FAIL) return RET_BUG;
    gtk_source_gutter_renderer_text_set_text(GTK_SOURCE_GUTTER_RENDERER_TEXT(self->obj),text,length);
  return 0;
}

static NspMethods gtksourcegutterrenderertext_methods[] = {
  {"measure",(nsp_method *) _wrap_gtk_source_gutter_renderer_text_measure},
  {"measure_markup",(nsp_method *) _wrap_gtk_source_gutter_renderer_text_measure_markup},
  {"set_markup",(nsp_method *) _wrap_gtk_source_gutter_renderer_text_set_markup},
  {"set_text",(nsp_method *) _wrap_gtk_source_gutter_renderer_text_set_text},
  { NULL, NULL}
};

static NspMethods *gtksourcegutterrenderertext_get_methods(void) { return gtksourcegutterrenderertext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcegutterrenderertext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceHover ----------- */


#define  NspGtkSourceHover_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcehover.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceHover inherits from GObject 
 */

int nsp_type_gtksourcehover_id=0;
NspTypeGtkSourceHover *nsp_type_gtksourcehover=NULL;

/*
 * Type object for NspGtkSourceHover 
 * all the instance of NspTypeGtkSourceHover share the same id. 
 * nsp_type_gtksourcehover: is an instance of NspTypeGtkSourceHover 
 *    used for objects of NspGtkSourceHover type (i.e built with new_gtksourcehover) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceHover *new_type_gtksourcehover(type_mode mode)
{
  NspTypeGtkSourceHover *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcehover != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcehover;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcehover_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcehover_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcehover;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcehover */ 

  top->s_type =  (s_type_func *) nsp_gtksourcehover_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcehover_type_short_string;
  /* top->create = (create_func*) int_gtksourcehover_create;*/

  /* specific methods for gtksourcehover */

  type->init = (init_func *) init_gtksourcehover;

  /* 
   * NspGtkSourceHover interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcehover_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceHover called nsp_type_gtksourcehover
       */
      type->id =  nsp_type_gtksourcehover_id = nsp_new_type_id();
      nsp_type_gtksourcehover = type;
      if ( nsp_register_type(nsp_type_gtksourcehover) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcehover, GTK_SOURCE_TYPE_HOVER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcehover(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcehover_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceHover instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcehover(NspGtkSourceHover *Obj,NspTypeGtkSourceHover *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceHover 
 */

NspGtkSourceHover *new_gtksourcehover() 
{
  NspGtkSourceHover *loc;
  /* type must exists */
  nsp_type_gtksourcehover = new_type_gtksourcehover(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceHover)))== NULLGTKSOURCEHOVER) return loc;
  /* initialize object */
  if ( init_gtksourcehover(loc,nsp_type_gtksourcehover) == FAIL) return NULLGTKSOURCEHOVER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceHover 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcehover_type_name[]="GtkSourceHover";
static char gtksourcehover_short_type_name[]="GtkSourceHover";

static char *nsp_gtksourcehover_type_as_string(void)
{
  return(gtksourcehover_type_name);
}

static char *nsp_gtksourcehover_type_short_string(NspObject *v)
{
  return(gtksourcehover_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceHover objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceHover   *nsp_gtksourcehover_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcehover_id)  == TRUE  ) return ((NspGtkSourceHover *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcehover));
  return NULL;
}

int IsGtkSourceHoverObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcehover_id);
}

int IsGtkSourceHover(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcehover_id);
}

NspGtkSourceHover  *GetGtkSourceHoverCopy(Stack stack, int i)
{
  if (  GetGtkSourceHover(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceHover  *GetGtkSourceHover(Stack stack, int i)
{
  NspGtkSourceHover *M;
  if (( M = nsp_gtksourcehover_object(NthObj(i))) == NULLGTKSOURCEHOVER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceHover *gtksourcehover_copy(NspGtkSourceHover *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehover);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehover);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceHover
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_hover_add_provider(NspGtkSourceHover *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcehoverprovider, &provider) == FAIL) return RET_BUG;
    gtk_source_hover_add_provider(GTK_SOURCE_HOVER(self->obj),GTK_SOURCE_HOVER_PROVIDER(provider->obj));
  return 0;
}

static int _wrap_gtk_source_hover_remove_provider(NspGtkSourceHover *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *provider;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcehoverprovider, &provider) == FAIL) return RET_BUG;
    gtk_source_hover_remove_provider(GTK_SOURCE_HOVER(self->obj),GTK_SOURCE_HOVER_PROVIDER(provider->obj));
  return 0;
}

static NspMethods gtksourcehover_methods[] = {
  {"add_provider",(nsp_method *) _wrap_gtk_source_hover_add_provider},
  {"remove_provider",(nsp_method *) _wrap_gtk_source_hover_remove_provider},
  { NULL, NULL}
};

static NspMethods *gtksourcehover_get_methods(void) { return gtksourcehover_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcehover_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceHoverContext ----------- */


#define  NspGtkSourceHoverContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcehovercontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceHoverContext inherits from GObject 
 */

int nsp_type_gtksourcehovercontext_id=0;
NspTypeGtkSourceHoverContext *nsp_type_gtksourcehovercontext=NULL;

/*
 * Type object for NspGtkSourceHoverContext 
 * all the instance of NspTypeGtkSourceHoverContext share the same id. 
 * nsp_type_gtksourcehovercontext: is an instance of NspTypeGtkSourceHoverContext 
 *    used for objects of NspGtkSourceHoverContext type (i.e built with new_gtksourcehovercontext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceHoverContext *new_type_gtksourcehovercontext(type_mode mode)
{
  NspTypeGtkSourceHoverContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcehovercontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcehovercontext;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcehovercontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcehovercontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcehovercontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcehovercontext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcehovercontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcehovercontext_type_short_string;
  /* top->create = (create_func*) int_gtksourcehovercontext_create;*/

  /* specific methods for gtksourcehovercontext */

  type->init = (init_func *) init_gtksourcehovercontext;

  /* 
   * NspGtkSourceHoverContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcehovercontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceHoverContext called nsp_type_gtksourcehovercontext
       */
      type->id =  nsp_type_gtksourcehovercontext_id = nsp_new_type_id();
      nsp_type_gtksourcehovercontext = type;
      if ( nsp_register_type(nsp_type_gtksourcehovercontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcehovercontext, GTK_SOURCE_TYPE_HOVER_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcehovercontext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcehovercontext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceHoverContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcehovercontext(NspGtkSourceHoverContext *Obj,NspTypeGtkSourceHoverContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceHoverContext 
 */

NspGtkSourceHoverContext *new_gtksourcehovercontext() 
{
  NspGtkSourceHoverContext *loc;
  /* type must exists */
  nsp_type_gtksourcehovercontext = new_type_gtksourcehovercontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceHoverContext)))== NULLGTKSOURCEHOVERCONTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcehovercontext(loc,nsp_type_gtksourcehovercontext) == FAIL) return NULLGTKSOURCEHOVERCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceHoverContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcehovercontext_type_name[]="GtkSourceHoverContext";
static char gtksourcehovercontext_short_type_name[]="GtkSourceHoverContext";

static char *nsp_gtksourcehovercontext_type_as_string(void)
{
  return(gtksourcehovercontext_type_name);
}

static char *nsp_gtksourcehovercontext_type_short_string(NspObject *v)
{
  return(gtksourcehovercontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceHoverContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceHoverContext   *nsp_gtksourcehovercontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcehovercontext_id)  == TRUE  ) return ((NspGtkSourceHoverContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcehovercontext));
  return NULL;
}

int IsGtkSourceHoverContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcehovercontext_id);
}

int IsGtkSourceHoverContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcehovercontext_id);
}

NspGtkSourceHoverContext  *GetGtkSourceHoverContextCopy(Stack stack, int i)
{
  if (  GetGtkSourceHoverContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceHoverContext  *GetGtkSourceHoverContext(Stack stack, int i)
{
  NspGtkSourceHoverContext *M;
  if (( M = nsp_gtksourcehovercontext_object(NthObj(i))) == NULLGTKSOURCEHOVERCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceHoverContext *gtksourcehovercontext_copy(NspGtkSourceHoverContext *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehovercontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehovercontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceHoverContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
#line 269 "codegen-4.0/gtksource.override"
#line 270 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_hover_context_get_bounds(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GtkTextIter p_begin;
  GtkTextIter p_end;
  gboolean ret;
  CheckLhs(0,3);
  CheckRhs(0,0);
  ret = gtk_source_hover_context_get_bounds((GtkSourceHoverContext *) self->obj, &p_begin, &p_end);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_begin,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  return Max(lhs,1);
}

#line 7689 "gtksource.c"


static int _wrap_gtk_source_hover_context_get_buffer(NspGtkSourceHoverContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_hover_context_get_buffer(GTK_SOURCE_HOVER_CONTEXT(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 299 "codegen-4.0/gtksource.override"
#line 300 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_hover_context_get_iter(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GtkTextIter p_iter;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gtk_source_hover_context_get_iter((GtkSourceHoverContext *) self->obj, &p_iter);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_iter,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 7726 "gtksource.c"


static int _wrap_gtk_source_hover_context_get_view(NspGtkSourceHoverContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_hover_context_get_view(GTK_SOURCE_HOVER_CONTEXT(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gtksourcehovercontext_methods[] = {
  {"get_bounds",(nsp_method *) _wrap_gtk_source_hover_context_get_bounds},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_hover_context_get_buffer},
  {"get_iter",(nsp_method *) _wrap_gtk_source_hover_context_get_iter},
  {"get_view",(nsp_method *) _wrap_gtk_source_hover_context_get_view},
  { NULL, NULL}
};

static NspMethods *gtksourcehovercontext_get_methods(void) { return gtksourcehovercontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcehovercontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceHoverDisplay ----------- */


#define  NspGtkSourceHoverDisplay_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcehoverdisplay.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceHoverDisplay inherits from GtkWidget 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcehoverdisplay_id=0;
NspTypeGtkSourceHoverDisplay *nsp_type_gtksourcehoverdisplay=NULL;

/*
 * Type object for NspGtkSourceHoverDisplay 
 * all the instance of NspTypeGtkSourceHoverDisplay share the same id. 
 * nsp_type_gtksourcehoverdisplay: is an instance of NspTypeGtkSourceHoverDisplay 
 *    used for objects of NspGtkSourceHoverDisplay type (i.e built with new_gtksourcehoverdisplay) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceHoverDisplay *new_type_gtksourcehoverdisplay(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceHoverDisplay *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcehoverdisplay != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcehoverdisplay;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcehoverdisplay_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcehoverdisplay_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcehoverdisplay;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcehoverdisplay */ 

  top->s_type =  (s_type_func *) nsp_gtksourcehoverdisplay_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcehoverdisplay_type_short_string;
  /* top->create = (create_func*) int_gtksourcehoverdisplay_create;*/

  /* specific methods for gtksourcehoverdisplay */

  type->init = (init_func *) init_gtksourcehoverdisplay;

  /* 
   * NspGtkSourceHoverDisplay interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcehoverdisplay_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceHoverDisplay called nsp_type_gtksourcehoverdisplay
       */
      type->id =  nsp_type_gtksourcehoverdisplay_id = nsp_new_type_id();
      nsp_type_gtksourcehoverdisplay = type;
      if ( nsp_register_type(nsp_type_gtksourcehoverdisplay) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcehoverdisplay, GTK_SOURCE_TYPE_HOVER_DISPLAY);
      return ( mode == T_BASE ) ? type : new_type_gtksourcehoverdisplay(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcehoverdisplay_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceHoverDisplay instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcehoverdisplay(NspGtkSourceHoverDisplay *Obj,NspTypeGtkSourceHoverDisplay *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceHoverDisplay 
 */

NspGtkSourceHoverDisplay *new_gtksourcehoverdisplay() 
{
  NspGtkSourceHoverDisplay *loc;
  /* type must exists */
  nsp_type_gtksourcehoverdisplay = new_type_gtksourcehoverdisplay(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceHoverDisplay)))== NULLGTKSOURCEHOVERDISPLAY) return loc;
  /* initialize object */
  if ( init_gtksourcehoverdisplay(loc,nsp_type_gtksourcehoverdisplay) == FAIL) return NULLGTKSOURCEHOVERDISPLAY;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceHoverDisplay 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcehoverdisplay_type_name[]="GtkSourceHoverDisplay";
static char gtksourcehoverdisplay_short_type_name[]="GtkSourceHoverDisplay";

static char *nsp_gtksourcehoverdisplay_type_as_string(void)
{
  return(gtksourcehoverdisplay_type_name);
}

static char *nsp_gtksourcehoverdisplay_type_short_string(NspObject *v)
{
  return(gtksourcehoverdisplay_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceHoverDisplay objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceHoverDisplay   *nsp_gtksourcehoverdisplay_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcehoverdisplay_id)  == TRUE  ) return ((NspGtkSourceHoverDisplay *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcehoverdisplay));
  return NULL;
}

int IsGtkSourceHoverDisplayObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcehoverdisplay_id);
}

int IsGtkSourceHoverDisplay(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcehoverdisplay_id);
}

NspGtkSourceHoverDisplay  *GetGtkSourceHoverDisplayCopy(Stack stack, int i)
{
  if (  GetGtkSourceHoverDisplay(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceHoverDisplay  *GetGtkSourceHoverDisplay(Stack stack, int i)
{
  NspGtkSourceHoverDisplay *M;
  if (( M = nsp_gtksourcehoverdisplay_object(NthObj(i))) == NULLGTKSOURCEHOVERDISPLAY)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceHoverDisplay *gtksourcehoverdisplay_copy(NspGtkSourceHoverDisplay *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehoverdisplay);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcehoverdisplay);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceHoverDisplay
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_hover_display_append(NspGtkSourceHoverDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *child;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &child) == FAIL) return RET_BUG;
    gtk_source_hover_display_append(GTK_SOURCE_HOVER_DISPLAY(self->obj),GTK_WIDGET(child->obj));
  return 0;
}

static int _wrap_gtk_source_hover_display_insert_after(NspGtkSourceHoverDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *child, *sibling;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &child, &nsp_type_gtkwidget, &sibling) == FAIL) return RET_BUG;
    gtk_source_hover_display_insert_after(GTK_SOURCE_HOVER_DISPLAY(self->obj),GTK_WIDGET(child->obj),GTK_WIDGET(sibling->obj));
  return 0;
}

static int _wrap_gtk_source_hover_display_prepend(NspGtkSourceHoverDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *child;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &child) == FAIL) return RET_BUG;
    gtk_source_hover_display_prepend(GTK_SOURCE_HOVER_DISPLAY(self->obj),GTK_WIDGET(child->obj));
  return 0;
}

static int _wrap_gtk_source_hover_display_remove(NspGtkSourceHoverDisplay *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *child;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &child) == FAIL) return RET_BUG;
    gtk_source_hover_display_remove(GTK_SOURCE_HOVER_DISPLAY(self->obj),GTK_WIDGET(child->obj));
  return 0;
}

static NspMethods gtksourcehoverdisplay_methods[] = {
  {"append",(nsp_method *) _wrap_gtk_source_hover_display_append},
  {"insert_after",(nsp_method *) _wrap_gtk_source_hover_display_insert_after},
  {"prepend",(nsp_method *) _wrap_gtk_source_hover_display_prepend},
  {"remove",(nsp_method *) _wrap_gtk_source_hover_display_remove},
  { NULL, NULL}
};

static NspMethods *gtksourcehoverdisplay_get_methods(void) { return gtksourcehoverdisplay_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcehoverdisplay_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceLanguage ----------- */


#define  NspGtkSourceLanguage_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcelanguage.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceLanguage inherits from GObject 
 */

int nsp_type_gtksourcelanguage_id=0;
NspTypeGtkSourceLanguage *nsp_type_gtksourcelanguage=NULL;

/*
 * Type object for NspGtkSourceLanguage 
 * all the instance of NspTypeGtkSourceLanguage share the same id. 
 * nsp_type_gtksourcelanguage: is an instance of NspTypeGtkSourceLanguage 
 *    used for objects of NspGtkSourceLanguage type (i.e built with new_gtksourcelanguage) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceLanguage *new_type_gtksourcelanguage(type_mode mode)
{
  NspTypeGtkSourceLanguage *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcelanguage != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcelanguage;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcelanguage_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcelanguage_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcelanguage;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcelanguage */ 

  top->s_type =  (s_type_func *) nsp_gtksourcelanguage_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcelanguage_type_short_string;
  /* top->create = (create_func*) int_gtksourcelanguage_create;*/

  /* specific methods for gtksourcelanguage */

  type->init = (init_func *) init_gtksourcelanguage;

  /* 
   * NspGtkSourceLanguage interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcelanguage_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceLanguage called nsp_type_gtksourcelanguage
       */
      type->id =  nsp_type_gtksourcelanguage_id = nsp_new_type_id();
      nsp_type_gtksourcelanguage = type;
      if ( nsp_register_type(nsp_type_gtksourcelanguage) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcelanguage, GTK_SOURCE_TYPE_LANGUAGE);
      return ( mode == T_BASE ) ? type : new_type_gtksourcelanguage(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcelanguage_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceLanguage instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcelanguage(NspGtkSourceLanguage *Obj,NspTypeGtkSourceLanguage *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceLanguage 
 */

NspGtkSourceLanguage *new_gtksourcelanguage() 
{
  NspGtkSourceLanguage *loc;
  /* type must exists */
  nsp_type_gtksourcelanguage = new_type_gtksourcelanguage(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceLanguage)))== NULLGTKSOURCELANGUAGE) return loc;
  /* initialize object */
  if ( init_gtksourcelanguage(loc,nsp_type_gtksourcelanguage) == FAIL) return NULLGTKSOURCELANGUAGE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceLanguage 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcelanguage_type_name[]="GtkSourceLanguage";
static char gtksourcelanguage_short_type_name[]="GtkSourceLanguage";

static char *nsp_gtksourcelanguage_type_as_string(void)
{
  return(gtksourcelanguage_type_name);
}

static char *nsp_gtksourcelanguage_type_short_string(NspObject *v)
{
  return(gtksourcelanguage_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceLanguage objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceLanguage   *nsp_gtksourcelanguage_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcelanguage_id)  == TRUE  ) return ((NspGtkSourceLanguage *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcelanguage));
  return NULL;
}

int IsGtkSourceLanguageObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcelanguage_id);
}

int IsGtkSourceLanguage(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcelanguage_id);
}

NspGtkSourceLanguage  *GetGtkSourceLanguageCopy(Stack stack, int i)
{
  if (  GetGtkSourceLanguage(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceLanguage  *GetGtkSourceLanguage(Stack stack, int i)
{
  NspGtkSourceLanguage *M;
  if (( M = nsp_gtksourcelanguage_object(NthObj(i))) == NULLGTKSOURCELANGUAGE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceLanguage *gtksourcelanguage_copy(NspGtkSourceLanguage *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcelanguage);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcelanguage);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceLanguage
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_language_get_globs(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar **ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_globs(GTK_SOURCE_LANGUAGE(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_table(ret);
  g_strfreev(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_get_hidden(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_hidden(GTK_SOURCE_LANGUAGE(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_id(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_id(GTK_SOURCE_LANGUAGE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_metadata(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
    ret =gtk_source_language_get_metadata(GTK_SOURCE_LANGUAGE(self->obj),name);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_mime_types(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar **ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_mime_types(GTK_SOURCE_LANGUAGE(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_table(ret);
  g_strfreev(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_get_name(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_name(GTK_SOURCE_LANGUAGE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_section(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_section(GTK_SOURCE_LANGUAGE(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_style_fallback(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *style_id;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&style_id) == FAIL) return RET_BUG;
    ret =gtk_source_language_get_style_fallback(GTK_SOURCE_LANGUAGE(self->obj),style_id);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_language_get_style_ids(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar **ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_get_style_ids(GTK_SOURCE_LANGUAGE(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_table(ret);
  g_strfreev(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_get_style_name(NspGtkSourceLanguage *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *style_id;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&style_id) == FAIL) return RET_BUG;
    ret =gtk_source_language_get_style_name(GTK_SOURCE_LANGUAGE(self->obj),style_id);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourcelanguage_methods[] = {
  {"get_globs",(nsp_method *) _wrap_gtk_source_language_get_globs},
  {"get_hidden",(nsp_method *) _wrap_gtk_source_language_get_hidden},
  {"get_id",(nsp_method *) _wrap_gtk_source_language_get_id},
  {"get_metadata",(nsp_method *) _wrap_gtk_source_language_get_metadata},
  {"get_mime_types",(nsp_method *) _wrap_gtk_source_language_get_mime_types},
  {"get_name",(nsp_method *) _wrap_gtk_source_language_get_name},
  {"get_section",(nsp_method *) _wrap_gtk_source_language_get_section},
  {"get_style_fallback",(nsp_method *) _wrap_gtk_source_language_get_style_fallback},
  {"get_style_ids",(nsp_method *) _wrap_gtk_source_language_get_style_ids},
  {"get_style_name",(nsp_method *) _wrap_gtk_source_language_get_style_name},
  { NULL, NULL}
};

static NspMethods *gtksourcelanguage_get_methods(void) { return gtksourcelanguage_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcelanguage_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceLanguageManager ----------- */


#define  NspGtkSourceLanguageManager_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcelanguagemanager.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceLanguageManager inherits from GObject 
 */

int nsp_type_gtksourcelanguagemanager_id=0;
NspTypeGtkSourceLanguageManager *nsp_type_gtksourcelanguagemanager=NULL;

/*
 * Type object for NspGtkSourceLanguageManager 
 * all the instance of NspTypeGtkSourceLanguageManager share the same id. 
 * nsp_type_gtksourcelanguagemanager: is an instance of NspTypeGtkSourceLanguageManager 
 *    used for objects of NspGtkSourceLanguageManager type (i.e built with new_gtksourcelanguagemanager) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceLanguageManager *new_type_gtksourcelanguagemanager(type_mode mode)
{
  NspTypeGtkSourceLanguageManager *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcelanguagemanager != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcelanguagemanager;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcelanguagemanager_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcelanguagemanager_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcelanguagemanager;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcelanguagemanager */ 

  top->s_type =  (s_type_func *) nsp_gtksourcelanguagemanager_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcelanguagemanager_type_short_string;
  /* top->create = (create_func*) int_gtksourcelanguagemanager_create;*/

  /* specific methods for gtksourcelanguagemanager */

  type->init = (init_func *) init_gtksourcelanguagemanager;

  /* 
   * NspGtkSourceLanguageManager interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcelanguagemanager_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceLanguageManager called nsp_type_gtksourcelanguagemanager
       */
      type->id =  nsp_type_gtksourcelanguagemanager_id = nsp_new_type_id();
      nsp_type_gtksourcelanguagemanager = type;
      if ( nsp_register_type(nsp_type_gtksourcelanguagemanager) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcelanguagemanager, GTK_SOURCE_TYPE_LANGUAGE_MANAGER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcelanguagemanager(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcelanguagemanager_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceLanguageManager instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcelanguagemanager(NspGtkSourceLanguageManager *Obj,NspTypeGtkSourceLanguageManager *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceLanguageManager 
 */

NspGtkSourceLanguageManager *new_gtksourcelanguagemanager() 
{
  NspGtkSourceLanguageManager *loc;
  /* type must exists */
  nsp_type_gtksourcelanguagemanager = new_type_gtksourcelanguagemanager(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceLanguageManager)))== NULLGTKSOURCELANGUAGEMANAGER) return loc;
  /* initialize object */
  if ( init_gtksourcelanguagemanager(loc,nsp_type_gtksourcelanguagemanager) == FAIL) return NULLGTKSOURCELANGUAGEMANAGER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceLanguageManager 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcelanguagemanager_type_name[]="GtkSourceLanguageManager";
static char gtksourcelanguagemanager_short_type_name[]="GtkSourceLanguageManager";

static char *nsp_gtksourcelanguagemanager_type_as_string(void)
{
  return(gtksourcelanguagemanager_type_name);
}

static char *nsp_gtksourcelanguagemanager_type_short_string(NspObject *v)
{
  return(gtksourcelanguagemanager_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceLanguageManager objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceLanguageManager   *nsp_gtksourcelanguagemanager_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcelanguagemanager_id)  == TRUE  ) return ((NspGtkSourceLanguageManager *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcelanguagemanager));
  return NULL;
}

int IsGtkSourceLanguageManagerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcelanguagemanager_id);
}

int IsGtkSourceLanguageManager(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcelanguagemanager_id);
}

NspGtkSourceLanguageManager  *GetGtkSourceLanguageManagerCopy(Stack stack, int i)
{
  if (  GetGtkSourceLanguageManager(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceLanguageManager  *GetGtkSourceLanguageManager(Stack stack, int i)
{
  NspGtkSourceLanguageManager *M;
  if (( M = nsp_gtksourcelanguagemanager_object(NthObj(i))) == NULLGTKSOURCELANGUAGEMANAGER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceLanguageManager *gtksourcelanguagemanager_copy(NspGtkSourceLanguageManager *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcelanguagemanager);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcelanguagemanager);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceLanguageManager
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_language_manager_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_language_manager_new())== NULL) return RET_BUG;

  nsp_type_gtksourcelanguagemanager = new_type_gtksourcelanguagemanager(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguagemanager);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_manager_append_search_path(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *path;
  if ( GetArgs(stack,rhs,opt,T,&path) == FAIL) return RET_BUG;
    gtk_source_language_manager_append_search_path(GTK_SOURCE_LANGUAGE_MANAGER(self->obj),path);
  return 0;
}

static int _wrap_gtk_source_language_manager_get_language(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *id;
  GtkSourceLanguage *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&id) == FAIL) return RET_BUG;
    ret =gtk_source_language_manager_get_language(GTK_SOURCE_LANGUAGE_MANAGER(self->obj),id);
  nsp_type_gtksourcelanguage = new_type_gtksourcelanguage(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguage))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_manager_get_language_ids(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_manager_get_language_ids(GTK_SOURCE_LANGUAGE_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_manager_get_search_path(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_manager_get_search_path(GTK_SOURCE_LANGUAGE_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_manager_guess_language(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string, t_end};
  char *filename, *content_type;
  GtkSourceLanguage *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&filename, &content_type) == FAIL) return RET_BUG;
    ret =gtk_source_language_manager_guess_language(GTK_SOURCE_LANGUAGE_MANAGER(self->obj),filename,content_type);
  nsp_type_gtksourcelanguage = new_type_gtksourcelanguage(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguage))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_language_manager_prepend_search_path(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *path;
  if ( GetArgs(stack,rhs,opt,T,&path) == FAIL) return RET_BUG;
    gtk_source_language_manager_prepend_search_path(GTK_SOURCE_LANGUAGE_MANAGER(self->obj),path);
  return 0;
}

static int _wrap_gtk_source_language_manager_set_search_path(NspGtkSourceLanguageManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  const gchar **dirs = NULL;
  NspObject *nsp_dirs = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_dirs) == FAIL) return RET_BUG;
  if ( IsSMat(nsp_dirs))
    { dirs = (const gchar **) ((NspSMatrix *) nsp_dirs)->S;}
  else
    {
      Scierror("Error: dirs should be of type SMat\n");
      return RET_BUG;
    }
    gtk_source_language_manager_set_search_path(GTK_SOURCE_LANGUAGE_MANAGER(self->obj),dirs);
  return 0;
}

static NspMethods gtksourcelanguagemanager_methods[] = {
  {"append_search_path",(nsp_method *) _wrap_gtk_source_language_manager_append_search_path},
  {"get_language",(nsp_method *) _wrap_gtk_source_language_manager_get_language},
  {"get_language_ids",(nsp_method *) _wrap_gtk_source_language_manager_get_language_ids},
  {"get_search_path",(nsp_method *) _wrap_gtk_source_language_manager_get_search_path},
  {"guess_language",(nsp_method *) _wrap_gtk_source_language_manager_guess_language},
  {"prepend_search_path",(nsp_method *) _wrap_gtk_source_language_manager_prepend_search_path},
  {"set_search_path",(nsp_method *) _wrap_gtk_source_language_manager_set_search_path},
  { NULL, NULL}
};

static NspMethods *gtksourcelanguagemanager_get_methods(void) { return gtksourcelanguagemanager_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcelanguagemanager_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceMap ----------- */


#define  NspGtkSourceMap_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcemap.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceMap inherits from GtkSourceView 
 * and implements GtkAccessible GtkAccessibleText GtkBuildable GtkConstraintTarget GtkScrollable
 */

int nsp_type_gtksourcemap_id=0;
NspTypeGtkSourceMap *nsp_type_gtksourcemap=NULL;

/*
 * Type object for NspGtkSourceMap 
 * all the instance of NspTypeGtkSourceMap share the same id. 
 * nsp_type_gtksourcemap: is an instance of NspTypeGtkSourceMap 
 *    used for objects of NspGtkSourceMap type (i.e built with new_gtksourcemap) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceMap *new_type_gtksourcemap(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkAccessibleText *t_gtkaccessibletext;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkScrollable *t_gtkscrollable;
  NspTypeGtkSourceMap *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcemap != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcemap;
    }
  if (( type =  malloc(sizeof(NspTypeGtkSourceView))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtksourceview(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcemap_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcemap_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcemap;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcemap */ 

  top->s_type =  (s_type_func *) nsp_gtksourcemap_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcemap_type_short_string;
  /* top->create = (create_func*) int_gtksourcemap_create;*/

  /* specific methods for gtksourcemap */

  type->init = (init_func *) init_gtksourcemap;

  /* 
   * NspGtkSourceMap interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkaccessibletext = new_type_gtkaccessibletext(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkaccessibletext;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  t_gtkscrollable = new_type_gtkscrollable(T_DERIVED);
  type->interface->interface->interface->interface->interface = (NspTypeBase * ) t_gtkscrollable;
  if ( nsp_type_gtksourcemap_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceMap called nsp_type_gtksourcemap
       */
      type->id =  nsp_type_gtksourcemap_id = nsp_new_type_id();
      nsp_type_gtksourcemap = type;
      if ( nsp_register_type(nsp_type_gtksourcemap) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcemap, GTK_SOURCE_TYPE_MAP);
      return ( mode == T_BASE ) ? type : new_type_gtksourcemap(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcemap_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceMap instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcemap(NspGtkSourceMap *Obj,NspTypeGtkSourceMap *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceMap 
 */

NspGtkSourceMap *new_gtksourcemap() 
{
  NspGtkSourceMap *loc;
  /* type must exists */
  nsp_type_gtksourcemap = new_type_gtksourcemap(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceMap)))== NULLGTKSOURCEMAP) return loc;
  /* initialize object */
  if ( init_gtksourcemap(loc,nsp_type_gtksourcemap) == FAIL) return NULLGTKSOURCEMAP;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceMap 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcemap_type_name[]="GtkSourceMap";
static char gtksourcemap_short_type_name[]="GtkSourceMap";

static char *nsp_gtksourcemap_type_as_string(void)
{
  return(gtksourcemap_type_name);
}

static char *nsp_gtksourcemap_type_short_string(NspObject *v)
{
  return(gtksourcemap_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceMap objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceMap   *nsp_gtksourcemap_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcemap_id)  == TRUE  ) return ((NspGtkSourceMap *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcemap));
  return NULL;
}

int IsGtkSourceMapObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcemap_id);
}

int IsGtkSourceMap(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcemap_id);
}

NspGtkSourceMap  *GetGtkSourceMapCopy(Stack stack, int i)
{
  if (  GetGtkSourceMap(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceMap  *GetGtkSourceMap(Stack stack, int i)
{
  NspGtkSourceMap *M;
  if (( M = nsp_gtksourcemap_object(NthObj(i))) == NULLGTKSOURCEMAP)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceMap *gtksourcemap_copy(NspGtkSourceMap *self)
{
  /* return gtksourceview_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemap);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemap);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceMap
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_map_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_map_new())== NULL) return RET_BUG;

  nsp_type_gtksourcemap = new_type_gtksourcemap(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemap);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_map_get_view(NspGtkSourceMap *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceView *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_map_get_view(GTK_SOURCE_MAP(self->obj));
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_map_set_view(NspGtkSourceMap *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *view;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceview, &view) == FAIL) return RET_BUG;
    gtk_source_map_set_view(GTK_SOURCE_MAP(self->obj),GTK_SOURCE_VIEW(view->obj));
  return 0;
}

static NspMethods gtksourcemap_methods[] = {
  {"get_view",(nsp_method *) _wrap_gtk_source_map_get_view},
  {"set_view",(nsp_method *) _wrap_gtk_source_map_set_view},
  { NULL, NULL}
};

static NspMethods *gtksourcemap_get_methods(void) { return gtksourcemap_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcemap_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceMark ----------- */


#define  NspGtkSourceMark_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcemark.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceMark inherits from GtkTextMark 
 */

int nsp_type_gtksourcemark_id=0;
NspTypeGtkSourceMark *nsp_type_gtksourcemark=NULL;

/*
 * Type object for NspGtkSourceMark 
 * all the instance of NspTypeGtkSourceMark share the same id. 
 * nsp_type_gtksourcemark: is an instance of NspTypeGtkSourceMark 
 *    used for objects of NspGtkSourceMark type (i.e built with new_gtksourcemark) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceMark *new_type_gtksourcemark(type_mode mode)
{
  NspTypeGtkSourceMark *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcemark != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcemark;
    }
  if (( type =  malloc(sizeof(NspTypeGtkTextMark))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtktextmark(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcemark_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcemark_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcemark;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcemark */ 

  top->s_type =  (s_type_func *) nsp_gtksourcemark_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcemark_type_short_string;
  /* top->create = (create_func*) int_gtksourcemark_create;*/

  /* specific methods for gtksourcemark */

  type->init = (init_func *) init_gtksourcemark;

  /* 
   * NspGtkSourceMark interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcemark_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceMark called nsp_type_gtksourcemark
       */
      type->id =  nsp_type_gtksourcemark_id = nsp_new_type_id();
      nsp_type_gtksourcemark = type;
      if ( nsp_register_type(nsp_type_gtksourcemark) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcemark, GTK_SOURCE_TYPE_MARK);
      return ( mode == T_BASE ) ? type : new_type_gtksourcemark(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcemark_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceMark instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcemark(NspGtkSourceMark *Obj,NspTypeGtkSourceMark *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceMark 
 */

NspGtkSourceMark *new_gtksourcemark() 
{
  NspGtkSourceMark *loc;
  /* type must exists */
  nsp_type_gtksourcemark = new_type_gtksourcemark(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceMark)))== NULLGTKSOURCEMARK) return loc;
  /* initialize object */
  if ( init_gtksourcemark(loc,nsp_type_gtksourcemark) == FAIL) return NULLGTKSOURCEMARK;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceMark 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcemark_type_name[]="GtkSourceMark";
static char gtksourcemark_short_type_name[]="GtkSourceMark";

static char *nsp_gtksourcemark_type_as_string(void)
{
  return(gtksourcemark_type_name);
}

static char *nsp_gtksourcemark_type_short_string(NspObject *v)
{
  return(gtksourcemark_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceMark objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceMark   *nsp_gtksourcemark_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcemark_id)  == TRUE  ) return ((NspGtkSourceMark *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcemark));
  return NULL;
}

int IsGtkSourceMarkObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcemark_id);
}

int IsGtkSourceMark(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcemark_id);
}

NspGtkSourceMark  *GetGtkSourceMarkCopy(Stack stack, int i)
{
  if (  GetGtkSourceMark(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceMark  *GetGtkSourceMark(Stack stack, int i)
{
  NspGtkSourceMark *M;
  if (( M = nsp_gtksourcemark_object(NthObj(i))) == NULLGTKSOURCEMARK)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceMark *gtksourcemark_copy(NspGtkSourceMark *self)
{
  /* return gtktextmark_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemark);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemark);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceMark
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_mark_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,string, t_end};
  char *name, *category;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&name, &category) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_mark_new(name,category))== NULL) return RET_BUG;

  nsp_type_gtksourcemark = new_type_gtksourcemark(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemark);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_mark_get_category(NspGtkSourceMark *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_mark_get_category(GTK_SOURCE_MARK(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_mark_next(NspGtkSourceMark *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *category;
  GtkSourceMark *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&category) == FAIL) return RET_BUG;
    ret =gtk_source_mark_next(GTK_SOURCE_MARK(self->obj),category);
  nsp_type_gtksourcemark = new_type_gtksourcemark(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemark))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_mark_prev(NspGtkSourceMark *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *category;
  GtkSourceMark *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&category) == FAIL) return RET_BUG;
    ret =gtk_source_mark_prev(GTK_SOURCE_MARK(self->obj),category);
  nsp_type_gtksourcemark = new_type_gtksourcemark(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemark))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gtksourcemark_methods[] = {
  {"get_category",(nsp_method *) _wrap_gtk_source_mark_get_category},
  {"next",(nsp_method *) _wrap_gtk_source_mark_next},
  {"prev",(nsp_method *) _wrap_gtk_source_mark_prev},
  { NULL, NULL}
};

static NspMethods *gtksourcemark_get_methods(void) { return gtksourcemark_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcemark_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceMarkAttributes ----------- */


#define  NspGtkSourceMarkAttributes_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcemarkattributes.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceMarkAttributes inherits from GObject 
 */

int nsp_type_gtksourcemarkattributes_id=0;
NspTypeGtkSourceMarkAttributes *nsp_type_gtksourcemarkattributes=NULL;

/*
 * Type object for NspGtkSourceMarkAttributes 
 * all the instance of NspTypeGtkSourceMarkAttributes share the same id. 
 * nsp_type_gtksourcemarkattributes: is an instance of NspTypeGtkSourceMarkAttributes 
 *    used for objects of NspGtkSourceMarkAttributes type (i.e built with new_gtksourcemarkattributes) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceMarkAttributes *new_type_gtksourcemarkattributes(type_mode mode)
{
  NspTypeGtkSourceMarkAttributes *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcemarkattributes != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcemarkattributes;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcemarkattributes_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcemarkattributes_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcemarkattributes;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcemarkattributes */ 

  top->s_type =  (s_type_func *) nsp_gtksourcemarkattributes_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcemarkattributes_type_short_string;
  /* top->create = (create_func*) int_gtksourcemarkattributes_create;*/

  /* specific methods for gtksourcemarkattributes */

  type->init = (init_func *) init_gtksourcemarkattributes;

  /* 
   * NspGtkSourceMarkAttributes interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcemarkattributes_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceMarkAttributes called nsp_type_gtksourcemarkattributes
       */
      type->id =  nsp_type_gtksourcemarkattributes_id = nsp_new_type_id();
      nsp_type_gtksourcemarkattributes = type;
      if ( nsp_register_type(nsp_type_gtksourcemarkattributes) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcemarkattributes, GTK_SOURCE_TYPE_MARK_ATTRIBUTES);
      return ( mode == T_BASE ) ? type : new_type_gtksourcemarkattributes(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcemarkattributes_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceMarkAttributes instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcemarkattributes(NspGtkSourceMarkAttributes *Obj,NspTypeGtkSourceMarkAttributes *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceMarkAttributes 
 */

NspGtkSourceMarkAttributes *new_gtksourcemarkattributes() 
{
  NspGtkSourceMarkAttributes *loc;
  /* type must exists */
  nsp_type_gtksourcemarkattributes = new_type_gtksourcemarkattributes(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceMarkAttributes)))== NULLGTKSOURCEMARKATTRIBUTES) return loc;
  /* initialize object */
  if ( init_gtksourcemarkattributes(loc,nsp_type_gtksourcemarkattributes) == FAIL) return NULLGTKSOURCEMARKATTRIBUTES;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceMarkAttributes 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcemarkattributes_type_name[]="GtkSourceMarkAttributes";
static char gtksourcemarkattributes_short_type_name[]="GtkSourceMarkAttributes";

static char *nsp_gtksourcemarkattributes_type_as_string(void)
{
  return(gtksourcemarkattributes_type_name);
}

static char *nsp_gtksourcemarkattributes_type_short_string(NspObject *v)
{
  return(gtksourcemarkattributes_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceMarkAttributes objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceMarkAttributes   *nsp_gtksourcemarkattributes_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcemarkattributes_id)  == TRUE  ) return ((NspGtkSourceMarkAttributes *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcemarkattributes));
  return NULL;
}

int IsGtkSourceMarkAttributesObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcemarkattributes_id);
}

int IsGtkSourceMarkAttributes(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcemarkattributes_id);
}

NspGtkSourceMarkAttributes  *GetGtkSourceMarkAttributesCopy(Stack stack, int i)
{
  if (  GetGtkSourceMarkAttributes(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceMarkAttributes  *GetGtkSourceMarkAttributes(Stack stack, int i)
{
  NspGtkSourceMarkAttributes *M;
  if (( M = nsp_gtksourcemarkattributes_object(NthObj(i))) == NULLGTKSOURCEMARKATTRIBUTES)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceMarkAttributes *gtksourcemarkattributes_copy(NspGtkSourceMarkAttributes *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemarkattributes);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcemarkattributes);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceMarkAttributes
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_mark_attributes_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_mark_attributes_new())== NULL) return RET_BUG;

  nsp_type_gtksourcemarkattributes = new_type_gtksourcemarkattributes(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemarkattributes);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 322 "codegen-4.0/gtksource.override"
#line 323 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_mark_attributes_get_background(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GdkRGBA p_background;
  gboolean ret;
  CheckLhs(0,2);
  CheckRhs(0,0);
  ret = gtk_source_mark_attributes_get_background((GtkSourceMarkAttributes *) self->obj, &p_background);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gdkrgba = new_type_gdkrgba(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GDK_TYPE_RGBA,&p_background,TRUE,TRUE,(NspTypeBase *) nsp_type_gdkrgba)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  return Max(lhs,1);
}

#line 9384 "gtksource.c"


static int _wrap_gtk_source_mark_attributes_get_gicon(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  GIcon *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_mark_attributes_get_gicon(GTK_SOURCE_MARK_ATTRIBUTES(self->obj));
  nsp_type_gicon = new_type_gicon(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gicon))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_mark_attributes_get_icon_name(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_mark_attributes_get_icon_name(GTK_SOURCE_MARK_ATTRIBUTES(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_mark_attributes_get_tooltip_markup(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *mark;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcemark, &mark) == FAIL) return RET_BUG;
    ret =gtk_source_mark_attributes_get_tooltip_markup(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),GTK_SOURCE_MARK(mark->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_mark_attributes_get_tooltip_text(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *mark;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcemark, &mark) == FAIL) return RET_BUG;
    ret =gtk_source_mark_attributes_get_tooltip_text(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),GTK_SOURCE_MARK(mark->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_mark_attributes_render_icon(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int, t_end};
  NspGObject *widget;
  int size;
  GdkPaintable *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkwidget, &widget, &size) == FAIL) return RET_BUG;
    ret =gtk_source_mark_attributes_render_icon(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),GTK_WIDGET(widget->obj),size);
  nsp_type_gdkpaintable = new_type_gdkpaintable(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gdkpaintable))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_mark_attributes_set_background(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GdkRGBA *background = NULL;
  NspObject *nsp_background = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_background) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_background, GDK_TYPE_RGBA))
      background = nspg_boxed_get(nsp_background, GdkRGBA);
  else {
      Scierror( "Error: background should be a GdkRGBA\n");
      return RET_BUG;
  }
    gtk_source_mark_attributes_set_background(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),background);
  return 0;
}

static int _wrap_gtk_source_mark_attributes_set_gicon(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *gicon;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gicon, &gicon) == FAIL) return RET_BUG;
    gtk_source_mark_attributes_set_gicon(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),G_ICON(gicon->obj));
  return 0;
}

static int _wrap_gtk_source_mark_attributes_set_icon_name(NspGtkSourceMarkAttributes *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *icon_name;
  if ( GetArgs(stack,rhs,opt,T,&icon_name) == FAIL) return RET_BUG;
    gtk_source_mark_attributes_set_icon_name(GTK_SOURCE_MARK_ATTRIBUTES(self->obj),icon_name);
  return 0;
}

static NspMethods gtksourcemarkattributes_methods[] = {
  {"get_background",(nsp_method *) _wrap_gtk_source_mark_attributes_get_background},
  {"get_gicon",(nsp_method *) _wrap_gtk_source_mark_attributes_get_gicon},
  {"get_icon_name",(nsp_method *) _wrap_gtk_source_mark_attributes_get_icon_name},
  {"get_tooltip_markup",(nsp_method *) _wrap_gtk_source_mark_attributes_get_tooltip_markup},
  {"get_tooltip_text",(nsp_method *) _wrap_gtk_source_mark_attributes_get_tooltip_text},
  {"render_icon",(nsp_method *) _wrap_gtk_source_mark_attributes_render_icon},
  {"set_background",(nsp_method *) _wrap_gtk_source_mark_attributes_set_background},
  {"set_gicon",(nsp_method *) _wrap_gtk_source_mark_attributes_set_gicon},
  {"set_icon_name",(nsp_method *) _wrap_gtk_source_mark_attributes_set_icon_name},
  { NULL, NULL}
};

static NspMethods *gtksourcemarkattributes_get_methods(void) { return gtksourcemarkattributes_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcemarkattributes_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourcePrintCompositor ----------- */


#define  NspGtkSourcePrintCompositor_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceprintcompositor.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourcePrintCompositor inherits from GObject 
 */

int nsp_type_gtksourceprintcompositor_id=0;
NspTypeGtkSourcePrintCompositor *nsp_type_gtksourceprintcompositor=NULL;

/*
 * Type object for NspGtkSourcePrintCompositor 
 * all the instance of NspTypeGtkSourcePrintCompositor share the same id. 
 * nsp_type_gtksourceprintcompositor: is an instance of NspTypeGtkSourcePrintCompositor 
 *    used for objects of NspGtkSourcePrintCompositor type (i.e built with new_gtksourceprintcompositor) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourcePrintCompositor *new_type_gtksourceprintcompositor(type_mode mode)
{
  NspTypeGtkSourcePrintCompositor *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceprintcompositor != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceprintcompositor;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceprintcompositor_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceprintcompositor_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceprintcompositor;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceprintcompositor */ 

  top->s_type =  (s_type_func *) nsp_gtksourceprintcompositor_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceprintcompositor_type_short_string;
  /* top->create = (create_func*) int_gtksourceprintcompositor_create;*/

  /* specific methods for gtksourceprintcompositor */

  type->init = (init_func *) init_gtksourceprintcompositor;

  /* 
   * NspGtkSourcePrintCompositor interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceprintcompositor_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourcePrintCompositor called nsp_type_gtksourceprintcompositor
       */
      type->id =  nsp_type_gtksourceprintcompositor_id = nsp_new_type_id();
      nsp_type_gtksourceprintcompositor = type;
      if ( nsp_register_type(nsp_type_gtksourceprintcompositor) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceprintcompositor, GTK_SOURCE_TYPE_PRINT_COMPOSITOR);
      return ( mode == T_BASE ) ? type : new_type_gtksourceprintcompositor(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceprintcompositor_id;
      return type;
    }
}

/*
 * initialize NspGtkSourcePrintCompositor instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceprintcompositor(NspGtkSourcePrintCompositor *Obj,NspTypeGtkSourcePrintCompositor *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourcePrintCompositor 
 */

NspGtkSourcePrintCompositor *new_gtksourceprintcompositor() 
{
  NspGtkSourcePrintCompositor *loc;
  /* type must exists */
  nsp_type_gtksourceprintcompositor = new_type_gtksourceprintcompositor(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourcePrintCompositor)))== NULLGTKSOURCEPRINTCOMPOSITOR) return loc;
  /* initialize object */
  if ( init_gtksourceprintcompositor(loc,nsp_type_gtksourceprintcompositor) == FAIL) return NULLGTKSOURCEPRINTCOMPOSITOR;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourcePrintCompositor 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceprintcompositor_type_name[]="GtkSourcePrintCompositor";
static char gtksourceprintcompositor_short_type_name[]="GtkSourcePrintCompositor";

static char *nsp_gtksourceprintcompositor_type_as_string(void)
{
  return(gtksourceprintcompositor_type_name);
}

static char *nsp_gtksourceprintcompositor_type_short_string(NspObject *v)
{
  return(gtksourceprintcompositor_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourcePrintCompositor objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourcePrintCompositor   *nsp_gtksourceprintcompositor_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceprintcompositor_id)  == TRUE  ) return ((NspGtkSourcePrintCompositor *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceprintcompositor));
  return NULL;
}

int IsGtkSourcePrintCompositorObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceprintcompositor_id);
}

int IsGtkSourcePrintCompositor(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceprintcompositor_id);
}

NspGtkSourcePrintCompositor  *GetGtkSourcePrintCompositorCopy(Stack stack, int i)
{
  if (  GetGtkSourcePrintCompositor(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourcePrintCompositor  *GetGtkSourcePrintCompositor(Stack stack, int i)
{
  NspGtkSourcePrintCompositor *M;
  if (( M = nsp_gtksourceprintcompositor_object(NthObj(i))) == NULLGTKSOURCEPRINTCOMPOSITOR)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourcePrintCompositor *gtksourceprintcompositor_copy(NspGtkSourcePrintCompositor *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceprintcompositor);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceprintcompositor);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourcePrintCompositor
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_print_compositor_new_from_view (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *view;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceview, &view) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_print_compositor_new_from_view(GTK_SOURCE_VIEW(view->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourceprintcompositor = new_type_gtksourceprintcompositor(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceprintcompositor);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_print_compositor_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *buffer;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_print_compositor_new(GTK_SOURCE_BUFFER(buffer->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourceprintcompositor = new_type_gtksourceprintcompositor(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceprintcompositor);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_draw_page(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,s_int, t_end};
  NspGObject *context;
  int page_nr;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkprintcontext, &context, &page_nr) == FAIL) return RET_BUG;
    gtk_source_print_compositor_draw_page(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),GTK_PRINT_CONTEXT(context->obj),page_nr);
  return 0;
}

static int _wrap_gtk_source_print_compositor_get_body_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_body_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_bottom_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    ret =gtk_source_print_compositor_get_bottom_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),unit);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_buffer(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_buffer(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_footer_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_footer_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_header_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_header_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_highlight_syntax(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_highlight_syntax(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_left_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    ret =gtk_source_print_compositor_get_left_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),unit);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_line_numbers_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_line_numbers_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_n_pages(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_n_pages(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_pagination_progress(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  double ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_pagination_progress(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_print_footer(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_print_footer(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_print_header(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_print_header(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_print_line_numbers(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_print_line_numbers(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_right_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    ret =gtk_source_print_compositor_get_right_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),unit);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_tab_width(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_tab_width(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_top_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  double ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    ret =gtk_source_print_compositor_get_top_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),unit);
  if ( nsp_move_double(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_get_wrap_mode(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_print_compositor_get_wrap_mode(GTK_SOURCE_PRINT_COMPOSITOR(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_ignore_tag(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *tag;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktexttag, &tag) == FAIL) return RET_BUG;
    gtk_source_print_compositor_ignore_tag(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),GTK_TEXT_TAG(tag->obj));
  return 0;
}

static int _wrap_gtk_source_print_compositor_paginate(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *context;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtkprintcontext, &context) == FAIL) return RET_BUG;
    ret =gtk_source_print_compositor_paginate(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),GTK_PRINT_CONTEXT(context->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_print_compositor_set_body_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *font_name;
  if ( GetArgs(stack,rhs,opt,T,&font_name) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_body_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),font_name);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_bottom_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double margin;
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  if ( GetArgs(stack,rhs,opt,T,&margin, &nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    gtk_source_print_compositor_set_bottom_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),margin,unit);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_footer_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *font_name;
  if ( GetArgs(stack,rhs,opt,T,&font_name) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_footer_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),font_name);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_footer_format(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool,string,string,string, t_end};
  int separator;
  char *left, *center, *right;
  if ( GetArgs(stack,rhs,opt,T,&separator, &left, &center, &right) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_footer_format(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),separator,left,center,right);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_header_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *font_name;
  if ( GetArgs(stack,rhs,opt,T,&font_name) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_header_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),font_name);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_header_format(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool,string,string,string, t_end};
  int separator;
  char *left, *center, *right;
  if ( GetArgs(stack,rhs,opt,T,&separator, &left, &center, &right) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_header_format(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),separator,left,center,right);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_highlight_syntax(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int highlight;
  if ( GetArgs(stack,rhs,opt,T,&highlight) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_highlight_syntax(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),highlight);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_left_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double margin;
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  if ( GetArgs(stack,rhs,opt,T,&margin, &nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    gtk_source_print_compositor_set_left_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),margin,unit);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_line_numbers_font_name(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *font_name;
  if ( GetArgs(stack,rhs,opt,T,&font_name) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_line_numbers_font_name(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),font_name);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_print_footer(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int print;
  if ( GetArgs(stack,rhs,opt,T,&print) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_print_footer(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),print);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_print_header(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int print;
  if ( GetArgs(stack,rhs,opt,T,&print) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_print_header(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),print);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_print_line_numbers(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int interval;
  if ( GetArgs(stack,rhs,opt,T,&interval) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_print_line_numbers(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),interval);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_right_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double margin;
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  if ( GetArgs(stack,rhs,opt,T,&margin, &nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    gtk_source_print_compositor_set_right_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),margin,unit);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_tab_width(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gtk_source_print_compositor_set_tab_width(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),width);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_top_margin(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_double,obj, t_end};
  double margin;
  GtkUnit unit;
  NspObject *nsp_unit = NULL;
  if ( GetArgs(stack,rhs,opt,T,&margin, &nsp_unit) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_UNIT, nsp_unit, &unit)== FAIL)
      return RET_BUG;
    gtk_source_print_compositor_set_top_margin(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),margin,unit);
  return 0;
}

static int _wrap_gtk_source_print_compositor_set_wrap_mode(NspGtkSourcePrintCompositor *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkWrapMode wrap_mode;
  NspObject *nsp_wrap_mode = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_wrap_mode) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_WRAP_MODE, nsp_wrap_mode, &wrap_mode)== FAIL)
      return RET_BUG;
    gtk_source_print_compositor_set_wrap_mode(GTK_SOURCE_PRINT_COMPOSITOR(self->obj),wrap_mode);
  return 0;
}

static NspMethods gtksourceprintcompositor_methods[] = {
  {"draw_page",(nsp_method *) _wrap_gtk_source_print_compositor_draw_page},
  {"get_body_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_get_body_font_name},
  {"get_bottom_margin",(nsp_method *) _wrap_gtk_source_print_compositor_get_bottom_margin},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_print_compositor_get_buffer},
  {"get_footer_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_get_footer_font_name},
  {"get_header_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_get_header_font_name},
  {"get_highlight_syntax",(nsp_method *) _wrap_gtk_source_print_compositor_get_highlight_syntax},
  {"get_left_margin",(nsp_method *) _wrap_gtk_source_print_compositor_get_left_margin},
  {"get_line_numbers_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_get_line_numbers_font_name},
  {"get_n_pages",(nsp_method *) _wrap_gtk_source_print_compositor_get_n_pages},
  {"get_pagination_progress",(nsp_method *) _wrap_gtk_source_print_compositor_get_pagination_progress},
  {"get_print_footer",(nsp_method *) _wrap_gtk_source_print_compositor_get_print_footer},
  {"get_print_header",(nsp_method *) _wrap_gtk_source_print_compositor_get_print_header},
  {"get_print_line_numbers",(nsp_method *) _wrap_gtk_source_print_compositor_get_print_line_numbers},
  {"get_right_margin",(nsp_method *) _wrap_gtk_source_print_compositor_get_right_margin},
  {"get_tab_width",(nsp_method *) _wrap_gtk_source_print_compositor_get_tab_width},
  {"get_top_margin",(nsp_method *) _wrap_gtk_source_print_compositor_get_top_margin},
  {"get_wrap_mode",(nsp_method *) _wrap_gtk_source_print_compositor_get_wrap_mode},
  {"ignore_tag",(nsp_method *) _wrap_gtk_source_print_compositor_ignore_tag},
  {"paginate",(nsp_method *) _wrap_gtk_source_print_compositor_paginate},
  {"set_body_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_set_body_font_name},
  {"set_bottom_margin",(nsp_method *) _wrap_gtk_source_print_compositor_set_bottom_margin},
  {"set_footer_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_set_footer_font_name},
  {"set_footer_format",(nsp_method *) _wrap_gtk_source_print_compositor_set_footer_format},
  {"set_header_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_set_header_font_name},
  {"set_header_format",(nsp_method *) _wrap_gtk_source_print_compositor_set_header_format},
  {"set_highlight_syntax",(nsp_method *) _wrap_gtk_source_print_compositor_set_highlight_syntax},
  {"set_left_margin",(nsp_method *) _wrap_gtk_source_print_compositor_set_left_margin},
  {"set_line_numbers_font_name",(nsp_method *) _wrap_gtk_source_print_compositor_set_line_numbers_font_name},
  {"set_print_footer",(nsp_method *) _wrap_gtk_source_print_compositor_set_print_footer},
  {"set_print_header",(nsp_method *) _wrap_gtk_source_print_compositor_set_print_header},
  {"set_print_line_numbers",(nsp_method *) _wrap_gtk_source_print_compositor_set_print_line_numbers},
  {"set_right_margin",(nsp_method *) _wrap_gtk_source_print_compositor_set_right_margin},
  {"set_tab_width",(nsp_method *) _wrap_gtk_source_print_compositor_set_tab_width},
  {"set_top_margin",(nsp_method *) _wrap_gtk_source_print_compositor_set_top_margin},
  {"set_wrap_mode",(nsp_method *) _wrap_gtk_source_print_compositor_set_wrap_mode},
  { NULL, NULL}
};

static NspMethods *gtksourceprintcompositor_get_methods(void) { return gtksourceprintcompositor_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceprintcompositor_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceRegion ----------- */


#define  NspGtkSourceRegion_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceregion.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceRegion inherits from GObject 
 */

int nsp_type_gtksourceregion_id=0;
NspTypeGtkSourceRegion *nsp_type_gtksourceregion=NULL;

/*
 * Type object for NspGtkSourceRegion 
 * all the instance of NspTypeGtkSourceRegion share the same id. 
 * nsp_type_gtksourceregion: is an instance of NspTypeGtkSourceRegion 
 *    used for objects of NspGtkSourceRegion type (i.e built with new_gtksourceregion) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceRegion *new_type_gtksourceregion(type_mode mode)
{
  NspTypeGtkSourceRegion *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceregion != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceregion;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceregion_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceregion_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceregion;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceregion */ 

  top->s_type =  (s_type_func *) nsp_gtksourceregion_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceregion_type_short_string;
  /* top->create = (create_func*) int_gtksourceregion_create;*/

  /* specific methods for gtksourceregion */

  type->init = (init_func *) init_gtksourceregion;

  /* 
   * NspGtkSourceRegion interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourceregion_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceRegion called nsp_type_gtksourceregion
       */
      type->id =  nsp_type_gtksourceregion_id = nsp_new_type_id();
      nsp_type_gtksourceregion = type;
      if ( nsp_register_type(nsp_type_gtksourceregion) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceregion, GTK_SOURCE_TYPE_REGION);
      return ( mode == T_BASE ) ? type : new_type_gtksourceregion(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceregion_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceRegion instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceregion(NspGtkSourceRegion *Obj,NspTypeGtkSourceRegion *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceRegion 
 */

NspGtkSourceRegion *new_gtksourceregion() 
{
  NspGtkSourceRegion *loc;
  /* type must exists */
  nsp_type_gtksourceregion = new_type_gtksourceregion(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceRegion)))== NULLGTKSOURCEREGION) return loc;
  /* initialize object */
  if ( init_gtksourceregion(loc,nsp_type_gtksourceregion) == FAIL) return NULLGTKSOURCEREGION;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceRegion 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceregion_type_name[]="GtkSourceRegion";
static char gtksourceregion_short_type_name[]="GtkSourceRegion";

static char *nsp_gtksourceregion_type_as_string(void)
{
  return(gtksourceregion_type_name);
}

static char *nsp_gtksourceregion_type_short_string(NspObject *v)
{
  return(gtksourceregion_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceRegion objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceRegion   *nsp_gtksourceregion_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceregion_id)  == TRUE  ) return ((NspGtkSourceRegion *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceregion));
  return NULL;
}

int IsGtkSourceRegionObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceregion_id);
}

int IsGtkSourceRegion(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceregion_id);
}

NspGtkSourceRegion  *GetGtkSourceRegionCopy(Stack stack, int i)
{
  if (  GetGtkSourceRegion(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceRegion  *GetGtkSourceRegion(Stack stack, int i)
{
  NspGtkSourceRegion *M;
  if (( M = nsp_gtksourceregion_object(NthObj(i))) == NULLGTKSOURCEREGION)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceRegion *gtksourceregion_copy(NspGtkSourceRegion *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceregion);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceregion);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceRegion
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_region_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *buffer;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextbuffer, &buffer) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_region_new(GTK_TEXT_BUFFER(buffer->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourceregion = new_type_gtksourceregion(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceregion);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_region_add_region(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *region_to_add;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceregion, &region_to_add) == FAIL) return RET_BUG;
    gtk_source_region_add_region(GTK_SOURCE_REGION(self->obj),GTK_SOURCE_REGION(region_to_add->obj));
  return 0;
}

static int _wrap_gtk_source_region_add_subregion(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *_start = NULL, *_end = NULL;
  NspObject *nsp__start = NULL, *nsp__end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp__start, &nsp__end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp__start, GTK_TYPE_TEXT_ITER))
      _start = nspg_boxed_get(nsp__start, GtkTextIter);
  else {
      Scierror( "Error: _start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp__end, GTK_TYPE_TEXT_ITER))
      _end = nspg_boxed_get(nsp__end, GtkTextIter);
  else {
      Scierror( "Error: _end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_region_add_subregion(GTK_SOURCE_REGION(self->obj),_start,_end);
  return 0;
}

#line 345 "codegen-4.0/gtksource.override"
#line 346 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_region_get_bounds(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  NspObject *nsp_o = NULL;
  GtkTextIter p_start;
  GtkTextIter p_end;
  gboolean ret;
  CheckLhs(0,3);
  CheckRhs(0,0);
  ret = gtk_source_region_get_bounds((GtkSourceRegion *) self->obj, &p_start, &p_end);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_start,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  return Max(lhs,1);
}

#line 10415 "gtksource.c"


static int _wrap_gtk_source_region_get_buffer(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkTextBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_region_get_buffer(GTK_SOURCE_REGION(self->obj));
  nsp_type_gtktextbuffer = new_type_gtktextbuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtktextbuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_region_intersect_region(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *region2;
  GtkSourceRegion *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceregion, &region2) == FAIL) return RET_BUG;
    ret =gtk_source_region_intersect_region(GTK_SOURCE_REGION(self->obj),GTK_SOURCE_REGION(region2->obj));
  nsp_type_gtksourceregion = new_type_gtksourceregion(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceregion))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_region_intersect_subregion(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *_start = NULL, *_end = NULL;
  NspObject *nsp__start = NULL, *nsp__end = NULL, *nsp_ret;
  GtkSourceRegion *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp__start, &nsp__end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp__start, GTK_TYPE_TEXT_ITER))
      _start = nspg_boxed_get(nsp__start, GtkTextIter);
  else {
      Scierror( "Error: _start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp__end, GTK_TYPE_TEXT_ITER))
      _end = nspg_boxed_get(nsp__end, GtkTextIter);
  else {
      Scierror( "Error: _end should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_region_intersect_subregion(GTK_SOURCE_REGION(self->obj),_start,_end);
  nsp_type_gtksourceregion = new_type_gtksourceregion(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceregion))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_region_is_empty(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_region_is_empty(GTK_SOURCE_REGION(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_region_subtract_region(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *region_to_subtract;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceregion, &region_to_subtract) == FAIL) return RET_BUG;
    gtk_source_region_subtract_region(GTK_SOURCE_REGION(self->obj),GTK_SOURCE_REGION(region_to_subtract->obj));
  return 0;
}

static int _wrap_gtk_source_region_subtract_subregion(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *_start = NULL, *_end = NULL;
  NspObject *nsp__start = NULL, *nsp__end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp__start, &nsp__end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp__start, GTK_TYPE_TEXT_ITER))
      _start = nspg_boxed_get(nsp__start, GtkTextIter);
  else {
      Scierror( "Error: _start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp__end, GTK_TYPE_TEXT_ITER))
      _end = nspg_boxed_get(nsp__end, GtkTextIter);
  else {
      Scierror( "Error: _end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_region_subtract_subregion(GTK_SOURCE_REGION(self->obj),_start,_end);
  return 0;
}

static int _wrap_gtk_source_region_to_string(NspGtkSourceRegion *self,Stack stack,int rhs,int opt,int lhs)
{
  gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_region_to_string(GTK_SOURCE_REGION(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static NspMethods gtksourceregion_methods[] = {
  {"add_region",(nsp_method *) _wrap_gtk_source_region_add_region},
  {"add_subregion",(nsp_method *) _wrap_gtk_source_region_add_subregion},
  {"get_bounds",(nsp_method *) _wrap_gtk_source_region_get_bounds},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_region_get_buffer},
  {"intersect_region",(nsp_method *) _wrap_gtk_source_region_intersect_region},
  {"intersect_subregion",(nsp_method *) _wrap_gtk_source_region_intersect_subregion},
  {"is_empty",(nsp_method *) _wrap_gtk_source_region_is_empty},
  {"subtract_region",(nsp_method *) _wrap_gtk_source_region_subtract_region},
  {"subtract_subregion",(nsp_method *) _wrap_gtk_source_region_subtract_subregion},
  {"to_string",(nsp_method *) _wrap_gtk_source_region_to_string},
  { NULL, NULL}
};

static NspMethods *gtksourceregion_get_methods(void) { return gtksourceregion_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceregion_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSearchContext ----------- */


#define  NspGtkSourceSearchContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesearchcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSearchContext inherits from GObject 
 */

int nsp_type_gtksourcesearchcontext_id=0;
NspTypeGtkSourceSearchContext *nsp_type_gtksourcesearchcontext=NULL;

/*
 * Type object for NspGtkSourceSearchContext 
 * all the instance of NspTypeGtkSourceSearchContext share the same id. 
 * nsp_type_gtksourcesearchcontext: is an instance of NspTypeGtkSourceSearchContext 
 *    used for objects of NspGtkSourceSearchContext type (i.e built with new_gtksourcesearchcontext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSearchContext *new_type_gtksourcesearchcontext(type_mode mode)
{
  NspTypeGtkSourceSearchContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesearchcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesearchcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesearchcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesearchcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesearchcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesearchcontext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesearchcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesearchcontext_type_short_string;
  /* top->create = (create_func*) int_gtksourcesearchcontext_create;*/

  /* specific methods for gtksourcesearchcontext */

  type->init = (init_func *) init_gtksourcesearchcontext;

  /* 
   * NspGtkSourceSearchContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesearchcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSearchContext called nsp_type_gtksourcesearchcontext
       */
      type->id =  nsp_type_gtksourcesearchcontext_id = nsp_new_type_id();
      nsp_type_gtksourcesearchcontext = type;
      if ( nsp_register_type(nsp_type_gtksourcesearchcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesearchcontext, GTK_SOURCE_TYPE_SEARCH_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesearchcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesearchcontext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSearchContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesearchcontext(NspGtkSourceSearchContext *Obj,NspTypeGtkSourceSearchContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSearchContext 
 */

NspGtkSourceSearchContext *new_gtksourcesearchcontext() 
{
  NspGtkSourceSearchContext *loc;
  /* type must exists */
  nsp_type_gtksourcesearchcontext = new_type_gtksourcesearchcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSearchContext)))== NULLGTKSOURCESEARCHCONTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcesearchcontext(loc,nsp_type_gtksourcesearchcontext) == FAIL) return NULLGTKSOURCESEARCHCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSearchContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesearchcontext_type_name[]="GtkSourceSearchContext";
static char gtksourcesearchcontext_short_type_name[]="GtkSourceSearchContext";

static char *nsp_gtksourcesearchcontext_type_as_string(void)
{
  return(gtksourcesearchcontext_type_name);
}

static char *nsp_gtksourcesearchcontext_type_short_string(NspObject *v)
{
  return(gtksourcesearchcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSearchContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSearchContext   *nsp_gtksourcesearchcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesearchcontext_id)  == TRUE  ) return ((NspGtkSourceSearchContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesearchcontext));
  return NULL;
}

int IsGtkSourceSearchContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesearchcontext_id);
}

int IsGtkSourceSearchContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesearchcontext_id);
}

NspGtkSourceSearchContext  *GetGtkSourceSearchContextCopy(Stack stack, int i)
{
  if (  GetGtkSourceSearchContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSearchContext  *GetGtkSourceSearchContext(Stack stack, int i)
{
  NspGtkSourceSearchContext *M;
  if (( M = nsp_gtksourcesearchcontext_object(NthObj(i))) == NULLGTKSOURCESEARCHCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSearchContext *gtksourcesearchcontext_copy(NspGtkSourceSearchContext *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesearchcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesearchcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSearchContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_search_context_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check,obj_check, t_end};
  NspGObject *buffer, *settings;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer, &nsp_type_gtksourcesearchsettings, &settings) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_search_context_new(GTK_SOURCE_BUFFER(buffer->obj),GTK_SOURCE_SEARCH_SETTINGS(settings->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcesearchcontext = new_type_gtksourcesearchcontext(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesearchcontext);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 375 "codegen-4.0/gtksource.override"
#line 376 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_search_context_backward(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_iter;
  GtkTextIter p_match_start;
  GtkTextIter p_match_end;
  gboolean p_has_wrapped_around = FALSE;
  gboolean ret;
  CheckLhs(0,4);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter) == FAIL) return RET_BUG;
  ret = gtk_source_search_context_backward((GtkSourceSearchContext *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), &p_match_start, &p_match_end, &p_has_wrapped_around);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_start,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_boolean(stack,4,p_has_wrapped_around) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 10787 "gtksource.c"


#line 412 "codegen-4.0/gtksource.override"
#line 413 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_search_context_backward_finish(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGObject *p_result;
  GtkTextIter p_match_start;
  GtkTextIter p_match_end;
  gboolean p_has_wrapped_around = FALSE;
  GError *error = NULL;
  gboolean ret;
  CheckLhs(0,4);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &p_result) == FAIL) return RET_BUG;
  ret = gtk_source_search_context_backward_finish((GtkSourceSearchContext *) self->obj, (GAsyncResult *) p_result->obj, &p_match_start, &p_match_end, &p_has_wrapped_around, &error);
  if ( error != NULL )
    {
      Scierror("%%s: %%s\n",NspFname(stack),error->message);
      g_error_free(error);
      return RET_BUG;
    }
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_start,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_boolean(stack,4,p_has_wrapped_around) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 10833 "gtksource.c"


#line 456 "codegen-4.0/gtksource.override"
#line 457 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_search_context_forward(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGBoxed *p_iter;
  GtkTextIter p_match_start;
  GtkTextIter p_match_end;
  gboolean p_has_wrapped_around = FALSE;
  gboolean ret;
  CheckLhs(0,4);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktextiter, &p_iter) == FAIL) return RET_BUG;
  ret = gtk_source_search_context_forward((GtkSourceSearchContext *) self->obj, NSP_GBOXED_GET(p_iter, GtkTextIter), &p_match_start, &p_match_end, &p_has_wrapped_around);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_start,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_boolean(stack,4,p_has_wrapped_around) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 10872 "gtksource.c"


#line 493 "codegen-4.0/gtksource.override"
#line 494 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_search_context_forward_finish(NspGObject *self,Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {obj_check, t_end};
  NspObject *nsp_o = NULL;
  NspGObject *p_result;
  GtkTextIter p_match_start;
  GtkTextIter p_match_end;
  gboolean p_has_wrapped_around = FALSE;
  GError *error = NULL;
  gboolean ret;
  CheckLhs(0,4);
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gasyncresult, &p_result) == FAIL) return RET_BUG;
  ret = gtk_source_search_context_forward_finish((GtkSourceSearchContext *) self->obj, (GAsyncResult *) p_result->obj, &p_match_start, &p_match_end, &p_has_wrapped_around, &error);
  if ( error != NULL )
    {
      Scierror("%%s: %%s\n",NspFname(stack),error->message);
      g_error_free(error);
      return RET_BUG;
    }
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_start,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,2,nsp_o);
    }
  if ( lhs >= 3 )
    {
    nsp_type_gtktextiter = new_type_gtktextiter(T_BASE);
    if ((nsp_o = (NspObject *) gboxed_create(NVOID,GTK_TYPE_TEXT_ITER,&p_match_end,TRUE,TRUE,(NspTypeBase *) nsp_type_gtktextiter)) == NULL) return RET_BUG;
    MoveObj(stack,3,nsp_o);
    }
  if ( lhs >= 4 )
    {
    if ( nsp_move_boolean(stack,4,p_has_wrapped_around) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 10918 "gtksource.c"


static int _wrap_gtk_source_search_context_get_buffer(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceBuffer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_buffer(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  nsp_type_gtksourcebuffer = new_type_gtksourcebuffer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcebuffer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_search_context_get_highlight(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_highlight(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_context_get_match_style(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceStyle *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_match_style(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  nsp_type_gtksourcestyle = new_type_gtksourcestyle(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyle))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_search_context_get_occurrence_position(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *match_start = NULL, *match_end = NULL;
  NspObject *nsp_match_start = NULL, *nsp_match_end = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_match_start, &nsp_match_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_match_start, GTK_TYPE_TEXT_ITER))
      match_start = nspg_boxed_get(nsp_match_start, GtkTextIter);
  else {
      Scierror( "Error: match_start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_match_end, GTK_TYPE_TEXT_ITER))
      match_end = nspg_boxed_get(nsp_match_end, GtkTextIter);
  else {
      Scierror( "Error: match_end should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_search_context_get_occurrence_position(GTK_SOURCE_SEARCH_CONTEXT(self->obj),match_start,match_end);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_context_get_occurrences_count(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_occurrences_count(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_context_get_regex_error(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GError *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_regex_error(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,G_TYPE_ERROR, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_gerror))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_search_context_get_settings(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSearchSettings *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_search_context_get_settings(GTK_SOURCE_SEARCH_CONTEXT(self->obj));
  nsp_type_gtksourcesearchsettings = new_type_gtksourcesearchsettings(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesearchsettings))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_search_context_replace(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj,string,s_int, t_end};
  GtkTextIter *match_start = NULL, *match_end = NULL;
  NspObject *nsp_match_start = NULL, *nsp_match_end = NULL;
  char *replace;
  int replace_length, ret;
  GError *error = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_match_start, &nsp_match_end, &replace, &replace_length) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_match_start, GTK_TYPE_TEXT_ITER))
      match_start = nspg_boxed_get(nsp_match_start, GtkTextIter);
  else {
      Scierror( "Error: match_start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_match_end, GTK_TYPE_TEXT_ITER))
      match_end = nspg_boxed_get(nsp_match_end, GtkTextIter);
  else {
      Scierror( "Error: match_end should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_search_context_replace(GTK_SOURCE_SEARCH_CONTEXT(self->obj),match_start,match_end,replace,replace_length,&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_context_replace_all(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  char *replace;
  int replace_length, ret;
  GError *error = NULL;
  if ( GetArgs(stack,rhs,opt,T,&replace, &replace_length) == FAIL) return RET_BUG;
    ret =gtk_source_search_context_replace_all(GTK_SOURCE_SEARCH_CONTEXT(self->obj),replace,replace_length,&error);
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_context_set_highlight(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int highlight;
  if ( GetArgs(stack,rhs,opt,T,&highlight) == FAIL) return RET_BUG;
    gtk_source_search_context_set_highlight(GTK_SOURCE_SEARCH_CONTEXT(self->obj),highlight);
  return 0;
}

static int _wrap_gtk_source_search_context_set_match_style(NspGtkSourceSearchContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *match_style;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcestyle, &match_style) == FAIL) return RET_BUG;
    gtk_source_search_context_set_match_style(GTK_SOURCE_SEARCH_CONTEXT(self->obj),GTK_SOURCE_STYLE(match_style->obj));
  return 0;
}

static NspMethods gtksourcesearchcontext_methods[] = {
  {"backward",(nsp_method *) _wrap_gtk_source_search_context_backward},
  {"backward_finish",(nsp_method *) _wrap_gtk_source_search_context_backward_finish},
  {"forward",(nsp_method *) _wrap_gtk_source_search_context_forward},
  {"forward_finish",(nsp_method *) _wrap_gtk_source_search_context_forward_finish},
  {"get_buffer",(nsp_method *) _wrap_gtk_source_search_context_get_buffer},
  {"get_highlight",(nsp_method *) _wrap_gtk_source_search_context_get_highlight},
  {"get_match_style",(nsp_method *) _wrap_gtk_source_search_context_get_match_style},
  {"get_occurrence_position",(nsp_method *) _wrap_gtk_source_search_context_get_occurrence_position},
  {"get_occurrences_count",(nsp_method *) _wrap_gtk_source_search_context_get_occurrences_count},
  {"get_regex_error",(nsp_method *) _wrap_gtk_source_search_context_get_regex_error},
  {"get_settings",(nsp_method *) _wrap_gtk_source_search_context_get_settings},
  {"replace",(nsp_method *) _wrap_gtk_source_search_context_replace},
  {"replace_all",(nsp_method *) _wrap_gtk_source_search_context_replace_all},
  {"set_highlight",(nsp_method *) _wrap_gtk_source_search_context_set_highlight},
  {"set_match_style",(nsp_method *) _wrap_gtk_source_search_context_set_match_style},
  { NULL, NULL}
};

static NspMethods *gtksourcesearchcontext_get_methods(void) { return gtksourcesearchcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesearchcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSearchSettings ----------- */


#define  NspGtkSourceSearchSettings_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesearchsettings.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSearchSettings inherits from GObject 
 */

int nsp_type_gtksourcesearchsettings_id=0;
NspTypeGtkSourceSearchSettings *nsp_type_gtksourcesearchsettings=NULL;

/*
 * Type object for NspGtkSourceSearchSettings 
 * all the instance of NspTypeGtkSourceSearchSettings share the same id. 
 * nsp_type_gtksourcesearchsettings: is an instance of NspTypeGtkSourceSearchSettings 
 *    used for objects of NspGtkSourceSearchSettings type (i.e built with new_gtksourcesearchsettings) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSearchSettings *new_type_gtksourcesearchsettings(type_mode mode)
{
  NspTypeGtkSourceSearchSettings *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesearchsettings != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesearchsettings;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesearchsettings_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesearchsettings_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesearchsettings;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesearchsettings */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesearchsettings_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesearchsettings_type_short_string;
  /* top->create = (create_func*) int_gtksourcesearchsettings_create;*/

  /* specific methods for gtksourcesearchsettings */

  type->init = (init_func *) init_gtksourcesearchsettings;

  /* 
   * NspGtkSourceSearchSettings interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesearchsettings_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSearchSettings called nsp_type_gtksourcesearchsettings
       */
      type->id =  nsp_type_gtksourcesearchsettings_id = nsp_new_type_id();
      nsp_type_gtksourcesearchsettings = type;
      if ( nsp_register_type(nsp_type_gtksourcesearchsettings) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesearchsettings, GTK_SOURCE_TYPE_SEARCH_SETTINGS);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesearchsettings(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesearchsettings_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSearchSettings instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesearchsettings(NspGtkSourceSearchSettings *Obj,NspTypeGtkSourceSearchSettings *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSearchSettings 
 */

NspGtkSourceSearchSettings *new_gtksourcesearchsettings() 
{
  NspGtkSourceSearchSettings *loc;
  /* type must exists */
  nsp_type_gtksourcesearchsettings = new_type_gtksourcesearchsettings(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSearchSettings)))== NULLGTKSOURCESEARCHSETTINGS) return loc;
  /* initialize object */
  if ( init_gtksourcesearchsettings(loc,nsp_type_gtksourcesearchsettings) == FAIL) return NULLGTKSOURCESEARCHSETTINGS;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSearchSettings 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesearchsettings_type_name[]="GtkSourceSearchSettings";
static char gtksourcesearchsettings_short_type_name[]="GtkSourceSearchSettings";

static char *nsp_gtksourcesearchsettings_type_as_string(void)
{
  return(gtksourcesearchsettings_type_name);
}

static char *nsp_gtksourcesearchsettings_type_short_string(NspObject *v)
{
  return(gtksourcesearchsettings_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSearchSettings objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSearchSettings   *nsp_gtksourcesearchsettings_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesearchsettings_id)  == TRUE  ) return ((NspGtkSourceSearchSettings *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesearchsettings));
  return NULL;
}

int IsGtkSourceSearchSettingsObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesearchsettings_id);
}

int IsGtkSourceSearchSettings(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesearchsettings_id);
}

NspGtkSourceSearchSettings  *GetGtkSourceSearchSettingsCopy(Stack stack, int i)
{
  if (  GetGtkSourceSearchSettings(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSearchSettings  *GetGtkSourceSearchSettings(Stack stack, int i)
{
  NspGtkSourceSearchSettings *M;
  if (( M = nsp_gtksourcesearchsettings_object(NthObj(i))) == NULLGTKSOURCESEARCHSETTINGS)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSearchSettings *gtksourcesearchsettings_copy(NspGtkSourceSearchSettings *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesearchsettings);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesearchsettings);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSearchSettings
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_search_settings_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_search_settings_new())== NULL) return RET_BUG;

  nsp_type_gtksourcesearchsettings = new_type_gtksourcesearchsettings(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesearchsettings);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_search_settings_get_at_word_boundaries(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_at_word_boundaries(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_get_case_sensitive(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_case_sensitive(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_get_regex_enabled(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_regex_enabled(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_get_search_text(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_search_text(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_get_visible_only(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_visible_only(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_get_wrap_around(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_search_settings_get_wrap_around(GTK_SOURCE_SEARCH_SETTINGS(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_search_settings_set_at_word_boundaries(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int at_word_boundaries;
  if ( GetArgs(stack,rhs,opt,T,&at_word_boundaries) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_at_word_boundaries(GTK_SOURCE_SEARCH_SETTINGS(self->obj),at_word_boundaries);
  return 0;
}

static int _wrap_gtk_source_search_settings_set_case_sensitive(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int case_sensitive;
  if ( GetArgs(stack,rhs,opt,T,&case_sensitive) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_case_sensitive(GTK_SOURCE_SEARCH_SETTINGS(self->obj),case_sensitive);
  return 0;
}

static int _wrap_gtk_source_search_settings_set_regex_enabled(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int regex_enabled;
  if ( GetArgs(stack,rhs,opt,T,&regex_enabled) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_regex_enabled(GTK_SOURCE_SEARCH_SETTINGS(self->obj),regex_enabled);
  return 0;
}

static int _wrap_gtk_source_search_settings_set_search_text(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *search_text;
  if ( GetArgs(stack,rhs,opt,T,&search_text) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_search_text(GTK_SOURCE_SEARCH_SETTINGS(self->obj),search_text);
  return 0;
}

static int _wrap_gtk_source_search_settings_set_visible_only(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int visible_only;
  if ( GetArgs(stack,rhs,opt,T,&visible_only) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_visible_only(GTK_SOURCE_SEARCH_SETTINGS(self->obj),visible_only);
  return 0;
}

static int _wrap_gtk_source_search_settings_set_wrap_around(NspGtkSourceSearchSettings *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int wrap_around;
  if ( GetArgs(stack,rhs,opt,T,&wrap_around) == FAIL) return RET_BUG;
    gtk_source_search_settings_set_wrap_around(GTK_SOURCE_SEARCH_SETTINGS(self->obj),wrap_around);
  return 0;
}

static NspMethods gtksourcesearchsettings_methods[] = {
  {"get_at_word_boundaries",(nsp_method *) _wrap_gtk_source_search_settings_get_at_word_boundaries},
  {"get_case_sensitive",(nsp_method *) _wrap_gtk_source_search_settings_get_case_sensitive},
  {"get_regex_enabled",(nsp_method *) _wrap_gtk_source_search_settings_get_regex_enabled},
  {"get_search_text",(nsp_method *) _wrap_gtk_source_search_settings_get_search_text},
  {"get_visible_only",(nsp_method *) _wrap_gtk_source_search_settings_get_visible_only},
  {"get_wrap_around",(nsp_method *) _wrap_gtk_source_search_settings_get_wrap_around},
  {"set_at_word_boundaries",(nsp_method *) _wrap_gtk_source_search_settings_set_at_word_boundaries},
  {"set_case_sensitive",(nsp_method *) _wrap_gtk_source_search_settings_set_case_sensitive},
  {"set_regex_enabled",(nsp_method *) _wrap_gtk_source_search_settings_set_regex_enabled},
  {"set_search_text",(nsp_method *) _wrap_gtk_source_search_settings_set_search_text},
  {"set_visible_only",(nsp_method *) _wrap_gtk_source_search_settings_set_visible_only},
  {"set_wrap_around",(nsp_method *) _wrap_gtk_source_search_settings_set_wrap_around},
  { NULL, NULL}
};

static NspMethods *gtksourcesearchsettings_get_methods(void) { return gtksourcesearchsettings_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesearchsettings_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSnippet ----------- */


#define  NspGtkSourceSnippet_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesnippet.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSnippet inherits from GObject 
 */

int nsp_type_gtksourcesnippet_id=0;
NspTypeGtkSourceSnippet *nsp_type_gtksourcesnippet=NULL;

/*
 * Type object for NspGtkSourceSnippet 
 * all the instance of NspTypeGtkSourceSnippet share the same id. 
 * nsp_type_gtksourcesnippet: is an instance of NspTypeGtkSourceSnippet 
 *    used for objects of NspGtkSourceSnippet type (i.e built with new_gtksourcesnippet) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSnippet *new_type_gtksourcesnippet(type_mode mode)
{
  NspTypeGtkSourceSnippet *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesnippet != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesnippet;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesnippet_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesnippet_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesnippet;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesnippet */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesnippet_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesnippet_type_short_string;
  /* top->create = (create_func*) int_gtksourcesnippet_create;*/

  /* specific methods for gtksourcesnippet */

  type->init = (init_func *) init_gtksourcesnippet;

  /* 
   * NspGtkSourceSnippet interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesnippet_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSnippet called nsp_type_gtksourcesnippet
       */
      type->id =  nsp_type_gtksourcesnippet_id = nsp_new_type_id();
      nsp_type_gtksourcesnippet = type;
      if ( nsp_register_type(nsp_type_gtksourcesnippet) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesnippet, GTK_SOURCE_TYPE_SNIPPET);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesnippet(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesnippet_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSnippet instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesnippet(NspGtkSourceSnippet *Obj,NspTypeGtkSourceSnippet *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSnippet 
 */

NspGtkSourceSnippet *new_gtksourcesnippet() 
{
  NspGtkSourceSnippet *loc;
  /* type must exists */
  nsp_type_gtksourcesnippet = new_type_gtksourcesnippet(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSnippet)))== NULLGTKSOURCESNIPPET) return loc;
  /* initialize object */
  if ( init_gtksourcesnippet(loc,nsp_type_gtksourcesnippet) == FAIL) return NULLGTKSOURCESNIPPET;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSnippet 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesnippet_type_name[]="GtkSourceSnippet";
static char gtksourcesnippet_short_type_name[]="GtkSourceSnippet";

static char *nsp_gtksourcesnippet_type_as_string(void)
{
  return(gtksourcesnippet_type_name);
}

static char *nsp_gtksourcesnippet_type_short_string(NspObject *v)
{
  return(gtksourcesnippet_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSnippet objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSnippet   *nsp_gtksourcesnippet_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesnippet_id)  == TRUE  ) return ((NspGtkSourceSnippet *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesnippet));
  return NULL;
}

int IsGtkSourceSnippetObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesnippet_id);
}

int IsGtkSourceSnippet(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesnippet_id);
}

NspGtkSourceSnippet  *GetGtkSourceSnippetCopy(Stack stack, int i)
{
  if (  GetGtkSourceSnippet(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSnippet  *GetGtkSourceSnippet(Stack stack, int i)
{
  NspGtkSourceSnippet *M;
  if (( M = nsp_gtksourcesnippet_object(NthObj(i))) == NULLGTKSOURCESNIPPET)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSnippet *gtksourcesnippet_copy(NspGtkSourceSnippet *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippet);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippet);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSnippet
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_snippet_new_parsed (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *text;
  GError *error = NULL;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_snippet_new_parsed(text,&error))== NULL) return RET_BUG;
  if ( error != NULL ) {
    Scierror("%s: gtk error\n%s\n",NspFname(stack),error->message);
    return RET_BUG;
  }

  nsp_type_gtksourcesnippet = new_type_gtksourcesnippet(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippet);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_snippet_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string,string, t_end};
  char *trigger, *language_id;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&trigger, &language_id) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_snippet_new(trigger,language_id))== NULL) return RET_BUG;

  nsp_type_gtksourcesnippet = new_type_gtksourcesnippet(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippet);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_add_chunk(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *chunk;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcesnippetchunk, &chunk) == FAIL) return RET_BUG;
    gtk_source_snippet_add_chunk(GTK_SOURCE_SNIPPET(self->obj),GTK_SOURCE_SNIPPET_CHUNK(chunk->obj));
  return 0;
}

static int _wrap_gtk_source_snippet_copy(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSnippet *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_copy(GTK_SOURCE_SNIPPET(self->obj));
  nsp_type_gtksourcesnippet = new_type_gtksourcesnippet(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippet))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_get_context(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSnippetContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_context(GTK_SOURCE_SNIPPET(self->obj));
  nsp_type_gtksourcesnippetcontext = new_type_gtksourcesnippetcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetcontext))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_get_description(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_description(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_get_focus_position(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_focus_position(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_get_language_id(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_language_id(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_get_n_chunks(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_n_chunks(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_get_name(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_name(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_get_nth_chunk(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int nth;
  GtkSourceSnippetChunk *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nth) == FAIL) return RET_BUG;
    ret =gtk_source_snippet_get_nth_chunk(GTK_SOURCE_SNIPPET(self->obj),nth);
  nsp_type_gtksourcesnippetchunk = new_type_gtksourcesnippetchunk(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetchunk))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_get_trigger(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_get_trigger(GTK_SOURCE_SNIPPET(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_set_description(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *description;
  if ( GetArgs(stack,rhs,opt,T,&description) == FAIL) return RET_BUG;
    gtk_source_snippet_set_description(GTK_SOURCE_SNIPPET(self->obj),description);
  return 0;
}

static int _wrap_gtk_source_snippet_set_language_id(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *language_id;
  if ( GetArgs(stack,rhs,opt,T,&language_id) == FAIL) return RET_BUG;
    gtk_source_snippet_set_language_id(GTK_SOURCE_SNIPPET(self->obj),language_id);
  return 0;
}

static int _wrap_gtk_source_snippet_set_name(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
    gtk_source_snippet_set_name(GTK_SOURCE_SNIPPET(self->obj),name);
  return 0;
}

static int _wrap_gtk_source_snippet_set_trigger(NspGtkSourceSnippet *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *trigger;
  if ( GetArgs(stack,rhs,opt,T,&trigger) == FAIL) return RET_BUG;
    gtk_source_snippet_set_trigger(GTK_SOURCE_SNIPPET(self->obj),trigger);
  return 0;
}

static NspMethods gtksourcesnippet_methods[] = {
  {"add_chunk",(nsp_method *) _wrap_gtk_source_snippet_add_chunk},
  {"copy",(nsp_method *) _wrap_gtk_source_snippet_copy},
  {"get_context",(nsp_method *) _wrap_gtk_source_snippet_get_context},
  {"get_description",(nsp_method *) _wrap_gtk_source_snippet_get_description},
  {"get_focus_position",(nsp_method *) _wrap_gtk_source_snippet_get_focus_position},
  {"get_language_id",(nsp_method *) _wrap_gtk_source_snippet_get_language_id},
  {"get_n_chunks",(nsp_method *) _wrap_gtk_source_snippet_get_n_chunks},
  {"get_name",(nsp_method *) _wrap_gtk_source_snippet_get_name},
  {"get_nth_chunk",(nsp_method *) _wrap_gtk_source_snippet_get_nth_chunk},
  {"get_trigger",(nsp_method *) _wrap_gtk_source_snippet_get_trigger},
  {"set_description",(nsp_method *) _wrap_gtk_source_snippet_set_description},
  {"set_language_id",(nsp_method *) _wrap_gtk_source_snippet_set_language_id},
  {"set_name",(nsp_method *) _wrap_gtk_source_snippet_set_name},
  {"set_trigger",(nsp_method *) _wrap_gtk_source_snippet_set_trigger},
  { NULL, NULL}
};

static NspMethods *gtksourcesnippet_get_methods(void) { return gtksourcesnippet_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesnippet_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSnippetChunk ----------- */


#define  NspGtkSourceSnippetChunk_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesnippetchunk.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSnippetChunk inherits from GObject 
 */

int nsp_type_gtksourcesnippetchunk_id=0;
NspTypeGtkSourceSnippetChunk *nsp_type_gtksourcesnippetchunk=NULL;

/*
 * Type object for NspGtkSourceSnippetChunk 
 * all the instance of NspTypeGtkSourceSnippetChunk share the same id. 
 * nsp_type_gtksourcesnippetchunk: is an instance of NspTypeGtkSourceSnippetChunk 
 *    used for objects of NspGtkSourceSnippetChunk type (i.e built with new_gtksourcesnippetchunk) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSnippetChunk *new_type_gtksourcesnippetchunk(type_mode mode)
{
  NspTypeGtkSourceSnippetChunk *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesnippetchunk != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesnippetchunk;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesnippetchunk_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesnippetchunk_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesnippetchunk;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesnippetchunk */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesnippetchunk_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesnippetchunk_type_short_string;
  /* top->create = (create_func*) int_gtksourcesnippetchunk_create;*/

  /* specific methods for gtksourcesnippetchunk */

  type->init = (init_func *) init_gtksourcesnippetchunk;

  /* 
   * NspGtkSourceSnippetChunk interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesnippetchunk_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSnippetChunk called nsp_type_gtksourcesnippetchunk
       */
      type->id =  nsp_type_gtksourcesnippetchunk_id = nsp_new_type_id();
      nsp_type_gtksourcesnippetchunk = type;
      if ( nsp_register_type(nsp_type_gtksourcesnippetchunk) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesnippetchunk, GTK_SOURCE_TYPE_SNIPPET_CHUNK);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesnippetchunk(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesnippetchunk_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSnippetChunk instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesnippetchunk(NspGtkSourceSnippetChunk *Obj,NspTypeGtkSourceSnippetChunk *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSnippetChunk 
 */

NspGtkSourceSnippetChunk *new_gtksourcesnippetchunk() 
{
  NspGtkSourceSnippetChunk *loc;
  /* type must exists */
  nsp_type_gtksourcesnippetchunk = new_type_gtksourcesnippetchunk(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSnippetChunk)))== NULLGTKSOURCESNIPPETCHUNK) return loc;
  /* initialize object */
  if ( init_gtksourcesnippetchunk(loc,nsp_type_gtksourcesnippetchunk) == FAIL) return NULLGTKSOURCESNIPPETCHUNK;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSnippetChunk 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesnippetchunk_type_name[]="GtkSourceSnippetChunk";
static char gtksourcesnippetchunk_short_type_name[]="GtkSourceSnippetChunk";

static char *nsp_gtksourcesnippetchunk_type_as_string(void)
{
  return(gtksourcesnippetchunk_type_name);
}

static char *nsp_gtksourcesnippetchunk_type_short_string(NspObject *v)
{
  return(gtksourcesnippetchunk_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSnippetChunk objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSnippetChunk   *nsp_gtksourcesnippetchunk_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesnippetchunk_id)  == TRUE  ) return ((NspGtkSourceSnippetChunk *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesnippetchunk));
  return NULL;
}

int IsGtkSourceSnippetChunkObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesnippetchunk_id);
}

int IsGtkSourceSnippetChunk(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesnippetchunk_id);
}

NspGtkSourceSnippetChunk  *GetGtkSourceSnippetChunkCopy(Stack stack, int i)
{
  if (  GetGtkSourceSnippetChunk(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSnippetChunk  *GetGtkSourceSnippetChunk(Stack stack, int i)
{
  NspGtkSourceSnippetChunk *M;
  if (( M = nsp_gtksourcesnippetchunk_object(NthObj(i))) == NULLGTKSOURCESNIPPETCHUNK)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSnippetChunk *gtksourcesnippetchunk_copy(NspGtkSourceSnippetChunk *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetchunk);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetchunk);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSnippetChunk
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_snippet_chunk_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_snippet_chunk_new())== NULL) return RET_BUG;

  nsp_type_gtksourcesnippetchunk = new_type_gtksourcesnippetchunk(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetchunk);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_copy(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSnippetChunk *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_copy(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  nsp_type_gtksourcesnippetchunk = new_type_gtksourcesnippetchunk(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetchunk))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_context(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSnippetContext *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_context(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  nsp_type_gtksourcesnippetcontext = new_type_gtksourcesnippetcontext(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetcontext))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_focus_position(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_focus_position(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_spec(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_spec(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_text(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_text(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_text_set(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_text_set(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_get_tooltip_text(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_chunk_get_tooltip_text(GTK_SOURCE_SNIPPET_CHUNK(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_chunk_set_context(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *context;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcesnippetcontext, &context) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_context(GTK_SOURCE_SNIPPET_CHUNK(self->obj),GTK_SOURCE_SNIPPET_CONTEXT(context->obj));
  return 0;
}

static int _wrap_gtk_source_snippet_chunk_set_focus_position(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int focus_position;
  if ( GetArgs(stack,rhs,opt,T,&focus_position) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_focus_position(GTK_SOURCE_SNIPPET_CHUNK(self->obj),focus_position);
  return 0;
}

static int _wrap_gtk_source_snippet_chunk_set_spec(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *spec;
  if ( GetArgs(stack,rhs,opt,T,&spec) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_spec(GTK_SOURCE_SNIPPET_CHUNK(self->obj),spec);
  return 0;
}

static int _wrap_gtk_source_snippet_chunk_set_text(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *text;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_text(GTK_SOURCE_SNIPPET_CHUNK(self->obj),text);
  return 0;
}

static int _wrap_gtk_source_snippet_chunk_set_text_set(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int text_set;
  if ( GetArgs(stack,rhs,opt,T,&text_set) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_text_set(GTK_SOURCE_SNIPPET_CHUNK(self->obj),text_set);
  return 0;
}

static int _wrap_gtk_source_snippet_chunk_set_tooltip_text(NspGtkSourceSnippetChunk *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *tooltip_text;
  if ( GetArgs(stack,rhs,opt,T,&tooltip_text) == FAIL) return RET_BUG;
    gtk_source_snippet_chunk_set_tooltip_text(GTK_SOURCE_SNIPPET_CHUNK(self->obj),tooltip_text);
  return 0;
}

static NspMethods gtksourcesnippetchunk_methods[] = {
  {"copy",(nsp_method *) _wrap_gtk_source_snippet_chunk_copy},
  {"get_context",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_context},
  {"get_focus_position",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_focus_position},
  {"get_spec",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_spec},
  {"get_text",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_text},
  {"get_text_set",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_text_set},
  {"get_tooltip_text",(nsp_method *) _wrap_gtk_source_snippet_chunk_get_tooltip_text},
  {"set_context",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_context},
  {"set_focus_position",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_focus_position},
  {"set_spec",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_spec},
  {"set_text",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_text},
  {"set_text_set",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_text_set},
  {"set_tooltip_text",(nsp_method *) _wrap_gtk_source_snippet_chunk_set_tooltip_text},
  { NULL, NULL}
};

static NspMethods *gtksourcesnippetchunk_get_methods(void) { return gtksourcesnippetchunk_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesnippetchunk_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSnippetContext ----------- */


#define  NspGtkSourceSnippetContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesnippetcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSnippetContext inherits from GObject 
 */

int nsp_type_gtksourcesnippetcontext_id=0;
NspTypeGtkSourceSnippetContext *nsp_type_gtksourcesnippetcontext=NULL;

/*
 * Type object for NspGtkSourceSnippetContext 
 * all the instance of NspTypeGtkSourceSnippetContext share the same id. 
 * nsp_type_gtksourcesnippetcontext: is an instance of NspTypeGtkSourceSnippetContext 
 *    used for objects of NspGtkSourceSnippetContext type (i.e built with new_gtksourcesnippetcontext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSnippetContext *new_type_gtksourcesnippetcontext(type_mode mode)
{
  NspTypeGtkSourceSnippetContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesnippetcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesnippetcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesnippetcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesnippetcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesnippetcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesnippetcontext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesnippetcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesnippetcontext_type_short_string;
  /* top->create = (create_func*) int_gtksourcesnippetcontext_create;*/

  /* specific methods for gtksourcesnippetcontext */

  type->init = (init_func *) init_gtksourcesnippetcontext;

  /* 
   * NspGtkSourceSnippetContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesnippetcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSnippetContext called nsp_type_gtksourcesnippetcontext
       */
      type->id =  nsp_type_gtksourcesnippetcontext_id = nsp_new_type_id();
      nsp_type_gtksourcesnippetcontext = type;
      if ( nsp_register_type(nsp_type_gtksourcesnippetcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesnippetcontext, GTK_SOURCE_TYPE_SNIPPET_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesnippetcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesnippetcontext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSnippetContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesnippetcontext(NspGtkSourceSnippetContext *Obj,NspTypeGtkSourceSnippetContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSnippetContext 
 */

NspGtkSourceSnippetContext *new_gtksourcesnippetcontext() 
{
  NspGtkSourceSnippetContext *loc;
  /* type must exists */
  nsp_type_gtksourcesnippetcontext = new_type_gtksourcesnippetcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSnippetContext)))== NULLGTKSOURCESNIPPETCONTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcesnippetcontext(loc,nsp_type_gtksourcesnippetcontext) == FAIL) return NULLGTKSOURCESNIPPETCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSnippetContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesnippetcontext_type_name[]="GtkSourceSnippetContext";
static char gtksourcesnippetcontext_short_type_name[]="GtkSourceSnippetContext";

static char *nsp_gtksourcesnippetcontext_type_as_string(void)
{
  return(gtksourcesnippetcontext_type_name);
}

static char *nsp_gtksourcesnippetcontext_type_short_string(NspObject *v)
{
  return(gtksourcesnippetcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSnippetContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSnippetContext   *nsp_gtksourcesnippetcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesnippetcontext_id)  == TRUE  ) return ((NspGtkSourceSnippetContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesnippetcontext));
  return NULL;
}

int IsGtkSourceSnippetContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesnippetcontext_id);
}

int IsGtkSourceSnippetContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesnippetcontext_id);
}

NspGtkSourceSnippetContext  *GetGtkSourceSnippetContextCopy(Stack stack, int i)
{
  if (  GetGtkSourceSnippetContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSnippetContext  *GetGtkSourceSnippetContext(Stack stack, int i)
{
  NspGtkSourceSnippetContext *M;
  if (( M = nsp_gtksourcesnippetcontext_object(NthObj(i))) == NULLGTKSOURCESNIPPETCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSnippetContext *gtksourcesnippetcontext_copy(NspGtkSourceSnippetContext *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSnippetContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_snippet_context_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_snippet_context_new())== NULL) return RET_BUG;

  nsp_type_gtksourcesnippetcontext = new_type_gtksourcesnippetcontext(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetcontext);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_context_clear_variables(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_snippet_context_clear_variables(GTK_SOURCE_SNIPPET_CONTEXT(self->obj));
  return 0;
}

static int _wrap_gtk_source_snippet_context_expand(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *input;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&input) == FAIL) return RET_BUG;
    ret =gtk_source_snippet_context_expand(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),input);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

static int _wrap_gtk_source_snippet_context_get_variable(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *key;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&key) == FAIL) return RET_BUG;
    ret =gtk_source_snippet_context_get_variable(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),key);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_snippet_context_set_constant(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string, t_end};
  char *key, *value;
  if ( GetArgs(stack,rhs,opt,T,&key, &value) == FAIL) return RET_BUG;
    gtk_source_snippet_context_set_constant(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),key,value);
  return 0;
}

static int _wrap_gtk_source_snippet_context_set_line_prefix(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *line_prefix;
  if ( GetArgs(stack,rhs,opt,T,&line_prefix) == FAIL) return RET_BUG;
    gtk_source_snippet_context_set_line_prefix(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),line_prefix);
  return 0;
}

static int _wrap_gtk_source_snippet_context_set_tab_width(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int tab_width;
  if ( GetArgs(stack,rhs,opt,T,&tab_width) == FAIL) return RET_BUG;
    gtk_source_snippet_context_set_tab_width(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),tab_width);
  return 0;
}

static int _wrap_gtk_source_snippet_context_set_use_spaces(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int use_spaces;
  if ( GetArgs(stack,rhs,opt,T,&use_spaces) == FAIL) return RET_BUG;
    gtk_source_snippet_context_set_use_spaces(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),use_spaces);
  return 0;
}

static int _wrap_gtk_source_snippet_context_set_variable(NspGtkSourceSnippetContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string, t_end};
  char *key, *value;
  if ( GetArgs(stack,rhs,opt,T,&key, &value) == FAIL) return RET_BUG;
    gtk_source_snippet_context_set_variable(GTK_SOURCE_SNIPPET_CONTEXT(self->obj),key,value);
  return 0;
}

static NspMethods gtksourcesnippetcontext_methods[] = {
  {"clear_variables",(nsp_method *) _wrap_gtk_source_snippet_context_clear_variables},
  {"expand",(nsp_method *) _wrap_gtk_source_snippet_context_expand},
  {"get_variable",(nsp_method *) _wrap_gtk_source_snippet_context_get_variable},
  {"set_constant",(nsp_method *) _wrap_gtk_source_snippet_context_set_constant},
  {"set_line_prefix",(nsp_method *) _wrap_gtk_source_snippet_context_set_line_prefix},
  {"set_tab_width",(nsp_method *) _wrap_gtk_source_snippet_context_set_tab_width},
  {"set_use_spaces",(nsp_method *) _wrap_gtk_source_snippet_context_set_use_spaces},
  {"set_variable",(nsp_method *) _wrap_gtk_source_snippet_context_set_variable},
  { NULL, NULL}
};

static NspMethods *gtksourcesnippetcontext_get_methods(void) { return gtksourcesnippetcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesnippetcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSnippetManager ----------- */


#define  NspGtkSourceSnippetManager_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcesnippetmanager.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSnippetManager inherits from GObject 
 */

int nsp_type_gtksourcesnippetmanager_id=0;
NspTypeGtkSourceSnippetManager *nsp_type_gtksourcesnippetmanager=NULL;

/*
 * Type object for NspGtkSourceSnippetManager 
 * all the instance of NspTypeGtkSourceSnippetManager share the same id. 
 * nsp_type_gtksourcesnippetmanager: is an instance of NspTypeGtkSourceSnippetManager 
 *    used for objects of NspGtkSourceSnippetManager type (i.e built with new_gtksourcesnippetmanager) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSnippetManager *new_type_gtksourcesnippetmanager(type_mode mode)
{
  NspTypeGtkSourceSnippetManager *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcesnippetmanager != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcesnippetmanager;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcesnippetmanager_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcesnippetmanager_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcesnippetmanager;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcesnippetmanager */ 

  top->s_type =  (s_type_func *) nsp_gtksourcesnippetmanager_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcesnippetmanager_type_short_string;
  /* top->create = (create_func*) int_gtksourcesnippetmanager_create;*/

  /* specific methods for gtksourcesnippetmanager */

  type->init = (init_func *) init_gtksourcesnippetmanager;

  /* 
   * NspGtkSourceSnippetManager interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcesnippetmanager_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSnippetManager called nsp_type_gtksourcesnippetmanager
       */
      type->id =  nsp_type_gtksourcesnippetmanager_id = nsp_new_type_id();
      nsp_type_gtksourcesnippetmanager = type;
      if ( nsp_register_type(nsp_type_gtksourcesnippetmanager) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcesnippetmanager, GTK_SOURCE_TYPE_SNIPPET_MANAGER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcesnippetmanager(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcesnippetmanager_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSnippetManager instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcesnippetmanager(NspGtkSourceSnippetManager *Obj,NspTypeGtkSourceSnippetManager *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSnippetManager 
 */

NspGtkSourceSnippetManager *new_gtksourcesnippetmanager() 
{
  NspGtkSourceSnippetManager *loc;
  /* type must exists */
  nsp_type_gtksourcesnippetmanager = new_type_gtksourcesnippetmanager(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSnippetManager)))== NULLGTKSOURCESNIPPETMANAGER) return loc;
  /* initialize object */
  if ( init_gtksourcesnippetmanager(loc,nsp_type_gtksourcesnippetmanager) == FAIL) return NULLGTKSOURCESNIPPETMANAGER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSnippetManager 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcesnippetmanager_type_name[]="GtkSourceSnippetManager";
static char gtksourcesnippetmanager_short_type_name[]="GtkSourceSnippetManager";

static char *nsp_gtksourcesnippetmanager_type_as_string(void)
{
  return(gtksourcesnippetmanager_type_name);
}

static char *nsp_gtksourcesnippetmanager_type_short_string(NspObject *v)
{
  return(gtksourcesnippetmanager_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSnippetManager objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSnippetManager   *nsp_gtksourcesnippetmanager_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcesnippetmanager_id)  == TRUE  ) return ((NspGtkSourceSnippetManager *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcesnippetmanager));
  return NULL;
}

int IsGtkSourceSnippetManagerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcesnippetmanager_id);
}

int IsGtkSourceSnippetManager(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcesnippetmanager_id);
}

NspGtkSourceSnippetManager  *GetGtkSourceSnippetManagerCopy(Stack stack, int i)
{
  if (  GetGtkSourceSnippetManager(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSnippetManager  *GetGtkSourceSnippetManager(Stack stack, int i)
{
  NspGtkSourceSnippetManager *M;
  if (( M = nsp_gtksourcesnippetmanager_object(NthObj(i))) == NULLGTKSOURCESNIPPETMANAGER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSnippetManager *gtksourcesnippetmanager_copy(NspGtkSourceSnippetManager *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetmanager);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcesnippetmanager);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSnippetManager
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_snippet_manager_get_search_path(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_manager_get_search_path(GTK_SOURCE_SNIPPET_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_manager_get_snippet(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string,string, t_end};
  char *group, *language_id, *trigger;
  GtkSourceSnippet *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&group, &language_id, &trigger) == FAIL) return RET_BUG;
    ret =gtk_source_snippet_manager_get_snippet(GTK_SOURCE_SNIPPET_MANAGER(self->obj),group,language_id,trigger);
  nsp_type_gtksourcesnippet = new_type_gtksourcesnippet(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippet))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_manager_list_all(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  GListModel *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_manager_list_all(GTK_SOURCE_SNIPPET_MANAGER(self->obj));
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_manager_list_groups(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_manager_list_groups(GTK_SOURCE_SNIPPET_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_manager_list_matching(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,string,string, t_end};
  char *group, *language_id, *trigger_prefix;
  GListModel *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&group, &language_id, &trigger_prefix) == FAIL) return RET_BUG;
    ret =gtk_source_snippet_manager_list_matching(GTK_SOURCE_SNIPPET_MANAGER(self->obj),group,language_id,trigger_prefix);
  nsp_type_glistmodel = new_type_glistmodel(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_glistmodel))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_snippet_manager_set_search_path(NspGtkSourceSnippetManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  const gchar **dirs = NULL;
  NspObject *nsp_dirs = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_dirs) == FAIL) return RET_BUG;
  if ( IsSMat(nsp_dirs))
    { dirs = (const gchar **) ((NspSMatrix *) nsp_dirs)->S;}
  else
    {
      Scierror("Error: dirs should be of type SMat\n");
      return RET_BUG;
    }
    gtk_source_snippet_manager_set_search_path(GTK_SOURCE_SNIPPET_MANAGER(self->obj),dirs);
  return 0;
}

static NspMethods gtksourcesnippetmanager_methods[] = {
  {"get_search_path",(nsp_method *) _wrap_gtk_source_snippet_manager_get_search_path},
  {"get_snippet",(nsp_method *) _wrap_gtk_source_snippet_manager_get_snippet},
  {"list_all",(nsp_method *) _wrap_gtk_source_snippet_manager_list_all},
  {"list_groups",(nsp_method *) _wrap_gtk_source_snippet_manager_list_groups},
  {"list_matching",(nsp_method *) _wrap_gtk_source_snippet_manager_list_matching},
  {"set_search_path",(nsp_method *) _wrap_gtk_source_snippet_manager_set_search_path},
  { NULL, NULL}
};

static NspMethods *gtksourcesnippetmanager_get_methods(void) { return gtksourcesnippetmanager_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcesnippetmanager_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceSpaceDrawer ----------- */


#define  NspGtkSourceSpaceDrawer_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcespacedrawer.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceSpaceDrawer inherits from GObject 
 */

int nsp_type_gtksourcespacedrawer_id=0;
NspTypeGtkSourceSpaceDrawer *nsp_type_gtksourcespacedrawer=NULL;

/*
 * Type object for NspGtkSourceSpaceDrawer 
 * all the instance of NspTypeGtkSourceSpaceDrawer share the same id. 
 * nsp_type_gtksourcespacedrawer: is an instance of NspTypeGtkSourceSpaceDrawer 
 *    used for objects of NspGtkSourceSpaceDrawer type (i.e built with new_gtksourcespacedrawer) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceSpaceDrawer *new_type_gtksourcespacedrawer(type_mode mode)
{
  NspTypeGtkSourceSpaceDrawer *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcespacedrawer != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcespacedrawer;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcespacedrawer_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcespacedrawer_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcespacedrawer;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcespacedrawer */ 

  top->s_type =  (s_type_func *) nsp_gtksourcespacedrawer_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcespacedrawer_type_short_string;
  /* top->create = (create_func*) int_gtksourcespacedrawer_create;*/

  /* specific methods for gtksourcespacedrawer */

  type->init = (init_func *) init_gtksourcespacedrawer;

  /* 
   * NspGtkSourceSpaceDrawer interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcespacedrawer_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceSpaceDrawer called nsp_type_gtksourcespacedrawer
       */
      type->id =  nsp_type_gtksourcespacedrawer_id = nsp_new_type_id();
      nsp_type_gtksourcespacedrawer = type;
      if ( nsp_register_type(nsp_type_gtksourcespacedrawer) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcespacedrawer, GTK_SOURCE_TYPE_SPACE_DRAWER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcespacedrawer(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcespacedrawer_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceSpaceDrawer instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcespacedrawer(NspGtkSourceSpaceDrawer *Obj,NspTypeGtkSourceSpaceDrawer *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceSpaceDrawer 
 */

NspGtkSourceSpaceDrawer *new_gtksourcespacedrawer() 
{
  NspGtkSourceSpaceDrawer *loc;
  /* type must exists */
  nsp_type_gtksourcespacedrawer = new_type_gtksourcespacedrawer(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceSpaceDrawer)))== NULLGTKSOURCESPACEDRAWER) return loc;
  /* initialize object */
  if ( init_gtksourcespacedrawer(loc,nsp_type_gtksourcespacedrawer) == FAIL) return NULLGTKSOURCESPACEDRAWER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceSpaceDrawer 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcespacedrawer_type_name[]="GtkSourceSpaceDrawer";
static char gtksourcespacedrawer_short_type_name[]="GtkSourceSpaceDrawer";

static char *nsp_gtksourcespacedrawer_type_as_string(void)
{
  return(gtksourcespacedrawer_type_name);
}

static char *nsp_gtksourcespacedrawer_type_short_string(NspObject *v)
{
  return(gtksourcespacedrawer_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceSpaceDrawer objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceSpaceDrawer   *nsp_gtksourcespacedrawer_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcespacedrawer_id)  == TRUE  ) return ((NspGtkSourceSpaceDrawer *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcespacedrawer));
  return NULL;
}

int IsGtkSourceSpaceDrawerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcespacedrawer_id);
}

int IsGtkSourceSpaceDrawer(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcespacedrawer_id);
}

NspGtkSourceSpaceDrawer  *GetGtkSourceSpaceDrawerCopy(Stack stack, int i)
{
  if (  GetGtkSourceSpaceDrawer(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceSpaceDrawer  *GetGtkSourceSpaceDrawer(Stack stack, int i)
{
  NspGtkSourceSpaceDrawer *M;
  if (( M = nsp_gtksourcespacedrawer_object(NthObj(i))) == NULLGTKSOURCESPACEDRAWER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceSpaceDrawer *gtksourcespacedrawer_copy(NspGtkSourceSpaceDrawer *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcespacedrawer);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcespacedrawer);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceSpaceDrawer
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_space_drawer_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_space_drawer_new())== NULL) return RET_BUG;

  nsp_type_gtksourcespacedrawer = new_type_gtksourcespacedrawer(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcespacedrawer);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_space_drawer_bind_matrix_setting(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,string,obj, t_end};
  NspGObject *settings;
  char *key;
  GSettingsBindFlags flags;
  NspObject *nsp_flags = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gsettings, &settings, &key, &nsp_flags) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(G_TYPE_SETTINGS_BIND_FLAGS, nsp_flags, &flags)==FAIL)
      return RET_BUG;
    gtk_source_space_drawer_bind_matrix_setting(GTK_SOURCE_SPACE_DRAWER(self->obj),G_SETTINGS(settings->obj),key,flags);
  return 0;
}

static int _wrap_gtk_source_space_drawer_get_enable_matrix(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_space_drawer_get_enable_matrix(GTK_SOURCE_SPACE_DRAWER(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_space_drawer_get_matrix(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  GVariant *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_space_drawer_get_matrix(GTK_SOURCE_SPACE_DRAWER(self->obj));
  nsp_type_gvariant= new_type_gvariant(T_BASE);
  if((ret = nsp_copy_GVariant(ret))==NULL) return RET_BUG;
  nsp_ret =(NspObject*) nsp_gvariant_create(NVOID,ret,(NspTypeBase *) nsp_type_gvariant);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_space_drawer_get_types_for_locations(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceSpaceLocationFlags locations;
  NspObject *nsp_locations = NULL;
  guint ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_locations) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GTK_SOURCE_TYPE_SPACE_LOCATION_FLAGS, nsp_locations, &locations)==FAIL)
      return RET_BUG;
    ret =gtk_source_space_drawer_get_types_for_locations(GTK_SOURCE_SPACE_DRAWER(self->obj),locations);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_space_drawer_set_enable_matrix(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enable_matrix;
  if ( GetArgs(stack,rhs,opt,T,&enable_matrix) == FAIL) return RET_BUG;
    gtk_source_space_drawer_set_enable_matrix(GTK_SOURCE_SPACE_DRAWER(self->obj),enable_matrix);
  return 0;
}

static int _wrap_gtk_source_space_drawer_set_matrix(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GVariant *matrix = NULL;
  NspObject *nsp_matrix = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_matrix) == FAIL) return RET_BUG;
  if ( IsGVariant(nsp_matrix))
    { matrix = ((NspGVariant *) nsp_matrix)->obj->value;
      if((matrix = nsp_copy_GVariant(matrix))==NULL) return RET_BUG;
    }
  else
    {
      Scierror("Error: matrix should be of type GVariant\n");
      return RET_BUG;
    }
    gtk_source_space_drawer_set_matrix(GTK_SOURCE_SPACE_DRAWER(self->obj),matrix);
  return 0;
}

static int _wrap_gtk_source_space_drawer_set_types_for_locations(NspGtkSourceSpaceDrawer *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkSourceSpaceLocationFlags locations;
  NspObject *nsp_locations = NULL, *nsp_types = NULL;
  GtkSourceSpaceTypeFlags types;
  if ( GetArgs(stack,rhs,opt,T,&nsp_locations, &nsp_types) == FAIL) return RET_BUG;
  if (nspg_flags_get_value(GTK_SOURCE_TYPE_SPACE_LOCATION_FLAGS, nsp_locations, &locations)==FAIL)
      return RET_BUG;
  if (nspg_flags_get_value(GTK_SOURCE_TYPE_SPACE_TYPE_FLAGS, nsp_types, &types)==FAIL)
      return RET_BUG;
    gtk_source_space_drawer_set_types_for_locations(GTK_SOURCE_SPACE_DRAWER(self->obj),locations,types);
  return 0;
}

static NspMethods gtksourcespacedrawer_methods[] = {
  {"bind_matrix_setting",(nsp_method *) _wrap_gtk_source_space_drawer_bind_matrix_setting},
  {"get_enable_matrix",(nsp_method *) _wrap_gtk_source_space_drawer_get_enable_matrix},
  {"get_matrix",(nsp_method *) _wrap_gtk_source_space_drawer_get_matrix},
  {"get_types_for_locations",(nsp_method *) _wrap_gtk_source_space_drawer_get_types_for_locations},
  {"set_enable_matrix",(nsp_method *) _wrap_gtk_source_space_drawer_set_enable_matrix},
  {"set_matrix",(nsp_method *) _wrap_gtk_source_space_drawer_set_matrix},
  {"set_types_for_locations",(nsp_method *) _wrap_gtk_source_space_drawer_set_types_for_locations},
  { NULL, NULL}
};

static NspMethods *gtksourcespacedrawer_get_methods(void) { return gtksourcespacedrawer_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcespacedrawer_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyle ----------- */


#define  NspGtkSourceStyle_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyle.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyle inherits from GObject 
 */

int nsp_type_gtksourcestyle_id=0;
NspTypeGtkSourceStyle *nsp_type_gtksourcestyle=NULL;

/*
 * Type object for NspGtkSourceStyle 
 * all the instance of NspTypeGtkSourceStyle share the same id. 
 * nsp_type_gtksourcestyle: is an instance of NspTypeGtkSourceStyle 
 *    used for objects of NspGtkSourceStyle type (i.e built with new_gtksourcestyle) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyle *new_type_gtksourcestyle(type_mode mode)
{
  NspTypeGtkSourceStyle *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyle != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyle;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyle_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyle_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyle;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyle */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyle_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyle_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyle_create;*/

  /* specific methods for gtksourcestyle */

  type->init = (init_func *) init_gtksourcestyle;

  /* 
   * NspGtkSourceStyle interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcestyle_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyle called nsp_type_gtksourcestyle
       */
      type->id =  nsp_type_gtksourcestyle_id = nsp_new_type_id();
      nsp_type_gtksourcestyle = type;
      if ( nsp_register_type(nsp_type_gtksourcestyle) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyle, GTK_SOURCE_TYPE_STYLE);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyle(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyle_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyle instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyle(NspGtkSourceStyle *Obj,NspTypeGtkSourceStyle *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyle 
 */

NspGtkSourceStyle *new_gtksourcestyle() 
{
  NspGtkSourceStyle *loc;
  /* type must exists */
  nsp_type_gtksourcestyle = new_type_gtksourcestyle(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyle)))== NULLGTKSOURCESTYLE) return loc;
  /* initialize object */
  if ( init_gtksourcestyle(loc,nsp_type_gtksourcestyle) == FAIL) return NULLGTKSOURCESTYLE;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyle 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyle_type_name[]="GtkSourceStyle";
static char gtksourcestyle_short_type_name[]="GtkSourceStyle";

static char *nsp_gtksourcestyle_type_as_string(void)
{
  return(gtksourcestyle_type_name);
}

static char *nsp_gtksourcestyle_type_short_string(NspObject *v)
{
  return(gtksourcestyle_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyle objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyle   *nsp_gtksourcestyle_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestyle_id)  == TRUE  ) return ((NspGtkSourceStyle *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyle));
  return NULL;
}

int IsGtkSourceStyleObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestyle_id);
}

int IsGtkSourceStyle(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestyle_id);
}

NspGtkSourceStyle  *GetGtkSourceStyleCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyle(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyle  *GetGtkSourceStyle(Stack stack, int i)
{
  NspGtkSourceStyle *M;
  if (( M = nsp_gtksourcestyle_object(NthObj(i))) == NULLGTKSOURCESTYLE)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyle *gtksourcestyle_copy(NspGtkSourceStyle *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyle);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyle);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyle
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_style_apply(NspGtkSourceStyle *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *tag;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtktexttag, &tag) == FAIL) return RET_BUG;
    gtk_source_style_apply(GTK_SOURCE_STYLE(self->obj),GTK_TEXT_TAG(tag->obj));
  return 0;
}

static int _wrap_gtk_source_style_copy(NspGtkSourceStyle *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceStyle *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_copy(GTK_SOURCE_STYLE(self->obj));
  nsp_type_gtksourcestyle = new_type_gtksourcestyle(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyle))== NULL) return RET_BUG;
  if (ret != NULL) g_object_unref(ret);
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gtksourcestyle_methods[] = {
  {"apply",(nsp_method *) _wrap_gtk_source_style_apply},
  {"copy",(nsp_method *) _wrap_gtk_source_style_copy},
  { NULL, NULL}
};

static NspMethods *gtksourcestyle_get_methods(void) { return gtksourcestyle_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyle_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleScheme ----------- */


#define  NspGtkSourceStyleScheme_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestylescheme.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleScheme inherits from GObject 
 */

int nsp_type_gtksourcestylescheme_id=0;
NspTypeGtkSourceStyleScheme *nsp_type_gtksourcestylescheme=NULL;

/*
 * Type object for NspGtkSourceStyleScheme 
 * all the instance of NspTypeGtkSourceStyleScheme share the same id. 
 * nsp_type_gtksourcestylescheme: is an instance of NspTypeGtkSourceStyleScheme 
 *    used for objects of NspGtkSourceStyleScheme type (i.e built with new_gtksourcestylescheme) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleScheme *new_type_gtksourcestylescheme(type_mode mode)
{
  NspTypeGtkSourceStyleScheme *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestylescheme != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestylescheme;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestylescheme_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestylescheme_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestylescheme;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestylescheme */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestylescheme_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestylescheme_type_short_string;
  /* top->create = (create_func*) int_gtksourcestylescheme_create;*/

  /* specific methods for gtksourcestylescheme */

  type->init = (init_func *) init_gtksourcestylescheme;

  /* 
   * NspGtkSourceStyleScheme interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcestylescheme_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleScheme called nsp_type_gtksourcestylescheme
       */
      type->id =  nsp_type_gtksourcestylescheme_id = nsp_new_type_id();
      nsp_type_gtksourcestylescheme = type;
      if ( nsp_register_type(nsp_type_gtksourcestylescheme) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestylescheme, GTK_SOURCE_TYPE_STYLE_SCHEME);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestylescheme(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestylescheme_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleScheme instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestylescheme(NspGtkSourceStyleScheme *Obj,NspTypeGtkSourceStyleScheme *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleScheme 
 */

NspGtkSourceStyleScheme *new_gtksourcestylescheme() 
{
  NspGtkSourceStyleScheme *loc;
  /* type must exists */
  nsp_type_gtksourcestylescheme = new_type_gtksourcestylescheme(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleScheme)))== NULLGTKSOURCESTYLESCHEME) return loc;
  /* initialize object */
  if ( init_gtksourcestylescheme(loc,nsp_type_gtksourcestylescheme) == FAIL) return NULLGTKSOURCESTYLESCHEME;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleScheme 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestylescheme_type_name[]="GtkSourceStyleScheme";
static char gtksourcestylescheme_short_type_name[]="GtkSourceStyleScheme";

static char *nsp_gtksourcestylescheme_type_as_string(void)
{
  return(gtksourcestylescheme_type_name);
}

static char *nsp_gtksourcestylescheme_type_short_string(NspObject *v)
{
  return(gtksourcestylescheme_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleScheme objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleScheme   *nsp_gtksourcestylescheme_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestylescheme_id)  == TRUE  ) return ((NspGtkSourceStyleScheme *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestylescheme));
  return NULL;
}

int IsGtkSourceStyleSchemeObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestylescheme_id);
}

int IsGtkSourceStyleScheme(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestylescheme_id);
}

NspGtkSourceStyleScheme  *GetGtkSourceStyleSchemeCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleScheme(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleScheme  *GetGtkSourceStyleScheme(Stack stack, int i)
{
  NspGtkSourceStyleScheme *M;
  if (( M = nsp_gtksourcestylescheme_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEME)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleScheme *gtksourcestylescheme_copy(NspGtkSourceStyleScheme *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestylescheme);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestylescheme);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleScheme
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int _wrap_gtk_source_style_scheme_get_authors(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_get_authors(GTK_SOURCE_STYLE_SCHEME(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_description(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_get_description(GTK_SOURCE_STYLE_SCHEME(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_filename(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_get_filename(GTK_SOURCE_STYLE_SCHEME(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_id(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_get_id(GTK_SOURCE_STYLE_SCHEME(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_metadata(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  const gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
    ret =gtk_source_style_scheme_get_metadata(GTK_SOURCE_STYLE_SCHEME(self->obj),name);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_name(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_get_name(GTK_SOURCE_STYLE_SCHEME(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_get_style(NspGtkSourceStyleScheme *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *style_id;
  GtkSourceStyle *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&style_id) == FAIL) return RET_BUG;
    ret =gtk_source_style_scheme_get_style(GTK_SOURCE_STYLE_SCHEME(self->obj),style_id);
  nsp_type_gtksourcestyle = new_type_gtksourcestyle(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyle))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods gtksourcestylescheme_methods[] = {
  {"get_authors",(nsp_method *) _wrap_gtk_source_style_scheme_get_authors},
  {"get_description",(nsp_method *) _wrap_gtk_source_style_scheme_get_description},
  {"get_filename",(nsp_method *) _wrap_gtk_source_style_scheme_get_filename},
  {"get_id",(nsp_method *) _wrap_gtk_source_style_scheme_get_id},
  {"get_metadata",(nsp_method *) _wrap_gtk_source_style_scheme_get_metadata},
  {"get_name",(nsp_method *) _wrap_gtk_source_style_scheme_get_name},
  {"get_style",(nsp_method *) _wrap_gtk_source_style_scheme_get_style},
  { NULL, NULL}
};

static NspMethods *gtksourcestylescheme_get_methods(void) { return gtksourcestylescheme_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestylescheme_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleSchemeChooserButton ----------- */


#define  NspGtkSourceStyleSchemeChooserButton_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyleschemechooserbutton.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleSchemeChooserButton inherits from GtkButton 
 * and implements GtkAccessible GtkActionable GtkBuildable GtkConstraintTarget GtkSourceStyleSchemeChooser
 */

int nsp_type_gtksourcestyleschemechooserbutton_id=0;
NspTypeGtkSourceStyleSchemeChooserButton *nsp_type_gtksourcestyleschemechooserbutton=NULL;

/*
 * Type object for NspGtkSourceStyleSchemeChooserButton 
 * all the instance of NspTypeGtkSourceStyleSchemeChooserButton share the same id. 
 * nsp_type_gtksourcestyleschemechooserbutton: is an instance of NspTypeGtkSourceStyleSchemeChooserButton 
 *    used for objects of NspGtkSourceStyleSchemeChooserButton type (i.e built with new_gtksourcestyleschemechooserbutton) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleSchemeChooserButton *new_type_gtksourcestyleschemechooserbutton(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkActionable *t_gtkactionable;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceStyleSchemeChooser *t_gtksourcestyleschemechooser;
  NspTypeGtkSourceStyleSchemeChooserButton *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyleschemechooserbutton != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyleschemechooserbutton;
    }
  if (( type =  malloc(sizeof(NspTypeGtkButton))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkbutton(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyleschemechooserbutton_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyleschemechooserbutton_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyleschemechooserbutton;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyleschemechooserbutton */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyleschemechooserbutton_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyleschemechooserbutton_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyleschemechooserbutton_create;*/

  /* specific methods for gtksourcestyleschemechooserbutton */

  type->init = (init_func *) init_gtksourcestyleschemechooserbutton;

  /* 
   * NspGtkSourceStyleSchemeChooserButton interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkactionable = new_type_gtkactionable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkactionable;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  t_gtksourcestyleschemechooser = new_type_gtksourcestyleschemechooser(T_DERIVED);
  type->interface->interface->interface->interface->interface = (NspTypeBase * ) t_gtksourcestyleschemechooser;
  if ( nsp_type_gtksourcestyleschemechooserbutton_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleSchemeChooserButton called nsp_type_gtksourcestyleschemechooserbutton
       */
      type->id =  nsp_type_gtksourcestyleschemechooserbutton_id = nsp_new_type_id();
      nsp_type_gtksourcestyleschemechooserbutton = type;
      if ( nsp_register_type(nsp_type_gtksourcestyleschemechooserbutton) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyleschemechooserbutton, GTK_SOURCE_TYPE_STYLE_SCHEME_CHOOSER_BUTTON);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyleschemechooserbutton(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyleschemechooserbutton_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleSchemeChooserButton instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyleschemechooserbutton(NspGtkSourceStyleSchemeChooserButton *Obj,NspTypeGtkSourceStyleSchemeChooserButton *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleSchemeChooserButton 
 */

NspGtkSourceStyleSchemeChooserButton *new_gtksourcestyleschemechooserbutton() 
{
  NspGtkSourceStyleSchemeChooserButton *loc;
  /* type must exists */
  nsp_type_gtksourcestyleschemechooserbutton = new_type_gtksourcestyleschemechooserbutton(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleSchemeChooserButton)))== NULLGTKSOURCESTYLESCHEMECHOOSERBUTTON) return loc;
  /* initialize object */
  if ( init_gtksourcestyleschemechooserbutton(loc,nsp_type_gtksourcestyleschemechooserbutton) == FAIL) return NULLGTKSOURCESTYLESCHEMECHOOSERBUTTON;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleSchemeChooserButton 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyleschemechooserbutton_type_name[]="GtkSourceStyleSchemeChooserButton";
static char gtksourcestyleschemechooserbutton_short_type_name[]="GtkSourceStyleSchemeChooserButton";

static char *nsp_gtksourcestyleschemechooserbutton_type_as_string(void)
{
  return(gtksourcestyleschemechooserbutton_type_name);
}

static char *nsp_gtksourcestyleschemechooserbutton_type_short_string(NspObject *v)
{
  return(gtksourcestyleschemechooserbutton_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleSchemeChooserButton objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleSchemeChooserButton   *nsp_gtksourcestyleschemechooserbutton_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestyleschemechooserbutton_id)  == TRUE  ) return ((NspGtkSourceStyleSchemeChooserButton *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyleschemechooserbutton));
  return NULL;
}

int IsGtkSourceStyleSchemeChooserButtonObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestyleschemechooserbutton_id);
}

int IsGtkSourceStyleSchemeChooserButton(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestyleschemechooserbutton_id);
}

NspGtkSourceStyleSchemeChooserButton  *GetGtkSourceStyleSchemeChooserButtonCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleSchemeChooserButton(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleSchemeChooserButton  *GetGtkSourceStyleSchemeChooserButton(Stack stack, int i)
{
  NspGtkSourceStyleSchemeChooserButton *M;
  if (( M = nsp_gtksourcestyleschemechooserbutton_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEMECHOOSERBUTTON)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleSchemeChooserButton *gtksourcestyleschemechooserbutton_copy(NspGtkSourceStyleSchemeChooserButton *self)
{
  /* return gtkbutton_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserbutton);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserbutton);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleSchemeChooserButton
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_style_scheme_chooser_button_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_style_scheme_chooser_button_new())== NULL) return RET_BUG;

  nsp_type_gtksourcestyleschemechooserbutton = new_type_gtksourcestyleschemechooserbutton(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserbutton);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gtksourcestyleschemechooserbutton_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyleschemechooserbutton_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleSchemeChooserWidget ----------- */


#define  NspGtkSourceStyleSchemeChooserWidget_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyleschemechooserwidget.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleSchemeChooserWidget inherits from GtkWidget 
 * and implements GtkAccessible GtkBuildable GtkConstraintTarget GtkSourceStyleSchemeChooser
 */

int nsp_type_gtksourcestyleschemechooserwidget_id=0;
NspTypeGtkSourceStyleSchemeChooserWidget *nsp_type_gtksourcestyleschemechooserwidget=NULL;

/*
 * Type object for NspGtkSourceStyleSchemeChooserWidget 
 * all the instance of NspTypeGtkSourceStyleSchemeChooserWidget share the same id. 
 * nsp_type_gtksourcestyleschemechooserwidget: is an instance of NspTypeGtkSourceStyleSchemeChooserWidget 
 *    used for objects of NspGtkSourceStyleSchemeChooserWidget type (i.e built with new_gtksourcestyleschemechooserwidget) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleSchemeChooserWidget *new_type_gtksourcestyleschemechooserwidget(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceStyleSchemeChooser *t_gtksourcestyleschemechooser;
  NspTypeGtkSourceStyleSchemeChooserWidget *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyleschemechooserwidget != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyleschemechooserwidget;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyleschemechooserwidget_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyleschemechooserwidget_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyleschemechooserwidget;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyleschemechooserwidget */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyleschemechooserwidget_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyleschemechooserwidget_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyleschemechooserwidget_create;*/

  /* specific methods for gtksourcestyleschemechooserwidget */

  type->init = (init_func *) init_gtksourcestyleschemechooserwidget;

  /* 
   * NspGtkSourceStyleSchemeChooserWidget interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  t_gtksourcestyleschemechooser = new_type_gtksourcestyleschemechooser(T_DERIVED);
  type->interface->interface->interface->interface = (NspTypeBase * ) t_gtksourcestyleschemechooser;
  if ( nsp_type_gtksourcestyleschemechooserwidget_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleSchemeChooserWidget called nsp_type_gtksourcestyleschemechooserwidget
       */
      type->id =  nsp_type_gtksourcestyleschemechooserwidget_id = nsp_new_type_id();
      nsp_type_gtksourcestyleschemechooserwidget = type;
      if ( nsp_register_type(nsp_type_gtksourcestyleschemechooserwidget) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyleschemechooserwidget, GTK_SOURCE_TYPE_STYLE_SCHEME_CHOOSER_WIDGET);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyleschemechooserwidget(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyleschemechooserwidget_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleSchemeChooserWidget instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyleschemechooserwidget(NspGtkSourceStyleSchemeChooserWidget *Obj,NspTypeGtkSourceStyleSchemeChooserWidget *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleSchemeChooserWidget 
 */

NspGtkSourceStyleSchemeChooserWidget *new_gtksourcestyleschemechooserwidget() 
{
  NspGtkSourceStyleSchemeChooserWidget *loc;
  /* type must exists */
  nsp_type_gtksourcestyleschemechooserwidget = new_type_gtksourcestyleschemechooserwidget(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleSchemeChooserWidget)))== NULLGTKSOURCESTYLESCHEMECHOOSERWIDGET) return loc;
  /* initialize object */
  if ( init_gtksourcestyleschemechooserwidget(loc,nsp_type_gtksourcestyleschemechooserwidget) == FAIL) return NULLGTKSOURCESTYLESCHEMECHOOSERWIDGET;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleSchemeChooserWidget 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyleschemechooserwidget_type_name[]="GtkSourceStyleSchemeChooserWidget";
static char gtksourcestyleschemechooserwidget_short_type_name[]="GtkSourceStyleSchemeChooserWidget";

static char *nsp_gtksourcestyleschemechooserwidget_type_as_string(void)
{
  return(gtksourcestyleschemechooserwidget_type_name);
}

static char *nsp_gtksourcestyleschemechooserwidget_type_short_string(NspObject *v)
{
  return(gtksourcestyleschemechooserwidget_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleSchemeChooserWidget objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleSchemeChooserWidget   *nsp_gtksourcestyleschemechooserwidget_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestyleschemechooserwidget_id)  == TRUE  ) return ((NspGtkSourceStyleSchemeChooserWidget *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyleschemechooserwidget));
  return NULL;
}

int IsGtkSourceStyleSchemeChooserWidgetObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestyleschemechooserwidget_id);
}

int IsGtkSourceStyleSchemeChooserWidget(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestyleschemechooserwidget_id);
}

NspGtkSourceStyleSchemeChooserWidget  *GetGtkSourceStyleSchemeChooserWidgetCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleSchemeChooserWidget(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleSchemeChooserWidget  *GetGtkSourceStyleSchemeChooserWidget(Stack stack, int i)
{
  NspGtkSourceStyleSchemeChooserWidget *M;
  if (( M = nsp_gtksourcestyleschemechooserwidget_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEMECHOOSERWIDGET)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleSchemeChooserWidget *gtksourcestyleschemechooserwidget_copy(NspGtkSourceStyleSchemeChooserWidget *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserwidget);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserwidget);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleSchemeChooserWidget
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_style_scheme_chooser_widget_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_style_scheme_chooser_widget_new())== NULL) return RET_BUG;

  nsp_type_gtksourcestyleschemechooserwidget = new_type_gtksourcestyleschemechooserwidget(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyleschemechooserwidget);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gtksourcestyleschemechooserwidget_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyleschemechooserwidget_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleSchemeManager ----------- */


#define  NspGtkSourceStyleSchemeManager_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyleschememanager.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleSchemeManager inherits from GObject 
 */

int nsp_type_gtksourcestyleschememanager_id=0;
NspTypeGtkSourceStyleSchemeManager *nsp_type_gtksourcestyleschememanager=NULL;

/*
 * Type object for NspGtkSourceStyleSchemeManager 
 * all the instance of NspTypeGtkSourceStyleSchemeManager share the same id. 
 * nsp_type_gtksourcestyleschememanager: is an instance of NspTypeGtkSourceStyleSchemeManager 
 *    used for objects of NspGtkSourceStyleSchemeManager type (i.e built with new_gtksourcestyleschememanager) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleSchemeManager *new_type_gtksourcestyleschememanager(type_mode mode)
{
  NspTypeGtkSourceStyleSchemeManager *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyleschememanager != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyleschememanager;
    }
  if (( type =  malloc(sizeof(NspTypeGObject))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gobject(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyleschememanager_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyleschememanager_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyleschememanager;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyleschememanager */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyleschememanager_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyleschememanager_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyleschememanager_create;*/

  /* specific methods for gtksourcestyleschememanager */

  type->init = (init_func *) init_gtksourcestyleschememanager;

  /* 
   * NspGtkSourceStyleSchemeManager interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcestyleschememanager_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleSchemeManager called nsp_type_gtksourcestyleschememanager
       */
      type->id =  nsp_type_gtksourcestyleschememanager_id = nsp_new_type_id();
      nsp_type_gtksourcestyleschememanager = type;
      if ( nsp_register_type(nsp_type_gtksourcestyleschememanager) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyleschememanager, GTK_SOURCE_TYPE_STYLE_SCHEME_MANAGER);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyleschememanager(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyleschememanager_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleSchemeManager instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyleschememanager(NspGtkSourceStyleSchemeManager *Obj,NspTypeGtkSourceStyleSchemeManager *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleSchemeManager 
 */

NspGtkSourceStyleSchemeManager *new_gtksourcestyleschememanager() 
{
  NspGtkSourceStyleSchemeManager *loc;
  /* type must exists */
  nsp_type_gtksourcestyleschememanager = new_type_gtksourcestyleschememanager(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleSchemeManager)))== NULLGTKSOURCESTYLESCHEMEMANAGER) return loc;
  /* initialize object */
  if ( init_gtksourcestyleschememanager(loc,nsp_type_gtksourcestyleschememanager) == FAIL) return NULLGTKSOURCESTYLESCHEMEMANAGER;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleSchemeManager 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyleschememanager_type_name[]="GtkSourceStyleSchemeManager";
static char gtksourcestyleschememanager_short_type_name[]="GtkSourceStyleSchemeManager";

static char *nsp_gtksourcestyleschememanager_type_as_string(void)
{
  return(gtksourcestyleschememanager_type_name);
}

static char *nsp_gtksourcestyleschememanager_type_short_string(NspObject *v)
{
  return(gtksourcestyleschememanager_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleSchemeManager objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleSchemeManager   *nsp_gtksourcestyleschememanager_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestyleschememanager_id)  == TRUE  ) return ((NspGtkSourceStyleSchemeManager *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyleschememanager));
  return NULL;
}

int IsGtkSourceStyleSchemeManagerObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestyleschememanager_id);
}

int IsGtkSourceStyleSchemeManager(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestyleschememanager_id);
}

NspGtkSourceStyleSchemeManager  *GetGtkSourceStyleSchemeManagerCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleSchemeManager(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleSchemeManager  *GetGtkSourceStyleSchemeManager(Stack stack, int i)
{
  NspGtkSourceStyleSchemeManager *M;
  if (( M = nsp_gtksourcestyleschememanager_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEMEMANAGER)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleSchemeManager *gtksourcestyleschememanager_copy(NspGtkSourceStyleSchemeManager *self)
{
  /* return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschememanager);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschememanager);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleSchemeManager
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_style_scheme_manager_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_style_scheme_manager_new())== NULL) return RET_BUG;

  nsp_type_gtksourcestyleschememanager = new_type_gtksourcestyleschememanager(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyleschememanager);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_manager_append_search_path(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *path;
  if ( GetArgs(stack,rhs,opt,T,&path) == FAIL) return RET_BUG;
    gtk_source_style_scheme_manager_append_search_path(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj),path);
  return 0;
}

static int _wrap_gtk_source_style_scheme_manager_force_rescan(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  CheckRhs(0,0);
    gtk_source_style_scheme_manager_force_rescan(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj));
  return 0;
}

static int _wrap_gtk_source_style_scheme_manager_get_scheme(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *scheme_id;
  GtkSourceStyleScheme *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&scheme_id) == FAIL) return RET_BUG;
    ret =gtk_source_style_scheme_manager_get_scheme(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj),scheme_id);
  nsp_type_gtksourcestylescheme = new_type_gtksourcestylescheme(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestylescheme))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_manager_get_scheme_ids(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_manager_get_scheme_ids(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_manager_get_search_path(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar * const * ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_manager_get_search_path(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj));
  nsp_ret = (NspObject *) nsp_smatrix_create_from_const_table(ret);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_manager_prepend_search_path(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *path;
  if ( GetArgs(stack,rhs,opt,T,&path) == FAIL) return RET_BUG;
    gtk_source_style_scheme_manager_prepend_search_path(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj),path);
  return 0;
}

static int _wrap_gtk_source_style_scheme_manager_set_search_path(NspGtkSourceStyleSchemeManager *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  const gchar **path = NULL;
  NspObject *nsp_path = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_path) == FAIL) return RET_BUG;
  if ( IsSMat(nsp_path))
    { path = (const gchar **) ((NspSMatrix *) nsp_path)->S;}
  else
    {
      Scierror("Error: path should be of type SMat\n");
      return RET_BUG;
    }
    gtk_source_style_scheme_manager_set_search_path(GTK_SOURCE_STYLE_SCHEME_MANAGER(self->obj),path);
  return 0;
}

static NspMethods gtksourcestyleschememanager_methods[] = {
  {"append_search_path",(nsp_method *) _wrap_gtk_source_style_scheme_manager_append_search_path},
  {"force_rescan",(nsp_method *) _wrap_gtk_source_style_scheme_manager_force_rescan},
  {"get_scheme",(nsp_method *) _wrap_gtk_source_style_scheme_manager_get_scheme},
  {"get_scheme_ids",(nsp_method *) _wrap_gtk_source_style_scheme_manager_get_scheme_ids},
  {"get_search_path",(nsp_method *) _wrap_gtk_source_style_scheme_manager_get_search_path},
  {"prepend_search_path",(nsp_method *) _wrap_gtk_source_style_scheme_manager_prepend_search_path},
  {"set_search_path",(nsp_method *) _wrap_gtk_source_style_scheme_manager_set_search_path},
  { NULL, NULL}
};

static NspMethods *gtksourcestyleschememanager_get_methods(void) { return gtksourcestyleschememanager_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyleschememanager_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceStyleSchemePreview ----------- */


#define  NspGtkSourceStyleSchemePreview_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcestyleschemepreview.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceStyleSchemePreview inherits from GtkWidget 
 * and implements GtkAccessible GtkActionable GtkBuildable GtkConstraintTarget
 */

int nsp_type_gtksourcestyleschemepreview_id=0;
NspTypeGtkSourceStyleSchemePreview *nsp_type_gtksourcestyleschemepreview=NULL;

/*
 * Type object for NspGtkSourceStyleSchemePreview 
 * all the instance of NspTypeGtkSourceStyleSchemePreview share the same id. 
 * nsp_type_gtksourcestyleschemepreview: is an instance of NspTypeGtkSourceStyleSchemePreview 
 *    used for objects of NspGtkSourceStyleSchemePreview type (i.e built with new_gtksourcestyleschemepreview) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceStyleSchemePreview *new_type_gtksourcestyleschemepreview(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkActionable *t_gtkactionable;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkSourceStyleSchemePreview *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcestyleschemepreview != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcestyleschemepreview;
    }
  if (( type =  malloc(sizeof(NspTypeGtkWidget))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkwidget(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcestyleschemepreview_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcestyleschemepreview_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcestyleschemepreview;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcestyleschemepreview */ 

  top->s_type =  (s_type_func *) nsp_gtksourcestyleschemepreview_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcestyleschemepreview_type_short_string;
  /* top->create = (create_func*) int_gtksourcestyleschemepreview_create;*/

  /* specific methods for gtksourcestyleschemepreview */

  type->init = (init_func *) init_gtksourcestyleschemepreview;

  /* 
   * NspGtkSourceStyleSchemePreview interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkactionable = new_type_gtkactionable(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkactionable;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  if ( nsp_type_gtksourcestyleschemepreview_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceStyleSchemePreview called nsp_type_gtksourcestyleschemepreview
       */
      type->id =  nsp_type_gtksourcestyleschemepreview_id = nsp_new_type_id();
      nsp_type_gtksourcestyleschemepreview = type;
      if ( nsp_register_type(nsp_type_gtksourcestyleschemepreview) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcestyleschemepreview, GTK_SOURCE_TYPE_STYLE_SCHEME_PREVIEW);
      return ( mode == T_BASE ) ? type : new_type_gtksourcestyleschemepreview(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcestyleschemepreview_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceStyleSchemePreview instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcestyleschemepreview(NspGtkSourceStyleSchemePreview *Obj,NspTypeGtkSourceStyleSchemePreview *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceStyleSchemePreview 
 */

NspGtkSourceStyleSchemePreview *new_gtksourcestyleschemepreview() 
{
  NspGtkSourceStyleSchemePreview *loc;
  /* type must exists */
  nsp_type_gtksourcestyleschemepreview = new_type_gtksourcestyleschemepreview(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceStyleSchemePreview)))== NULLGTKSOURCESTYLESCHEMEPREVIEW) return loc;
  /* initialize object */
  if ( init_gtksourcestyleschemepreview(loc,nsp_type_gtksourcestyleschemepreview) == FAIL) return NULLGTKSOURCESTYLESCHEMEPREVIEW;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceStyleSchemePreview 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcestyleschemepreview_type_name[]="GtkSourceStyleSchemePreview";
static char gtksourcestyleschemepreview_short_type_name[]="GtkSourceStyleSchemePreview";

static char *nsp_gtksourcestyleschemepreview_type_as_string(void)
{
  return(gtksourcestyleschemepreview_type_name);
}

static char *nsp_gtksourcestyleschemepreview_type_short_string(NspObject *v)
{
  return(gtksourcestyleschemepreview_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceStyleSchemePreview objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceStyleSchemePreview   *nsp_gtksourcestyleschemepreview_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcestyleschemepreview_id)  == TRUE  ) return ((NspGtkSourceStyleSchemePreview *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcestyleschemepreview));
  return NULL;
}

int IsGtkSourceStyleSchemePreviewObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcestyleschemepreview_id);
}

int IsGtkSourceStyleSchemePreview(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcestyleschemepreview_id);
}

NspGtkSourceStyleSchemePreview  *GetGtkSourceStyleSchemePreviewCopy(Stack stack, int i)
{
  if (  GetGtkSourceStyleSchemePreview(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceStyleSchemePreview  *GetGtkSourceStyleSchemePreview(Stack stack, int i)
{
  NspGtkSourceStyleSchemePreview *M;
  if (( M = nsp_gtksourcestyleschemepreview_object(NthObj(i))) == NULLGTKSOURCESTYLESCHEMEPREVIEW)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceStyleSchemePreview *gtksourcestyleschemepreview_copy(NspGtkSourceStyleSchemePreview *self)
{
  /* return gtkwidget_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemepreview);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcestyleschemepreview);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceStyleSchemePreview
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_style_scheme_preview_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *scheme;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcestylescheme, &scheme) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_style_scheme_preview_new(GTK_SOURCE_STYLE_SCHEME(scheme->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourcestyleschemepreview = new_type_gtksourcestyleschemepreview(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyleschemepreview);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_preview_get_scheme(NspGtkSourceStyleSchemePreview *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceStyleScheme *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_preview_get_scheme(GTK_SOURCE_STYLE_SCHEME_PREVIEW(self->obj));
  nsp_type_gtksourcestylescheme = new_type_gtksourcestylescheme(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestylescheme))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_style_scheme_preview_get_selected(NspGtkSourceStyleSchemePreview *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_preview_get_selected(GTK_SOURCE_STYLE_SCHEME_PREVIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_style_scheme_preview_set_selected(NspGtkSourceStyleSchemePreview *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int selected;
  if ( GetArgs(stack,rhs,opt,T,&selected) == FAIL) return RET_BUG;
    gtk_source_style_scheme_preview_set_selected(GTK_SOURCE_STYLE_SCHEME_PREVIEW(self->obj),selected);
  return 0;
}

static NspMethods gtksourcestyleschemepreview_methods[] = {
  {"get_scheme",(nsp_method *) _wrap_gtk_source_style_scheme_preview_get_scheme},
  {"get_selected",(nsp_method *) _wrap_gtk_source_style_scheme_preview_get_selected},
  {"set_selected",(nsp_method *) _wrap_gtk_source_style_scheme_preview_set_selected},
  { NULL, NULL}
};

static NspMethods *gtksourcestyleschemepreview_get_methods(void) { return gtksourcestyleschemepreview_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcestyleschemepreview_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceTag ----------- */


#define  NspGtkSourceTag_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcetag.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceTag inherits from GtkTextTag 
 */

int nsp_type_gtksourcetag_id=0;
NspTypeGtkSourceTag *nsp_type_gtksourcetag=NULL;

/*
 * Type object for NspGtkSourceTag 
 * all the instance of NspTypeGtkSourceTag share the same id. 
 * nsp_type_gtksourcetag: is an instance of NspTypeGtkSourceTag 
 *    used for objects of NspGtkSourceTag type (i.e built with new_gtksourcetag) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceTag *new_type_gtksourcetag(type_mode mode)
{
  NspTypeGtkSourceTag *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcetag != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcetag;
    }
  if (( type =  malloc(sizeof(NspTypeGtkTextTag))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtktexttag(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcetag_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcetag_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcetag;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcetag */ 

  top->s_type =  (s_type_func *) nsp_gtksourcetag_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcetag_type_short_string;
  /* top->create = (create_func*) int_gtksourcetag_create;*/

  /* specific methods for gtksourcetag */

  type->init = (init_func *) init_gtksourcetag;

  /* 
   * NspGtkSourceTag interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcetag_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceTag called nsp_type_gtksourcetag
       */
      type->id =  nsp_type_gtksourcetag_id = nsp_new_type_id();
      nsp_type_gtksourcetag = type;
      if ( nsp_register_type(nsp_type_gtksourcetag) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcetag, GTK_SOURCE_TYPE_TAG);
      return ( mode == T_BASE ) ? type : new_type_gtksourcetag(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcetag_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceTag instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcetag(NspGtkSourceTag *Obj,NspTypeGtkSourceTag *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceTag 
 */

NspGtkSourceTag *new_gtksourcetag() 
{
  NspGtkSourceTag *loc;
  /* type must exists */
  nsp_type_gtksourcetag = new_type_gtksourcetag(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceTag)))== NULLGTKSOURCETAG) return loc;
  /* initialize object */
  if ( init_gtksourcetag(loc,nsp_type_gtksourcetag) == FAIL) return NULLGTKSOURCETAG;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceTag 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcetag_type_name[]="GtkSourceTag";
static char gtksourcetag_short_type_name[]="GtkSourceTag";

static char *nsp_gtksourcetag_type_as_string(void)
{
  return(gtksourcetag_type_name);
}

static char *nsp_gtksourcetag_type_short_string(NspObject *v)
{
  return(gtksourcetag_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceTag objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceTag   *nsp_gtksourcetag_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcetag_id)  == TRUE  ) return ((NspGtkSourceTag *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcetag));
  return NULL;
}

int IsGtkSourceTagObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcetag_id);
}

int IsGtkSourceTag(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcetag_id);
}

NspGtkSourceTag  *GetGtkSourceTagCopy(Stack stack, int i)
{
  if (  GetGtkSourceTag(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceTag  *GetGtkSourceTag(Stack stack, int i)
{
  NspGtkSourceTag *M;
  if (( M = nsp_gtksourcetag_object(NthObj(i))) == NULLGTKSOURCETAG)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceTag *gtksourcetag_copy(NspGtkSourceTag *self)
{
  /* return gtktexttag_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcetag);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcetag);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceTag
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_tag_new (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {string, t_end};
  char *name;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&name) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_tag_new(name))== NULL) return RET_BUG;

  nsp_type_gtksourcetag = new_type_gtksourcetag(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcetag);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static NspMethods *gtksourcetag_get_methods(void) { return NULL;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcetag_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceView ----------- */


#define  NspGtkSourceView_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourceview.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceView inherits from GtkTextView 
 * and implements GtkAccessible GtkAccessibleText GtkBuildable GtkConstraintTarget GtkScrollable
 */

int nsp_type_gtksourceview_id=0;
NspTypeGtkSourceView *nsp_type_gtksourceview=NULL;

/*
 * Type object for NspGtkSourceView 
 * all the instance of NspTypeGtkSourceView share the same id. 
 * nsp_type_gtksourceview: is an instance of NspTypeGtkSourceView 
 *    used for objects of NspGtkSourceView type (i.e built with new_gtksourceview) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceView *new_type_gtksourceview(type_mode mode)
{
  NspTypeGtkAccessible *t_gtkaccessible;
  NspTypeGtkAccessibleText *t_gtkaccessibletext;
  NspTypeGtkBuildable *t_gtkbuildable;
  NspTypeGtkConstraintTarget *t_gtkconstrainttarget;
  NspTypeGtkScrollable *t_gtkscrollable;
  NspTypeGtkSourceView *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourceview != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourceview;
    }
  if (( type =  malloc(sizeof(NspTypeGtkTextView))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtktextview(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourceview_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourceview_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourceview;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourceview */ 

  top->s_type =  (s_type_func *) nsp_gtksourceview_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourceview_type_short_string;
  /* top->create = (create_func*) int_gtksourceview_create;*/

  /* specific methods for gtksourceview */

  type->init = (init_func *) init_gtksourceview;

  /* 
   * NspGtkSourceView interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  t_gtkaccessible = new_type_gtkaccessible(T_DERIVED);
  type->interface = (NspTypeBase * ) t_gtkaccessible;
  t_gtkaccessibletext = new_type_gtkaccessibletext(T_DERIVED);
  type->interface->interface = (NspTypeBase * ) t_gtkaccessibletext;
  t_gtkbuildable = new_type_gtkbuildable(T_DERIVED);
  type->interface->interface->interface = (NspTypeBase * ) t_gtkbuildable;
  t_gtkconstrainttarget = new_type_gtkconstrainttarget(T_DERIVED);
  type->interface->interface->interface->interface = (NspTypeBase * ) t_gtkconstrainttarget;
  t_gtkscrollable = new_type_gtkscrollable(T_DERIVED);
  type->interface->interface->interface->interface->interface = (NspTypeBase * ) t_gtkscrollable;
  if ( nsp_type_gtksourceview_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceView called nsp_type_gtksourceview
       */
      type->id =  nsp_type_gtksourceview_id = nsp_new_type_id();
      nsp_type_gtksourceview = type;
      if ( nsp_register_type(nsp_type_gtksourceview) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourceview, GTK_SOURCE_TYPE_VIEW);
      return ( mode == T_BASE ) ? type : new_type_gtksourceview(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourceview_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceView instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourceview(NspGtkSourceView *Obj,NspTypeGtkSourceView *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceView 
 */

NspGtkSourceView *new_gtksourceview() 
{
  NspGtkSourceView *loc;
  /* type must exists */
  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceView)))== NULLGTKSOURCEVIEW) return loc;
  /* initialize object */
  if ( init_gtksourceview(loc,nsp_type_gtksourceview) == FAIL) return NULLGTKSOURCEVIEW;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceView 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourceview_type_name[]="GtkSourceView";
static char gtksourceview_short_type_name[]="GtkSourceView";

static char *nsp_gtksourceview_type_as_string(void)
{
  return(gtksourceview_type_name);
}

static char *nsp_gtksourceview_type_short_string(NspObject *v)
{
  return(gtksourceview_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceView objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceView   *nsp_gtksourceview_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourceview_id)  == TRUE  ) return ((NspGtkSourceView *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourceview));
  return NULL;
}

int IsGtkSourceViewObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourceview_id);
}

int IsGtkSourceView(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourceview_id);
}

NspGtkSourceView  *GetGtkSourceViewCopy(Stack stack, int i)
{
  if (  GetGtkSourceView(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceView  *GetGtkSourceView(Stack stack, int i)
{
  NspGtkSourceView *M;
  if (( M = nsp_gtksourceview_object(NthObj(i))) == NULLGTKSOURCEVIEW)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceView *gtksourceview_copy(NspGtkSourceView *self)
{
  /* return gtktextview_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceview);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourceview);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceView
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_view_new_with_buffer (Stack stack, int rhs, int opt, int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *buffer;
  GObject *ret; NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcebuffer, &buffer) == FAIL) return RET_BUG;
  if ((ret = (GObject *)gtk_source_view_new_with_buffer(GTK_SOURCE_BUFFER(buffer->obj)))== NULL) return RET_BUG;

  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int
_wrap_gtk_source_view_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_view_new())== NULL) return RET_BUG;

  nsp_type_gtksourceview = new_type_gtksourceview(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceview);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_annotations(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceAnnotations *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_annotations(GTK_SOURCE_VIEW(self->obj));
  nsp_type_gtksourceannotations = new_type_gtksourceannotations(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceannotations))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_auto_indent(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_auto_indent(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_background_pattern(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_background_pattern(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_completion(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceCompletion *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_completion(GTK_SOURCE_VIEW(self->obj));
  nsp_type_gtksourcecompletion = new_type_gtksourcecompletion(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcecompletion))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_enable_snippets(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_enable_snippets(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_gutter(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkTextWindowType window_type;
  NspObject *nsp_window_type = NULL, *nsp_ret;
  GtkSourceGutter *ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_window_type) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_TYPE_TEXT_WINDOW_TYPE, nsp_window_type, &window_type)== FAIL)
      return RET_BUG;
    ret =gtk_source_view_get_gutter(GTK_SOURCE_VIEW(self->obj),window_type);
  nsp_type_gtksourcegutter = new_type_gtksourcegutter(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcegutter))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_highlight_current_line(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_highlight_current_line(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_hover(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceHover *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_hover(GTK_SOURCE_VIEW(self->obj));
  nsp_type_gtksourcehover = new_type_gtksourcehover(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcehover))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_indent_on_tab(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_indent_on_tab(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_indent_width(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_indent_width(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_indenter(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceIndenter *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_indenter(GTK_SOURCE_VIEW(self->obj));
  nsp_type_gtksourceindenter = new_type_gtksourceindenter(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourceindenter))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_insert_spaces_instead_of_tabs(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_insert_spaces_instead_of_tabs(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_mark_attributes(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,s_int, t_end};
  char *category;
  int priority;
  GtkSourceMarkAttributes *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&category, &priority) == FAIL) return RET_BUG;
    ret =gtk_source_view_get_mark_attributes(GTK_SOURCE_VIEW(self->obj),category,&priority);
  nsp_type_gtksourcemarkattributes = new_type_gtksourcemarkattributes(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcemarkattributes))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_right_margin_position(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_right_margin_position(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_show_line_marks(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_show_line_marks(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_show_line_numbers(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_show_line_numbers(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_show_right_margin(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_show_right_margin(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_smart_backspace(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_smart_backspace(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_smart_home_end(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  gint ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_smart_home_end(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_space_drawer(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  GtkSourceSpaceDrawer *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_space_drawer(GTK_SOURCE_VIEW(self->obj));
  nsp_type_gtksourcespacedrawer = new_type_gtksourcespacedrawer(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcespacedrawer))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_view_get_tab_width(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_view_get_tab_width(GTK_SOURCE_VIEW(self->obj));
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_get_visual_column(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkTextIter *iter = NULL;
  NspObject *nsp_iter = NULL;
  int ret;
  if ( GetArgs(stack,rhs,opt,T,&nsp_iter) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_iter, GTK_TYPE_TEXT_ITER))
      iter = nspg_boxed_get(nsp_iter, GtkTextIter);
  else {
      Scierror( "Error: iter should be a GtkTextIter\n");
      return RET_BUG;
  }
    ret =gtk_source_view_get_visual_column(GTK_SOURCE_VIEW(self->obj),iter);
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_view_indent_lines(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_view_indent_lines(GTK_SOURCE_VIEW(self->obj),start,end);
  return 0;
}

static int _wrap_gtk_source_view_push_snippet(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check,obj, t_end};
  NspGObject *snippet;
  GtkTextIter *location = NULL;
  NspObject *nsp_location = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourcesnippet, &snippet, &nsp_location) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_location, GTK_TYPE_TEXT_ITER))
      location = nspg_boxed_get(nsp_location, GtkTextIter);
  else {
      Scierror( "Error: location should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_view_push_snippet(GTK_SOURCE_VIEW(self->obj),GTK_SOURCE_SNIPPET(snippet->obj),location);
  return 0;
}

static int _wrap_gtk_source_view_set_auto_indent(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enable;
  if ( GetArgs(stack,rhs,opt,T,&enable) == FAIL) return RET_BUG;
    gtk_source_view_set_auto_indent(GTK_SOURCE_VIEW(self->obj),enable);
  return 0;
}

static int _wrap_gtk_source_view_set_background_pattern(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceBackgroundPatternType background_pattern;
  NspObject *nsp_background_pattern = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_background_pattern) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_BACKGROUND_PATTERN_TYPE, nsp_background_pattern, &background_pattern)== FAIL)
      return RET_BUG;
    gtk_source_view_set_background_pattern(GTK_SOURCE_VIEW(self->obj),background_pattern);
  return 0;
}

static int _wrap_gtk_source_view_set_enable_snippets(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enable_snippets;
  if ( GetArgs(stack,rhs,opt,T,&enable_snippets) == FAIL) return RET_BUG;
    gtk_source_view_set_enable_snippets(GTK_SOURCE_VIEW(self->obj),enable_snippets);
  return 0;
}

static int _wrap_gtk_source_view_set_highlight_current_line(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int highlight;
  if ( GetArgs(stack,rhs,opt,T,&highlight) == FAIL) return RET_BUG;
    gtk_source_view_set_highlight_current_line(GTK_SOURCE_VIEW(self->obj),highlight);
  return 0;
}

static int _wrap_gtk_source_view_set_indent_on_tab(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enable;
  if ( GetArgs(stack,rhs,opt,T,&enable) == FAIL) return RET_BUG;
    gtk_source_view_set_indent_on_tab(GTK_SOURCE_VIEW(self->obj),enable);
  return 0;
}

static int _wrap_gtk_source_view_set_indent_width(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gtk_source_view_set_indent_width(GTK_SOURCE_VIEW(self->obj),width);
  return 0;
}

static int _wrap_gtk_source_view_set_indenter(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj_check, t_end};
  NspGObject *indenter;
  if ( GetArgs(stack,rhs,opt,T,&nsp_type_gtksourceindenter, &indenter) == FAIL) return RET_BUG;
    gtk_source_view_set_indenter(GTK_SOURCE_VIEW(self->obj),GTK_SOURCE_INDENTER(indenter->obj));
  return 0;
}

static int _wrap_gtk_source_view_set_insert_spaces_instead_of_tabs(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int enable;
  if ( GetArgs(stack,rhs,opt,T,&enable) == FAIL) return RET_BUG;
    gtk_source_view_set_insert_spaces_instead_of_tabs(GTK_SOURCE_VIEW(self->obj),enable);
  return 0;
}

static int _wrap_gtk_source_view_set_mark_attributes(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string,obj_check,s_int, t_end};
  char *category;
  NspGObject *attributes;
  int priority;
  if ( GetArgs(stack,rhs,opt,T,&category, &nsp_type_gtksourcemarkattributes, &attributes, &priority) == FAIL) return RET_BUG;
    gtk_source_view_set_mark_attributes(GTK_SOURCE_VIEW(self->obj),category,GTK_SOURCE_MARK_ATTRIBUTES(attributes->obj),priority);
  return 0;
}

static int _wrap_gtk_source_view_set_right_margin_position(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int pos;
  if ( GetArgs(stack,rhs,opt,T,&pos) == FAIL) return RET_BUG;
    gtk_source_view_set_right_margin_position(GTK_SOURCE_VIEW(self->obj),pos);
  return 0;
}

static int _wrap_gtk_source_view_set_show_line_marks(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int show;
  if ( GetArgs(stack,rhs,opt,T,&show) == FAIL) return RET_BUG;
    gtk_source_view_set_show_line_marks(GTK_SOURCE_VIEW(self->obj),show);
  return 0;
}

static int _wrap_gtk_source_view_set_show_line_numbers(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int show;
  if ( GetArgs(stack,rhs,opt,T,&show) == FAIL) return RET_BUG;
    gtk_source_view_set_show_line_numbers(GTK_SOURCE_VIEW(self->obj),show);
  return 0;
}

static int _wrap_gtk_source_view_set_show_right_margin(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int show;
  if ( GetArgs(stack,rhs,opt,T,&show) == FAIL) return RET_BUG;
    gtk_source_view_set_show_right_margin(GTK_SOURCE_VIEW(self->obj),show);
  return 0;
}

static int _wrap_gtk_source_view_set_smart_backspace(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_bool, t_end};
  int smart_backspace;
  if ( GetArgs(stack,rhs,opt,T,&smart_backspace) == FAIL) return RET_BUG;
    gtk_source_view_set_smart_backspace(GTK_SOURCE_VIEW(self->obj),smart_backspace);
  return 0;
}

static int _wrap_gtk_source_view_set_smart_home_end(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj, t_end};
  GtkSourceSmartHomeEndType smart_home_end;
  NspObject *nsp_smart_home_end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_smart_home_end) == FAIL) return RET_BUG;
  if (nspg_enum_get_value(GTK_SOURCE_TYPE_SMART_HOME_END_TYPE, nsp_smart_home_end, &smart_home_end)== FAIL)
      return RET_BUG;
    gtk_source_view_set_smart_home_end(GTK_SOURCE_VIEW(self->obj),smart_home_end);
  return 0;
}

static int _wrap_gtk_source_view_set_tab_width(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {s_int, t_end};
  int width;
  if ( GetArgs(stack,rhs,opt,T,&width) == FAIL) return RET_BUG;
    gtk_source_view_set_tab_width(GTK_SOURCE_VIEW(self->obj),width);
  return 0;
}

static int _wrap_gtk_source_view_unindent_lines(NspGtkSourceView *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {obj,obj, t_end};
  GtkTextIter *start = NULL, *end = NULL;
  NspObject *nsp_start = NULL, *nsp_end = NULL;
  if ( GetArgs(stack,rhs,opt,T,&nsp_start, &nsp_end) == FAIL) return RET_BUG;
  if (nspg_boxed_check(nsp_start, GTK_TYPE_TEXT_ITER))
      start = nspg_boxed_get(nsp_start, GtkTextIter);
  else {
      Scierror( "Error: start should be a GtkTextIter\n");
      return RET_BUG;
  }
  if (nspg_boxed_check(nsp_end, GTK_TYPE_TEXT_ITER))
      end = nspg_boxed_get(nsp_end, GtkTextIter);
  else {
      Scierror( "Error: end should be a GtkTextIter\n");
      return RET_BUG;
  }
    gtk_source_view_unindent_lines(GTK_SOURCE_VIEW(self->obj),start,end);
  return 0;
}

static NspMethods gtksourceview_methods[] = {
  {"get_annotations",(nsp_method *) _wrap_gtk_source_view_get_annotations},
  {"get_auto_indent",(nsp_method *) _wrap_gtk_source_view_get_auto_indent},
  {"get_background_pattern",(nsp_method *) _wrap_gtk_source_view_get_background_pattern},
  {"get_completion",(nsp_method *) _wrap_gtk_source_view_get_completion},
  {"get_enable_snippets",(nsp_method *) _wrap_gtk_source_view_get_enable_snippets},
  {"get_gutter",(nsp_method *) _wrap_gtk_source_view_get_gutter},
  {"get_highlight_current_line",(nsp_method *) _wrap_gtk_source_view_get_highlight_current_line},
  {"get_hover",(nsp_method *) _wrap_gtk_source_view_get_hover},
  {"get_indent_on_tab",(nsp_method *) _wrap_gtk_source_view_get_indent_on_tab},
  {"get_indent_width",(nsp_method *) _wrap_gtk_source_view_get_indent_width},
  {"get_indenter",(nsp_method *) _wrap_gtk_source_view_get_indenter},
  {"get_insert_spaces_instead_of_tabs",(nsp_method *) _wrap_gtk_source_view_get_insert_spaces_instead_of_tabs},
  {"get_mark_attributes",(nsp_method *) _wrap_gtk_source_view_get_mark_attributes},
  {"get_right_margin_position",(nsp_method *) _wrap_gtk_source_view_get_right_margin_position},
  {"get_show_line_marks",(nsp_method *) _wrap_gtk_source_view_get_show_line_marks},
  {"get_show_line_numbers",(nsp_method *) _wrap_gtk_source_view_get_show_line_numbers},
  {"get_show_right_margin",(nsp_method *) _wrap_gtk_source_view_get_show_right_margin},
  {"get_smart_backspace",(nsp_method *) _wrap_gtk_source_view_get_smart_backspace},
  {"get_smart_home_end",(nsp_method *) _wrap_gtk_source_view_get_smart_home_end},
  {"get_space_drawer",(nsp_method *) _wrap_gtk_source_view_get_space_drawer},
  {"get_tab_width",(nsp_method *) _wrap_gtk_source_view_get_tab_width},
  {"get_visual_column",(nsp_method *) _wrap_gtk_source_view_get_visual_column},
  {"indent_lines",(nsp_method *) _wrap_gtk_source_view_indent_lines},
  {"push_snippet",(nsp_method *) _wrap_gtk_source_view_push_snippet},
  {"set_auto_indent",(nsp_method *) _wrap_gtk_source_view_set_auto_indent},
  {"set_background_pattern",(nsp_method *) _wrap_gtk_source_view_set_background_pattern},
  {"set_enable_snippets",(nsp_method *) _wrap_gtk_source_view_set_enable_snippets},
  {"set_highlight_current_line",(nsp_method *) _wrap_gtk_source_view_set_highlight_current_line},
  {"set_indent_on_tab",(nsp_method *) _wrap_gtk_source_view_set_indent_on_tab},
  {"set_indent_width",(nsp_method *) _wrap_gtk_source_view_set_indent_width},
  {"set_indenter",(nsp_method *) _wrap_gtk_source_view_set_indenter},
  {"set_insert_spaces_instead_of_tabs",(nsp_method *) _wrap_gtk_source_view_set_insert_spaces_instead_of_tabs},
  {"set_mark_attributes",(nsp_method *) _wrap_gtk_source_view_set_mark_attributes},
  {"set_right_margin_position",(nsp_method *) _wrap_gtk_source_view_set_right_margin_position},
  {"set_show_line_marks",(nsp_method *) _wrap_gtk_source_view_set_show_line_marks},
  {"set_show_line_numbers",(nsp_method *) _wrap_gtk_source_view_set_show_line_numbers},
  {"set_show_right_margin",(nsp_method *) _wrap_gtk_source_view_set_show_right_margin},
  {"set_smart_backspace",(nsp_method *) _wrap_gtk_source_view_set_smart_backspace},
  {"set_smart_home_end",(nsp_method *) _wrap_gtk_source_view_set_smart_home_end},
  {"set_tab_width",(nsp_method *) _wrap_gtk_source_view_set_tab_width},
  {"unindent_lines",(nsp_method *) _wrap_gtk_source_view_unindent_lines},
  { NULL, NULL}
};

static NspMethods *gtksourceview_get_methods(void) { return gtksourceview_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourceview_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;


/* -----------NspGtkSourceVimIMContext ----------- */


#define  NspGtkSourceVimIMContext_Private 
#include <nsp/objects.h>
#include <nsp/gtk/gtksourcevimimcontext.h>
#include <nsp/interf.h>
#include <nsp/nspthreads.h>

/* 
 * NspGtkSourceVimIMContext inherits from GtkIMContext 
 */

int nsp_type_gtksourcevimimcontext_id=0;
NspTypeGtkSourceVimIMContext *nsp_type_gtksourcevimimcontext=NULL;

/*
 * Type object for NspGtkSourceVimIMContext 
 * all the instance of NspTypeGtkSourceVimIMContext share the same id. 
 * nsp_type_gtksourcevimimcontext: is an instance of NspTypeGtkSourceVimIMContext 
 *    used for objects of NspGtkSourceVimIMContext type (i.e built with new_gtksourcevimimcontext) 
 * other instances are used for derived classes 
 */
NspTypeGtkSourceVimIMContext *new_type_gtksourcevimimcontext(type_mode mode)
{
  NspTypeGtkSourceVimIMContext *type= NULL;
  NspTypeObject *top;
  if (  nsp_type_gtksourcevimimcontext != 0 && mode == T_BASE )
    {
      /* initialization performed and T_BASE requested */
      return nsp_type_gtksourcevimimcontext;
    }
  if (( type =  malloc(sizeof(NspTypeGtkIMContext))) == NULL) return NULL;
  type->interface = NULL;
  type->surtype = (NspTypeBase *) new_type_gtkimcontext(T_DERIVED);
  if ( type->surtype == NULL) return NULL;
  type->attrs = gtksourcevimimcontext_attrs;
  type->get_attrs = (attrs_func *) int_get_attribute;
  type->set_attrs = (attrs_func *) int_set_attribute;
  type->methods = gtksourcevimimcontext_get_methods;
  type->gtk_methods = TRUE;
  type->new = (new_func *) new_gtksourcevimimcontext;


  top = NSP_TYPE_OBJECT(type->surtype);
  while ( top->surtype != NULL ) top= NSP_TYPE_OBJECT(top->surtype);

  /* object methods redefined for gtksourcevimimcontext */ 

  top->s_type =  (s_type_func *) nsp_gtksourcevimimcontext_type_as_string;
  top->sh_type = (sh_type_func *) nsp_gtksourcevimimcontext_type_short_string;
  /* top->create = (create_func*) int_gtksourcevimimcontext_create;*/

  /* specific methods for gtksourcevimimcontext */

  type->init = (init_func *) init_gtksourcevimimcontext;

  /* 
   * NspGtkSourceVimIMContext interfaces can be added here 
   * type->interface = (NspTypeBase *) new_type_b();
   * type->interface->interface = (NspTypeBase *) new_type_C()
   * ....
   */
  if ( nsp_type_gtksourcevimimcontext_id == 0 ) 
    {
      /* 
       * the first time we get here we initialize the type id and
       * an instance of NspTypeGtkSourceVimIMContext called nsp_type_gtksourcevimimcontext
       */
      type->id =  nsp_type_gtksourcevimimcontext_id = nsp_new_type_id();
      nsp_type_gtksourcevimimcontext = type;
      if ( nsp_register_type(nsp_type_gtksourcevimimcontext) == FALSE) return NULL;
      /* add a ref to nsp_type in the gtype */
      register_nsp_type_in_gtype((NspTypeBase *)nsp_type_gtksourcevimimcontext, GTK_SOURCE_TYPE_VIM_IM_CONTEXT);
      return ( mode == T_BASE ) ? type : new_type_gtksourcevimimcontext(mode);
    }
  else 
    {
      type->id = nsp_type_gtksourcevimimcontext_id;
      return type;
    }
}

/*
 * initialize NspGtkSourceVimIMContext instances 
 * locally and by calling initializer on parent class 
 */

static int init_gtksourcevimimcontext(NspGtkSourceVimIMContext *Obj,NspTypeGtkSourceVimIMContext *type)
{
  /* initialize the surtype */ 
  if ( type->surtype->init(&Obj->father,type->surtype) == FAIL) return FAIL;
  Obj->type = type;
  NSP_OBJECT(Obj)->basetype = (NspTypeBase *)type;
  /* specific */
 return OK;
}

/*
 * new instance of NspGtkSourceVimIMContext 
 */

NspGtkSourceVimIMContext *new_gtksourcevimimcontext() 
{
  NspGtkSourceVimIMContext *loc;
  /* type must exists */
  nsp_type_gtksourcevimimcontext = new_type_gtksourcevimimcontext(T_BASE);
  if ( (loc = malloc(sizeof(NspGtkSourceVimIMContext)))== NULLGTKSOURCEVIMIMCONTEXT) return loc;
  /* initialize object */
  if ( init_gtksourcevimimcontext(loc,nsp_type_gtksourcevimimcontext) == FAIL) return NULLGTKSOURCEVIMIMCONTEXT;
  return loc;
}

/*----------------------------------------------
 * Object method redefined for NspGtkSourceVimIMContext 
 *-----------------------------------------------*/
/*
 * type as string 
 */

static char gtksourcevimimcontext_type_name[]="GtkSourceVimIMContext";
static char gtksourcevimimcontext_short_type_name[]="GtkSourceVimIMContext";

static char *nsp_gtksourcevimimcontext_type_as_string(void)
{
  return(gtksourcevimimcontext_type_name);
}

static char *nsp_gtksourcevimimcontext_type_short_string(NspObject *v)
{
  return(gtksourcevimimcontext_short_type_name);
}

/*-----------------------------------------------------
 * a set of functions used when writing interfaces 
 * for NspGtkSourceVimIMContext objects 
 * Note that some of these functions could become MACROS
 *-----------------------------------------------------*/

NspGtkSourceVimIMContext   *nsp_gtksourcevimimcontext_object(NspObject *O)
{
  /* Follow pointer */
  HOBJ_GET_OBJECT(O,NULL);
  /* Check type */
  if ( check_cast (O,nsp_type_gtksourcevimimcontext_id)  == TRUE  ) return ((NspGtkSourceVimIMContext *) O);
  else 
    Scierror("Error:	Argument should be a %s\n",type_get_name(nsp_type_gtksourcevimimcontext));
  return NULL;
}

int IsGtkSourceVimIMContextObj(Stack stack, int i)
{
  return nsp_object_type(NthObj(i),nsp_type_gtksourcevimimcontext_id);
}

int IsGtkSourceVimIMContext(NspObject *O)
{
  return nsp_object_type(O,nsp_type_gtksourcevimimcontext_id);
}

NspGtkSourceVimIMContext  *GetGtkSourceVimIMContextCopy(Stack stack, int i)
{
  if (  GetGtkSourceVimIMContext(stack,i) == NULL ) return NULL;
  return MaybeObjCopy(&NthObj(i));
}

NspGtkSourceVimIMContext  *GetGtkSourceVimIMContext(Stack stack, int i)
{
  NspGtkSourceVimIMContext *M;
  if (( M = nsp_gtksourcevimimcontext_object(NthObj(i))) == NULLGTKSOURCEVIMIMCONTEXT)
     ArgMessage(stack,i);
  return M;
}

/*
 * copy for gobject derived class  
 */

NspGtkSourceVimIMContext *gtksourcevimimcontext_copy(NspGtkSourceVimIMContext *self)
{
  /* return gtkimcontext_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcevimimcontext);*/
  return gobject_create(NVOID,((NspGObject *) self)->obj,(NspTypeBase *) nsp_type_gtksourcevimimcontext);
}

/*-------------------------------------------------------------------
 * wrappers for the GtkSourceVimIMContext
 * i.e functions at Nsp level 
 *-------------------------------------------------------------------*/
/*-------------------------------------------
 * Methods
 *-------------------------------------------*/
static int
_wrap_gtk_source_vim_im_context_new (Stack stack, int rhs, int opt, int lhs)
{
  GObject *ret; NspObject *nsp_ret;
  CheckRhs(0,0);
  if ((ret = (GObject *)gtk_source_vim_im_context_new())== NULL) return RET_BUG;

  nsp_type_gtksourcevimimcontext = new_type_gtksourcevimimcontext(T_BASE);
  nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcevimimcontext);
  if ( nsp_ret == NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

static int _wrap_gtk_source_vim_im_context_execute_command(NspGtkSourceVimIMContext *self,Stack stack,int rhs,int opt,int lhs)
{
  int_types T[] = {string, t_end};
  char *command;
  if ( GetArgs(stack,rhs,opt,T,&command) == FAIL) return RET_BUG;
    gtk_source_vim_im_context_execute_command(GTK_SOURCE_VIM_IM_CONTEXT(self->obj),command);
  return 0;
}

static int _wrap_gtk_source_vim_im_context_get_command_bar_text(NspGtkSourceVimIMContext *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_vim_im_context_get_command_bar_text(GTK_SOURCE_VIM_IM_CONTEXT(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static int _wrap_gtk_source_vim_im_context_get_command_text(NspGtkSourceVimIMContext *self,Stack stack,int rhs,int opt,int lhs)
{
  const gchar *ret;
  CheckRhs(0,0);
    ret =gtk_source_vim_im_context_get_command_text(GTK_SOURCE_VIM_IM_CONTEXT(self->obj));
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  return 1;
}

static NspMethods gtksourcevimimcontext_methods[] = {
  {"execute_command",(nsp_method *) _wrap_gtk_source_vim_im_context_execute_command},
  {"get_command_bar_text",(nsp_method *) _wrap_gtk_source_vim_im_context_get_command_bar_text},
  {"get_command_text",(nsp_method *) _wrap_gtk_source_vim_im_context_get_command_text},
  { NULL, NULL}
};

static NspMethods *gtksourcevimimcontext_get_methods(void) { return gtksourcevimimcontext_methods;};
/*-------------------------------------------
 * Attributes
 *-------------------------------------------*/

static AttrTab gtksourcevimimcontext_attrs[]={{NULL,NULL,NULL,NULL,NULL}} ;

/*-------------------------------------------
 * functions 
 *-------------------------------------------*/
int _wrap_gtk_source_completion_fuzzy_highlight(Stack stack, int rhs, int opt, int lhs) /* gtk_source_completion_fuzzy_highlight */
{
  int_types T[] = {string,string, t_end};
  char *haystack, *casefold_query;
  PangoAttrList *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&haystack, &casefold_query) == FAIL) return RET_BUG;
    ret =gtk_source_completion_fuzzy_highlight(haystack,casefold_query);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,PANGO_TYPE_ATTR_LIST, ret, FALSE, TRUE,
                                             (NspTypeBase *) nsp_type_pangoattrlist))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

#line 78 "codegen-4.0/gtksource.override"
#line 79 "codegen-4.0/gtksource-gen.override"
static int
_wrap_gtk_source_completion_fuzzy_match(Stack stack,int rhs,int opt,int lhs)
{
  /* generated by gir2defs.py (out parameters) */
  int_types T[] = {string,string, t_end};
  char *p_haystack;
  char *p_casefold_needle;
  guint p_priority = 0;
  gboolean ret;
  CheckLhs(0,2);
  if ( GetArgs(stack,rhs,opt,T,&p_haystack, &p_casefold_needle) == FAIL) return RET_BUG;
  ret = gtk_source_completion_fuzzy_match(p_haystack, p_casefold_needle, &p_priority);
  if ( nsp_move_boolean(stack,1,ret) == FAIL) return RET_BUG;
  if ( lhs >= 2 )
    {
    if ( nsp_move_double(stack,2,(double) p_priority) == FAIL) return RET_BUG;
    }
  return Max(lhs,1);
}

#line 15869 "gtksource.c"


int _wrap_gtk_source_language_manager_get_default(Stack stack, int rhs, int opt, int lhs) /* gtk_source_language_manager_get_default */
{
  GtkSourceLanguageManager *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_language_manager_get_default();
  nsp_type_gtksourcelanguagemanager = new_type_gtksourcelanguagemanager(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcelanguagemanager))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_snippet_manager_get_default(Stack stack, int rhs, int opt, int lhs) /* gtk_source_snippet_manager_get_default */
{
  GtkSourceSnippetManager *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_snippet_manager_get_default();
  nsp_type_gtksourcesnippetmanager = new_type_gtksourcesnippetmanager(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcesnippetmanager))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_style_scheme_manager_get_default(Stack stack, int rhs, int opt, int lhs) /* gtk_source_style_scheme_manager_get_default */
{
  GtkSourceStyleSchemeManager *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_style_scheme_manager_get_default();
  nsp_type_gtksourcestyleschememanager = new_type_gtksourcestyleschememanager(T_BASE);
  if ((nsp_ret = (NspObject *) nspgobject_new_with_possible_type(NVOID,(GObject *)ret,(NspTypeBase *) nsp_type_gtksourcestyleschememanager))== NULL) return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_encoding_get_all(Stack stack, int rhs, int opt, int lhs) /* gtk_source_encoding_get_all */
{
  GSList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gtk_source_encoding_get_all();
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

int _wrap_gtk_source_encoding_get_current(Stack stack, int rhs, int opt, int lhs) /* gtk_source_encoding_get_current */
{
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_encoding_get_current();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_encoding_get_default_candidates(Stack stack, int rhs, int opt, int lhs) /* gtk_source_encoding_get_default_candidates */
{
  GSList *ret, *tmp;
  NspList *nsp_list;
  CheckRhs(0,0);
    ret =gtk_source_encoding_get_default_candidates();
  NSP_LIST_FROM_GLIST(ret,nspgobject_new("lel",(GObject *)tmp->data),g_slist_free);

}

int _wrap_gtk_source_encoding_get_from_charset(Stack stack, int rhs, int opt, int lhs) /* gtk_source_encoding_get_from_charset */
{
  int_types T[] = {string, t_end};
  char *charset;
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  if ( GetArgs(stack,rhs,opt,T,&charset) == FAIL) return RET_BUG;
    ret =gtk_source_encoding_get_from_charset(charset);
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_encoding_get_utf8(Stack stack, int rhs, int opt, int lhs) /* gtk_source_encoding_get_utf8 */
{
  const GtkSourceEncoding *ret;
  NspObject *nsp_ret;
  CheckRhs(0,0);
    ret =gtk_source_encoding_get_utf8();
  if ((nsp_ret = (NspObject *) gboxed_create(NVOID,GTK_SOURCE_TYPE_ENCODING, (gpointer) ret, TRUE, TRUE,
                                             (NspTypeBase *) nsp_type_gtksourceencoding))== NULL)
    return RET_BUG;
  MoveObj(stack,1,nsp_ret);
  return 1;
}

int _wrap_gtk_source_check_version(Stack stack, int rhs, int opt, int lhs) /* gtk_source_check_version */
{
  int_types T[] = {s_int,s_int,s_int, t_end};
  int major, minor, micro, ret;
  if ( GetArgs(stack,rhs,opt,T,&major, &minor, &micro) == FAIL) return RET_BUG;
    ret =gtk_source_check_version(major,minor,micro);
  if ( nsp_move_boolean(stack,1,ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gtk_source_finalize(Stack stack, int rhs, int opt, int lhs) /* gtk_source_finalize */
{
  CheckRhs(0,0);
    gtk_source_finalize();
  return 0;
}

int _wrap_gtk_source_get_major_version(Stack stack, int rhs, int opt, int lhs) /* gtk_source_get_major_version */
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_get_major_version();
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gtk_source_get_micro_version(Stack stack, int rhs, int opt, int lhs) /* gtk_source_get_micro_version */
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_get_micro_version();
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gtk_source_get_minor_version(Stack stack, int rhs, int opt, int lhs) /* gtk_source_get_minor_version */
{
  int ret;
  CheckRhs(0,0);
    ret =gtk_source_get_minor_version();
  if ( nsp_move_double(stack,1,(double) ret)==FAIL) return RET_BUG;
  return 1;
}

int _wrap_gtk_source_init(Stack stack, int rhs, int opt, int lhs) /* gtk_source_init */
{
  CheckRhs(0,0);
    gtk_source_init();
  return 0;
}

int _wrap_gtk_source_scheduler_remove(Stack stack, int rhs, int opt, int lhs) /* gtk_source_scheduler_remove */
{
  int_types T[] = {s_int, t_end};
  int handler_id;
  if ( GetArgs(stack,rhs,opt,T,&handler_id) == FAIL) return RET_BUG;
    gtk_source_scheduler_remove(handler_id);
  return 0;
}

int _wrap_gtk_source_utils_escape_search_text(Stack stack, int rhs, int opt, int lhs) /* gtk_source_utils_escape_search_text */
{
  int_types T[] = {string, t_end};
  char *text;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
    ret =gtk_source_utils_escape_search_text(text);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

int _wrap_gtk_source_utils_unescape_search_text(Stack stack, int rhs, int opt, int lhs) /* gtk_source_utils_unescape_search_text */
{
  int_types T[] = {string, t_end};
  char *text;
  gchar *ret;
  if ( GetArgs(stack,rhs,opt,T,&text) == FAIL) return RET_BUG;
    ret =gtk_source_utils_unescape_search_text(text);
  if ( nsp_move_string(stack,1,(ret) ? ret: "",-1)== FAIL) return RET_BUG;
  g_free(ret);
  return 1;
}

/*----------------------------------------------------
 * Interface 
 * i.e a set of function which are accessible at nsp level
 *----------------------------------------------------*/

static OpTab gtksource_func[]={
  { "gtk_source_annotation_new", _wrap_gtk_source_annotation_new},
  { "gtksourceannotation_new", _wrap_gtk_source_annotation_new},
  { "gtk_source_annotation_provider_new", _wrap_gtk_source_annotation_provider_new},
  { "gtksourceannotationprovider_new", _wrap_gtk_source_annotation_provider_new},
  { "gtk_source_buffer_new", _wrap_gtk_source_buffer_new},
  { "gtksourcebuffer_new", _wrap_gtk_source_buffer_new},
  { "gtk_source_buffer_new_with_language", _wrap_gtk_source_buffer_new_with_language},
  { "gtk_source_completion_snippets_new", _wrap_gtk_source_completion_snippets_new},
  { "gtksourcecompletionsnippets_new", _wrap_gtk_source_completion_snippets_new},
  { "gtk_source_completion_words_new", _wrap_gtk_source_completion_words_new},
  { "gtksourcecompletionwords_new", _wrap_gtk_source_completion_words_new},
  { "gtk_source_file_new", _wrap_gtk_source_file_new},
  { "gtksourcefile_new", _wrap_gtk_source_file_new},
  { "gtk_source_file_loader_new", _wrap_gtk_source_file_loader_new},
  { "gtksourcefileloader_new", _wrap_gtk_source_file_loader_new},
  { "gtk_source_file_loader_new_from_stream", _wrap_gtk_source_file_loader_new_from_stream},
  { "gtk_source_file_saver_new", _wrap_gtk_source_file_saver_new},
  { "gtksourcefilesaver_new", _wrap_gtk_source_file_saver_new},
  { "gtk_source_file_saver_new_with_target", _wrap_gtk_source_file_saver_new_with_target},
  { "gtk_source_gutter_renderer_pixbuf_new", _wrap_gtk_source_gutter_renderer_pixbuf_new},
  { "gtksourcegutterrendererpixbuf_new", _wrap_gtk_source_gutter_renderer_pixbuf_new},
  { "gtk_source_gutter_renderer_text_new", _wrap_gtk_source_gutter_renderer_text_new},
  { "gtksourcegutterrenderertext_new", _wrap_gtk_source_gutter_renderer_text_new},
  { "gtk_source_language_manager_new", _wrap_gtk_source_language_manager_new},
  { "gtksourcelanguagemanager_new", _wrap_gtk_source_language_manager_new},
  { "gtk_source_map_new", _wrap_gtk_source_map_new},
  { "gtksourcemap_new", _wrap_gtk_source_map_new},
  { "gtk_source_mark_new", _wrap_gtk_source_mark_new},
  { "gtksourcemark_new", _wrap_gtk_source_mark_new},
  { "gtk_source_mark_attributes_new", _wrap_gtk_source_mark_attributes_new},
  { "gtksourcemarkattributes_new", _wrap_gtk_source_mark_attributes_new},
  { "gtk_source_print_compositor_new", _wrap_gtk_source_print_compositor_new},
  { "gtksourceprintcompositor_new", _wrap_gtk_source_print_compositor_new},
  { "gtk_source_print_compositor_new_from_view", _wrap_gtk_source_print_compositor_new_from_view},
  { "gtk_source_region_new", _wrap_gtk_source_region_new},
  { "gtksourceregion_new", _wrap_gtk_source_region_new},
  { "gtk_source_search_context_new", _wrap_gtk_source_search_context_new},
  { "gtksourcesearchcontext_new", _wrap_gtk_source_search_context_new},
  { "gtk_source_search_settings_new", _wrap_gtk_source_search_settings_new},
  { "gtksourcesearchsettings_new", _wrap_gtk_source_search_settings_new},
  { "gtk_source_snippet_new", _wrap_gtk_source_snippet_new},
  { "gtksourcesnippet_new", _wrap_gtk_source_snippet_new},
  { "gtk_source_snippet_new_parsed", _wrap_gtk_source_snippet_new_parsed},
  { "gtk_source_snippet_chunk_new", _wrap_gtk_source_snippet_chunk_new},
  { "gtksourcesnippetchunk_new", _wrap_gtk_source_snippet_chunk_new},
  { "gtk_source_snippet_context_new", _wrap_gtk_source_snippet_context_new},
  { "gtksourcesnippetcontext_new", _wrap_gtk_source_snippet_context_new},
  { "gtk_source_space_drawer_new", _wrap_gtk_source_space_drawer_new},
  { "gtksourcespacedrawer_new", _wrap_gtk_source_space_drawer_new},
  { "gtk_source_style_scheme_chooser_button_new", _wrap_gtk_source_style_scheme_chooser_button_new},
  { "gtksourcestyleschemechooserbutton_new", _wrap_gtk_source_style_scheme_chooser_button_new},
  { "gtk_source_style_scheme_chooser_widget_new", _wrap_gtk_source_style_scheme_chooser_widget_new},
  { "gtksourcestyleschemechooserwidget_new", _wrap_gtk_source_style_scheme_chooser_widget_new},
  { "gtk_source_style_scheme_manager_new", _wrap_gtk_source_style_scheme_manager_new},
  { "gtksourcestyleschememanager_new", _wrap_gtk_source_style_scheme_manager_new},
  { "gtk_source_style_scheme_preview_new", _wrap_gtk_source_style_scheme_preview_new},
  { "gtksourcestyleschemepreview_new", _wrap_gtk_source_style_scheme_preview_new},
  { "gtk_source_tag_new", _wrap_gtk_source_tag_new},
  { "gtksourcetag_new", _wrap_gtk_source_tag_new},
  { "gtk_source_view_new", _wrap_gtk_source_view_new},
  { "gtksourceview_new", _wrap_gtk_source_view_new},
  { "gtk_source_view_new_with_buffer", _wrap_gtk_source_view_new_with_buffer},
  { "gtk_source_vim_im_context_new", _wrap_gtk_source_vim_im_context_new},
  { "gtksourcevimimcontext_new", _wrap_gtk_source_vim_im_context_new},
  { "gtk_source_completion_fuzzy_highlight", _wrap_gtk_source_completion_fuzzy_highlight},
  { "gtk_source_completion_fuzzy_match", _wrap_gtk_source_completion_fuzzy_match},
  { "gtk_source_language_manager_get_default", _wrap_gtk_source_language_manager_get_default},
  { "gtk_source_snippet_manager_get_default", _wrap_gtk_source_snippet_manager_get_default},
  { "gtk_source_style_scheme_manager_get_default", _wrap_gtk_source_style_scheme_manager_get_default},
  { "gtk_source_encoding_get_all", _wrap_gtk_source_encoding_get_all},
  { "gtk_source_encoding_get_current", _wrap_gtk_source_encoding_get_current},
  { "gtk_source_encoding_get_default_candidates", _wrap_gtk_source_encoding_get_default_candidates},
  { "gtk_source_encoding_get_from_charset", _wrap_gtk_source_encoding_get_from_charset},
  { "gtk_source_encoding_get_utf8", _wrap_gtk_source_encoding_get_utf8},
  { "gtk_source_check_version", _wrap_gtk_source_check_version},
  { "gtk_source_finalize", _wrap_gtk_source_finalize},
  { "gtk_source_get_major_version", _wrap_gtk_source_get_major_version},
  { "gtk_source_get_micro_version", _wrap_gtk_source_get_micro_version},
  { "gtk_source_get_minor_version", _wrap_gtk_source_get_minor_version},
  { "gtk_source_init", _wrap_gtk_source_init},
  { "gtk_source_scheduler_remove", _wrap_gtk_source_scheduler_remove},
  { "gtk_source_utils_escape_search_text", _wrap_gtk_source_utils_escape_search_text},
  { "gtk_source_utils_unescape_search_text", _wrap_gtk_source_utils_unescape_search_text},
  { NULL, NULL}
};

/* call ith function in the gtksource interface */

int gtksource_Interf(int i, Stack stack, int rhs, int opt, int lhs)
{
  return (*(gtksource_func[i].fonc))(stack,rhs,opt,lhs);
}

/* used to walk through the interface table 
    (for adding or removing functions) */

void gtksource_Interf_Info(int i, char **fname, function ( **f))
{
  *fname = gtksource_func[i].name;
  *f = gtksource_func[i].fonc;
}

/* ----------- enums and flags ----------- */

void
gtksource_add_constants(NspObject *module, const gchar *strip_prefix)
{
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_ANNOTATION_STYLE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_BACKGROUND_PATTERN_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_BRACKET_MATCH_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_CHANGE_CASE_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_COMPLETION_ACTIVATION, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_COMPLETION_COLUMN, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_COMPRESSION_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_FILE_LOADER_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_FILE_SAVER_ERROR, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_GUTTER_RENDERER_ALIGNMENT_MODE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_NEWLINE_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_SMART_HOME_END_TYPE, strip_prefix);
  nsp_enum_add_constants((NspHash  * ) module, GTK_SOURCE_TYPE_VIEW_GUTTER_POSITION, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GTK_SOURCE_TYPE_FILE_SAVER_FLAGS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GTK_SOURCE_TYPE_SORT_FLAGS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GTK_SOURCE_TYPE_SPACE_LOCATION_FLAGS, strip_prefix);
  nsp_flags_add_constants((NspHash * ) module, GTK_SOURCE_TYPE_SPACE_TYPE_FLAGS, strip_prefix);
}

void nsp_initialize_gtksource_types(void)
{
  new_type_gtksourceencoding(T_BASE);
  new_type_gtksourcecompletionproposal(T_BASE);
  new_type_gtksourcecompletionprovider(T_BASE);
  new_type_gtksourcehoverprovider(T_BASE);
  new_type_gtksourceindenter(T_BASE);
  new_type_gtksourcestyleschemechooser(T_BASE);
  new_type_gtksourceannotation(T_BASE);
  new_type_gtksourceannotationprovider(T_BASE);
  new_type_gtksourceannotations(T_BASE);
  new_type_gtksourcebuffer(T_BASE);
  new_type_gtksourcecompletion(T_BASE);
  new_type_gtksourcecompletioncell(T_BASE);
  new_type_gtksourcecompletioncontext(T_BASE);
  new_type_gtksourcecompletionsnippets(T_BASE);
  new_type_gtksourcecompletionwords(T_BASE);
  new_type_gtksourcefile(T_BASE);
  new_type_gtksourcefileloader(T_BASE);
  new_type_gtksourcefilesaver(T_BASE);
  new_type_gtksourcegutter(T_BASE);
  new_type_gtksourcegutterlines(T_BASE);
  new_type_gtksourcegutterrenderer(T_BASE);
  new_type_gtksourcegutterrendererpixbuf(T_BASE);
  new_type_gtksourcegutterrenderertext(T_BASE);
  new_type_gtksourcehover(T_BASE);
  new_type_gtksourcehovercontext(T_BASE);
  new_type_gtksourcehoverdisplay(T_BASE);
  new_type_gtksourcelanguage(T_BASE);
  new_type_gtksourcelanguagemanager(T_BASE);
  new_type_gtksourcemap(T_BASE);
  new_type_gtksourcemark(T_BASE);
  new_type_gtksourcemarkattributes(T_BASE);
  new_type_gtksourceprintcompositor(T_BASE);
  new_type_gtksourceregion(T_BASE);
  new_type_gtksourcesearchcontext(T_BASE);
  new_type_gtksourcesearchsettings(T_BASE);
  new_type_gtksourcesnippet(T_BASE);
  new_type_gtksourcesnippetchunk(T_BASE);
  new_type_gtksourcesnippetcontext(T_BASE);
  new_type_gtksourcesnippetmanager(T_BASE);
  new_type_gtksourcespacedrawer(T_BASE);
  new_type_gtksourcestyle(T_BASE);
  new_type_gtksourcestylescheme(T_BASE);
  new_type_gtksourcestyleschemechooserbutton(T_BASE);
  new_type_gtksourcestyleschemechooserwidget(T_BASE);
  new_type_gtksourcestyleschememanager(T_BASE);
  new_type_gtksourcestyleschemepreview(T_BASE);
  new_type_gtksourcetag(T_BASE);
  new_type_gtksourceview(T_BASE);
  new_type_gtksourcevimimcontext(T_BASE);
}

#line 16238 "gtksource.c"
