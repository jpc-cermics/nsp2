/* -*-   Encoding: utf-8  -*-  */
/* Nsp
 * Copyright (C) 1998-2017 Jean-Philippe Chancelier Enpc/Cermics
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
 *
 * activate the about widget
 * jpc@cermics.enpc.fr 
 *--------------------------------------------------------------------------*/

#include <gtk/gtk.h>
#define KEEP_PACKAGE
#include <nsp/nsp.h>
#include <nsp/gtksci.h>
#include "nsp-resources.h"

void create_nsp_about(void)
{
  GdkPixbuf *pixbuf, *transparent;
  
  const gchar *authors[] = {
    "J.-Ph. Chancelier, B. Pinçon",
    "and many more for",
    "all libraries and interfaced tools",
    NULL
  };

  const gchar *documentors[] = {
    "J.Ph Chancelier, F. Delebecque, Bruno Pinçon",
    "and many more.",
    NULL
  };

  const gchar *license =
    "This library is free software; you can redistribute it and/or\n"
    "modify it under the terms of the GNU Library General Public License as\n"
    "published by the Free Software Foundation; either version 2 of the\n"
    "License, or (at your option) any later version.\n" 
    "\n"
    "This library is distributed in the hope that it will be useful,\n"
    "but WITHOUT ANY WARRANTY; without even the implied warranty of\n"
    "MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU\n"
    "Library General Public License for more details.\n"
    "\n"
    "You should have received a copy of the GNU Library General Public\n"
    "License along with the Gnome Library; see the file COPYING.LIB.  If not,\n"
    "write to the Free Software Foundation, Inc., 59 Temple Place - Suite 330,\n"
    "Boston, MA 02111-1307, USA.\n";
  
  pixbuf = NULL;
  transparent = NULL;
  if ((pixbuf = nsp_gtksci_pixbuf("nsp-tumbi.png")) != NULL)
    {
      transparent = gdk_pixbuf_add_alpha (pixbuf, TRUE, 0xff, 0xff, 0xff);
      g_object_unref (pixbuf);
    }
  /* the logo property is a GdkPixbuf in gtk3 and a GdkPaintable in gtk4 */
  gpointer logo = transparent;
#if GTK_CHECK_VERSION(4,0,0)
  if ( transparent != NULL )
    {
      logo = gdk_texture_new_for_pixbuf(transparent);
      g_object_unref (transparent);
    }
#endif
  /* gtk_about_dialog_set_email_hook (activate_email, NULL, NULL); */
  /* gtk_about_dialog_set_url_hook (activate_url, NULL, NULL);*/
  gtk_show_about_dialog (NULL,/*GTK_WINDOW (window),*/
			 "program-name", "Nsp",
			 "version", PACKAGE_VERSION,
			 "copyright", "(C) 2004-2017 The Nsp Team",
			 "license", license,
			 "website", "http://cermics.enpc.fr/~jpc/nsp-tiddly/",
			 "authors", authors,
			 "documenters", documentors,
			 "logo", logo,
                         "title", "About Nsp",
			 NULL);

  if ( logo != NULL) g_object_unref (logo);
}

/**
 * nsp_gtksci_pixbuf:
 * @name: file name of an image of the gtksci resources
 *   (see nsp-resources.gresource.xml)
 *
 * loads an image compiled in nsp (nsp-resources.c). The resources
 * are registered at the first call.
 *
 * Returns: a new #GdkPixbuf or %NULL
 **/

GdkPixbuf *nsp_gtksci_pixbuf(const char *name)
{
  static gsize registered = 0;
  GError *error = NULL;
  GdkPixbuf *pixbuf;
  gchar *path;
  if ( g_once_init_enter(&registered) )
    {
      nsp_gtksci_register_resource();
      g_once_init_leave(&registered,1);
    }
  path = g_strconcat("/org/nsp/gtksci/",name,NULL);
  pixbuf = gdk_pixbuf_new_from_resource(path,&error);
  if ( pixbuf == NULL )
    {
      g_warning("cannot load resource %s: %s",path,error->message);
      g_error_free(error);
    }
  g_free(path);
  return pixbuf;
}
