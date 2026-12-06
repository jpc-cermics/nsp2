/* Nsp
 * Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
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
 * Help pages displayed in the default browser of the system.
 * nsp_help_system_browser() is also used by the WebKit help window
 * (helpwindow.c) to open pages in the system browser.
 *
 * When the help window is not built (mingw: WebKit2GTK is not available
 * on Windows, darwin, or configure --with-system-help-browser), this
 * file also provides nsp_open_webkit_window() (NSP_SYSTEM_HELP_BROWSER).
 * Topic lookup and thread handling are done in helpwebkit.c which must
 * be linked too.
 *--------------------------------------------------------------------------*/

#include <string.h>
#include <gtk/gtk.h>

#include <nsp/nsp.h>
#include <nsp/sciio.h>
#include <nsp/gtksci.h>

gchar *nsp_help_file_to_uri (const gchar *help_file);
int nsp_help_system_browser (const gchar *help_file);

/* help_file is either an uri (file:, http:, https:) or a
 * local file name, possibly followed by an anchor (#name).
 * returns a newly allocated uri or NULL.
 */

gchar *nsp_help_file_to_uri(const gchar *help_file)
{
  GError *error = NULL;
  const gchar *anchor;
  gchar *filename, *uri, *res;

  if ( g_str_has_prefix(help_file,"file:")
       || g_str_has_prefix(help_file,"http:")
       || g_str_has_prefix(help_file,"https:"))
    return g_strdup(help_file);

  /* keep the anchor out of the filename to uri conversion */
  anchor = strchr(help_file,'#');
  filename = (anchor == NULL) ? g_strdup(help_file)
    : g_strndup(help_file, anchor - help_file);

  if ( ! g_path_is_absolute(filename))
    {
      gchar *cwd = g_get_current_dir();
      gchar *abs = g_build_filename(cwd, filename, NULL);
      g_free(cwd);
      g_free(filename);
      filename = abs;
    }

  uri = g_filename_to_uri(filename, NULL, &error);
  g_free(filename);
  if ( uri == NULL )
    {
      Sciprintf("Error: cannot convert %s to an uri: %s\n",help_file,error->message);
      g_error_free(error);
      return NULL;
    }
  if ( anchor == NULL ) return uri;
  res = g_strconcat(uri, anchor, NULL);
  g_free(uri);
  return res;
}

int nsp_help_system_browser (const gchar *help_file)
{
  GError *error = NULL;
  gboolean ok;
  gchar *uri;

  if ( help_file == NULL || help_file[0] == '\0') return 0;
  if ((uri = nsp_help_file_to_uri(help_file)) == NULL) return 1;

#if GTK_CHECK_VERSION(4,0,0)
  {
    /* asynchronous: errors are not reported */
    GtkUriLauncher *launcher = gtk_uri_launcher_new (uri);
    gtk_uri_launcher_launch (launcher, NULL, NULL, NULL, NULL);
    g_object_unref (launcher);
    ok = TRUE;
  }
#else
  ok = gtk_show_uri_on_window(NULL, uri, GDK_CURRENT_TIME, &error);
#endif
  if ( ! ok )
    {
      Sciprintf("Error: cannot open help page %s in the system browser: %s\n",
		uri, (error != NULL) ? error->message : "unknown error");
      if ( error != NULL ) g_error_free(error);
      g_free(uri);
      return 1;
    }
  g_free(uri);
  return 0;
}

#ifdef NSP_SYSTEM_HELP_BROWSER
int nsp_open_webkit_window (const gchar *help_path,const gchar *locale,const gchar *help_file)
{
  return nsp_help_system_browser (help_file);
}
#endif
