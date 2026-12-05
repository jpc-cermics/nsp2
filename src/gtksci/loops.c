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
 * Nested main loops built on GMainLoop, used instead of gtk_main,
 * gtk_main_quit, gtk_main_level, gtk_events_pending/gtk_main_iteration
 * and gtk_dialog_run which do not exist in GTK4.
 * These functions are to be called from the gtk main thread.
 */

#include <gtk/gtk.h>
#include <nsp/gtksci.h>

/* stack of running nested loops, the innermost first */

static GSList *nsp_gtk_loops = NULL;

/**
 * nsp_gtk_loop_run:
 *
 * runs a nested main loop until nsp_gtk_loop_quit() is called
 * (as gtk_main()).
 **/

void nsp_gtk_loop_run(void)
{
  GMainLoop *loop = g_main_loop_new (NULL, TRUE);
  nsp_gtk_loops = g_slist_prepend (nsp_gtk_loops, loop);
  g_main_loop_run (loop);
  nsp_gtk_loops = g_slist_remove (nsp_gtk_loops, loop);
  g_main_loop_unref (loop);
}

/**
 * nsp_gtk_loop_quit:
 *
 * makes the innermost loop started by nsp_gtk_loop_run() return
 * (as gtk_main_quit()).
 **/

void nsp_gtk_loop_quit(void)
{
  if ( nsp_gtk_loops != NULL )
    g_main_loop_quit ((GMainLoop *) nsp_gtk_loops->data);
}

/**
 * nsp_gtk_loop_level:
 *
 * Returns: the number of running loops started by nsp_gtk_loop_run()
 * (as gtk_main_level()).
 **/

int nsp_gtk_loop_level(void)
{
  return g_slist_length (nsp_gtk_loops);
}

/**
 * nsp_gtk_flush_events:
 *
 * deals with all the pending events
 * (as while (gtk_events_pending()) gtk_main_iteration();).
 **/

void nsp_gtk_flush_events(void)
{
  while ( g_main_context_pending (NULL) )
    g_main_context_iteration (NULL, FALSE);
}

/* nsp_gtk_dialog_run: same behaviour as gtk_dialog_run of GTK3 */

typedef struct {
  GMainLoop *loop;
  gint response_id;
  gboolean destroyed;
} nsp_dialog_run_info;

static void nsp_dialog_run_shutdown (nsp_dialog_run_info *ri)
{
  if ( g_main_loop_is_running (ri->loop) )
    g_main_loop_quit (ri->loop);
}

static void nsp_dialog_run_unmap (GtkDialog *dialog, gpointer data)
{
  nsp_dialog_run_shutdown (data);
}

static void nsp_dialog_run_response (GtkDialog *dialog, gint response_id, gpointer data)
{
  nsp_dialog_run_info *ri = data;
  ri->response_id = response_id;
  nsp_dialog_run_shutdown (ri);
}

#if GTK_CHECK_VERSION(4,0,0)
static gboolean nsp_dialog_run_delete (GtkDialog *dialog, gpointer data)
#else
static gboolean nsp_dialog_run_delete (GtkDialog *dialog, GdkEventAny *event, gpointer data)
#endif
{
  nsp_dialog_run_shutdown (data);
  return TRUE; /* do not destroy */
}

static void nsp_dialog_run_destroy (GtkDialog *dialog, gpointer data)
{
  nsp_dialog_run_info *ri = data;
  ri->destroyed = TRUE;
  nsp_dialog_run_shutdown (ri);
}

/**
 * nsp_gtk_dialog_run:
 * @dialog: a #GtkDialog
 *
 * shows @dialog as a modal dialog and runs a nested loop until a
 * response is emitted, the dialog is deleted, unmapped or destroyed.
 *
 * Returns: the response id or %GTK_RESPONSE_NONE.
 **/

int nsp_gtk_dialog_run(GtkDialog *dialog)
{
  nsp_dialog_run_info ri = { NULL, GTK_RESPONSE_NONE, FALSE };
  gboolean was_modal;
  gulong response_handler, unmap_handler, delete_handler, destroy_handler;

  g_return_val_if_fail (GTK_IS_DIALOG (dialog), GTK_RESPONSE_NONE);
  g_object_ref (dialog);

  was_modal = gtk_window_get_modal (GTK_WINDOW (dialog));
  if ( ! was_modal ) gtk_window_set_modal (GTK_WINDOW (dialog), TRUE);
  if ( ! gtk_widget_get_visible (GTK_WIDGET (dialog)) )
    gtk_widget_set_visible (GTK_WIDGET (dialog), TRUE);

  response_handler = g_signal_connect (dialog, "response", G_CALLBACK (nsp_dialog_run_response), &ri);
  unmap_handler = g_signal_connect (dialog, "unmap", G_CALLBACK (nsp_dialog_run_unmap), &ri);
#if GTK_CHECK_VERSION(4,0,0)
  delete_handler = g_signal_connect (dialog, "close-request", G_CALLBACK (nsp_dialog_run_delete), &ri);
#else
  delete_handler = g_signal_connect (dialog, "delete-event", G_CALLBACK (nsp_dialog_run_delete), &ri);
#endif
  destroy_handler = g_signal_connect (dialog, "destroy", G_CALLBACK (nsp_dialog_run_destroy), &ri);

  ri.loop = g_main_loop_new (NULL, FALSE);
  g_main_loop_run (ri.loop);
  g_main_loop_unref (ri.loop);

  if ( ! ri.destroyed )
    {
      if ( ! was_modal ) gtk_window_set_modal (GTK_WINDOW (dialog), FALSE);
      g_signal_handler_disconnect (dialog, response_handler);
      g_signal_handler_disconnect (dialog, unmap_handler);
      g_signal_handler_disconnect (dialog, delete_handler);
      g_signal_handler_disconnect (dialog, destroy_handler);
    }
  g_object_unref (dialog);
  return ri.response_id;
}
