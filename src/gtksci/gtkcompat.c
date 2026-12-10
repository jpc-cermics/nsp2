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
 * gtk3/gtk4 compatibility functions (see nsp/gtkcompat.h).
 */

#include <nsp/gtkcompat.h>

#if GTK_CHECK_VERSION(4,0,0)

/* expand, fill and padding of gtk3 boxes expressed with the gtk4
 * properties of the child.
 */

static void nsp_box_child_setup(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding)
{
  if ( gtk_orientable_get_orientation (GTK_ORIENTABLE (box)) == GTK_ORIENTATION_HORIZONTAL )
    {
      gtk_widget_set_hexpand (child, expand);
      if ( expand && ! fill ) gtk_widget_set_halign (child, GTK_ALIGN_CENTER);
      if ( padding > 0 )
	{
	  gtk_widget_set_margin_start (child, padding);
	  gtk_widget_set_margin_end (child, padding);
	}
    }
  else
    {
      gtk_widget_set_vexpand (child, expand);
      if ( expand && ! fill ) gtk_widget_set_valign (child, GTK_ALIGN_CENTER);
      if ( padding > 0 )
	{
	  gtk_widget_set_margin_top (child, padding);
	  gtk_widget_set_margin_bottom (child, padding);
	}
    }
}

void nsp_box_pack_start(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding)
{
  nsp_box_child_setup (box, child, expand, fill, padding);
  gtk_box_append (GTK_BOX (box), child);
}

void nsp_box_pack_end(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding)
{
  /* gtk4 boxes have no end part: the child is appended */
  nsp_box_child_setup (box, child, expand, fill, padding);
  gtk_box_append (GTK_BOX (box), child);
}

void nsp_container_add(gpointer container, GtkWidget *child)
{
  if ( GTK_IS_BOX (container) )
    gtk_box_append (GTK_BOX (container), child);
  else if ( GTK_IS_WINDOW (container) )
    gtk_window_set_child (GTK_WINDOW (container), child);
  else if ( GTK_IS_SCROLLED_WINDOW (container) )
    gtk_scrolled_window_set_child (GTK_SCROLLED_WINDOW (container), child);
  else if ( GTK_IS_FRAME (container) )
    gtk_frame_set_child (GTK_FRAME (container), child);
  else if ( GTK_IS_VIEWPORT (container) )
    gtk_viewport_set_child (GTK_VIEWPORT (container), child);
  else if ( GTK_IS_BUTTON (container) )
    gtk_button_set_child (GTK_BUTTON (container), child);
  else if ( GTK_IS_EXPANDER (container) )
    gtk_expander_set_child (GTK_EXPANDER (container), child);
  else if ( GTK_IS_POPOVER (container) )
    gtk_popover_set_child (GTK_POPOVER (container), child);
  else
    g_warning ("nsp_container_add: unsupported container %s", G_OBJECT_TYPE_NAME (container));
}

void nsp_container_remove(gpointer container, GtkWidget *child)
{
  if ( GTK_IS_BOX (container) )
    gtk_box_remove (GTK_BOX (container), child);
  else
    gtk_widget_unparent (child);
}

void nsp_container_set_border_width(gpointer widget, guint width)
{
  gtk_widget_set_margin_start (widget, width);
  gtk_widget_set_margin_end (widget, width);
  gtk_widget_set_margin_top (widget, width);
  gtk_widget_set_margin_bottom (widget, width);
}

void nsp_widget_destroy(gpointer widget)
{
  GtkWidget *parent;
  if ( GTK_IS_WINDOW (widget) )
    {
      gtk_window_destroy (GTK_WINDOW (widget));
      return;
    }
  parent = gtk_widget_get_parent (widget);
  if ( parent == NULL ) return;
  if ( GTK_IS_BOX (parent) )
    gtk_box_remove (GTK_BOX (parent), widget);
  else
    gtk_widget_unparent (widget);
}

void nsp_widget_show_all(gpointer widget)
{
  gtk_widget_set_visible (widget, TRUE);
}

GtkWidget *nsp_scrolled_window_new(void)
{
  return gtk_scrolled_window_new ();
}

void nsp_entry_set_text(gpointer entry, const char *text)
{
  gtk_editable_set_text (GTK_EDITABLE (entry), text);
}

const char *nsp_entry_get_text(gpointer entry)
{
  return gtk_editable_get_text (GTK_EDITABLE (entry));
}

GtkWidget *nsp_image_new_from_icon_name(const char *name, int pixels)
{
  GtkWidget *image = gtk_image_new_from_icon_name (name);
  gtk_image_set_pixel_size (GTK_IMAGE (image), pixels);
  return image;
}

char *nsp_file_chooser_get_filename(GtkFileChooser *chooser)
{
  char *name;
  GFile *file = gtk_file_chooser_get_file (chooser);
  if ( file == NULL ) return NULL;
  name = g_file_get_path (file);
  g_object_unref (file);
  return name;
}

void nsp_file_chooser_set_current_folder(GtkFileChooser *chooser, const char *dir)
{
  GFile *file;
  /* gtk3 ignores an empty or non existing folder (scicos gives '' when it
   * has no folder yet) but with gtk4 the chooser then tries to display it,
   * is very slow and shows "folder content cannot be displayed".
   */
  if ( dir == NULL || dir[0] == '\0' || ! g_file_test (dir, G_FILE_TEST_IS_DIR) ) return;
  file = g_file_new_for_path (dir);
  gtk_file_chooser_set_current_folder (chooser, file, NULL);
  g_object_unref (file);
}

void nsp_file_chooser_set_filename(GtkFileChooser *chooser, const char *filename)
{
  GFile *file = g_file_new_for_path (filename);
  gtk_file_chooser_set_file (chooser, file, NULL);
  g_object_unref (file);
}

char *nsp_file_chooser_get_current_folder(GtkFileChooser *chooser)
{
  char *name;
  GFile *file = gtk_file_chooser_get_current_folder (chooser);
  if ( file == NULL ) return NULL;
  name = g_file_get_path (file);
  g_object_unref (file);
  return name;
}

GtkWidget *nsp_widget_get_toplevel(GtkWidget *widget)
{
  return GTK_WIDGET (gtk_widget_get_root (widget));
}

void nsp_gtk_lib_init(int *argc, char ***argv)
{
  gtk_init ();
}

GtkWidget *nsp_window_new(void)
{
  return gtk_window_new ();
}

extern const char *nsp_gtk4_stock_label(const char *text);

void nsp_dialog_add_button(GtkWidget *dialog, const char *text, int response)
{
  gtk_dialog_add_button (GTK_DIALOG (dialog), nsp_gtk4_stock_label (text), response);
}

#else /* gtk3 */

void nsp_box_pack_start(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding)
{
  gtk_box_pack_start (GTK_BOX (box), child, expand, fill, padding);
}

void nsp_box_pack_end(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding)
{
  gtk_box_pack_end (GTK_BOX (box), child, expand, fill, padding);
}

void nsp_container_add(gpointer container, GtkWidget *child)
{
  gtk_container_add (GTK_CONTAINER (container), child);
}

void nsp_container_remove(gpointer container, GtkWidget *child)
{
  gtk_container_remove (GTK_CONTAINER (container), child);
}

void nsp_container_set_border_width(gpointer widget, guint width)
{
  gtk_container_set_border_width (GTK_CONTAINER (widget), width);
}

void nsp_widget_destroy(gpointer widget)
{
  gtk_widget_destroy (widget);
}

void nsp_widget_show_all(gpointer widget)
{
  gtk_widget_show_all (widget);
}

GtkWidget *nsp_scrolled_window_new(void)
{
  return gtk_scrolled_window_new (NULL, NULL);
}

void nsp_entry_set_text(gpointer entry, const char *text)
{
  gtk_entry_set_text (GTK_ENTRY (entry), text);
}

const char *nsp_entry_get_text(gpointer entry)
{
  return gtk_entry_get_text (GTK_ENTRY (entry));
}

GtkWidget *nsp_image_new_from_icon_name(const char *name, int pixels)
{
  GtkIconSize size = ( pixels >= 48 ) ? GTK_ICON_SIZE_DIALOG :
    ( pixels >= 32 ) ? GTK_ICON_SIZE_DND :
    ( pixels >= 24 ) ? GTK_ICON_SIZE_LARGE_TOOLBAR : GTK_ICON_SIZE_BUTTON;
  return gtk_image_new_from_icon_name (name, size);
}

char *nsp_file_chooser_get_filename(GtkFileChooser *chooser)
{
  return gtk_file_chooser_get_filename (chooser);
}

void nsp_file_chooser_set_current_folder(GtkFileChooser *chooser, const char *dir)
{
  gtk_file_chooser_set_current_folder (chooser, dir);
}

void nsp_file_chooser_set_filename(GtkFileChooser *chooser, const char *filename)
{
  gtk_file_chooser_set_filename (chooser, filename);
}

char *nsp_file_chooser_get_current_folder(GtkFileChooser *chooser)
{
  return gtk_file_chooser_get_current_folder (chooser);
}

GtkWidget *nsp_widget_get_toplevel(GtkWidget *widget)
{
  return gtk_widget_get_toplevel (widget);
}

void nsp_gtk_lib_init(int *argc, char ***argv)
{
  gtk_init (argc, argv);
}

GtkWidget *nsp_window_new(void)
{
  return gtk_window_new (GTK_WINDOW_TOPLEVEL);
}

void nsp_dialog_add_button(GtkWidget *dialog, const char *text, int response)
{
  gtk_dialog_add_button (GTK_DIALOG (dialog), text, response);
}

#endif
