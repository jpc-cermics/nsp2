#ifndef NSP_GTKCOMPAT_H
#define NSP_GTKCOMPAT_H

/*
 * Nsp
 * Copyright (C) 2026 Jean-Philippe Chancelier Enpc/Cermics
 *
 * Small compatibility layer for the gtk3/gtk4 coexistence: the callers
 * use these functions and the same code compiles with both versions
 * (see src/gtksci/gtkcompat.c). With gtk3 they call the gtk3 functions
 * with the same name.
 */

#include <gtk/gtk.h>

/* gtk_box_pack_start/gtk_box_pack_end (gtk4: gtk_box_append/prepend with
 * hexpand/vexpand, alignment and margins) */
extern void nsp_box_pack_start(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding);
extern void nsp_box_pack_end(gpointer box, GtkWidget *child, gboolean expand, gboolean fill, guint padding);
/* gtk_container_add (gtk4: set_child or append according to the container type) */
extern void nsp_container_add(gpointer container, GtkWidget *child);
/* gtk_container_remove (gtk4: removal from a box or unparent) */
extern void nsp_container_remove(gpointer container, GtkWidget *child);
/* gtk_container_set_border_width (gtk4: margins) */
extern void nsp_container_set_border_width(gpointer widget, guint width);
/* gtk_widget_destroy (gtk4: gtk_window_destroy or removal from its parent) */
extern void nsp_widget_destroy(gpointer widget);
/* gtk_widget_show_all (gtk4: widgets are visible by default) */
extern void nsp_widget_show_all(gpointer widget);
/* gtk_scrolled_window_new(NULL,NULL) */
extern GtkWidget *nsp_scrolled_window_new(void);
/* gtk_entry_set_text/gtk_entry_get_text (gtk4: GtkEditable) */
extern void nsp_entry_set_text(gpointer entry, const char *text);
extern const char *nsp_entry_get_text(gpointer entry);
/* gtk_image_new_from_icon_name with a size in pixels */
extern GtkWidget *nsp_image_new_from_icon_name(const char *name, int pixels);
/* file chooser with file names (gtk4: GFile), the result is to be freed by g_free */
extern char *nsp_file_chooser_get_filename(GtkFileChooser *chooser);
extern void nsp_file_chooser_set_current_folder(GtkFileChooser *chooser, const char *dir);
extern void nsp_file_chooser_set_filename(GtkFileChooser *chooser, const char *filename);
extern char *nsp_file_chooser_get_current_folder(GtkFileChooser *chooser);
/* gtk_widget_get_toplevel (gtk4: the root widget) */
extern GtkWidget *nsp_widget_get_toplevel(GtkWidget *widget);
/* gtk_init(&argc,&argv) (gtk4: gtk_init()) */
extern void nsp_gtk_lib_init(int *argc, char ***argv);
/* gtk_window_new(GTK_WINDOW_TOPLEVEL) */
extern GtkWidget *nsp_window_new(void);
/* gtk_dialog_add_button (gtk4: the gtk3 stock identifiers gtk-ok, gtk-cancel ... are
 * replaced by labels) */
extern void nsp_dialog_add_button(GtkWidget *dialog, const char *text, int response);

#endif
