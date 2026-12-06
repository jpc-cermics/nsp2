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
 * gtk4 bindings: gtk3 methods and functions which do not exist in gtk4
 * and which are used by the nsp scripts written for gtk3 (demos3,
 * scicos, editvar). They are declared in codegen-4.0/gtk-compat.defs,
 * so that the scripts run with gtk3 and gtk4.
 */

#include <string.h>
#include <gtk/gtk.h>
#include <nsp/gtksci.h>
#define NSP_GTK4COMPAT_C
#include <nsp/gtk/gtk4compat.h>

/* a box child packed with pack_end: pack_start children are inserted
 * before the first one, pack_end children before the previous ones, as
 * in gtk3 (start children, then end children in reverse packing order).
 */

#define NSP_PACK_END "nsp-pack-end"

static GtkWidget *nsp_box_first_end_child(GtkWidget *box)
{
  GtkWidget *w;
  for ( w = gtk_widget_get_first_child(box) ; w != NULL ; w = gtk_widget_get_next_sibling(w))
    if ( g_object_get_data(G_OBJECT(w), NSP_PACK_END) != NULL ) return w;
  return NULL;
}

static void nsp_box_pack_options(GtkBox *box, GtkWidget *child, gboolean expand,
				 gboolean fill, guint padding)
{
  GtkAlign align = (fill) ? GTK_ALIGN_FILL : GTK_ALIGN_CENTER;
  if ( gtk_orientable_get_orientation(GTK_ORIENTABLE(box)) == GTK_ORIENTATION_HORIZONTAL)
    {
      gtk_widget_set_hexpand(child, expand);
      if ( expand ) gtk_widget_set_halign(child, align);
      if ( padding > 0 )
	{
	  gtk_widget_set_margin_start(child, padding);
	  gtk_widget_set_margin_end(child, padding);
	}
    }
  else
    {
      gtk_widget_set_vexpand(child, expand);
      if ( expand ) gtk_widget_set_valign(child, align);
      if ( padding > 0 )
	{
	  gtk_widget_set_margin_top(child, padding);
	  gtk_widget_set_margin_bottom(child, padding);
	}
    }
}

void nsp_gtk_box_pack_start(GtkBox *box, GtkWidget *child, gboolean expand,
			    gboolean fill, guint padding)
{
  GtkWidget *end = nsp_box_first_end_child(GTK_WIDGET(box));
  if ( end == NULL )
    gtk_box_append(box, child);
  else
    gtk_box_insert_child_after(box, child, gtk_widget_get_prev_sibling(end));
  nsp_box_pack_options(box, child, expand, fill, padding);
}

void nsp_gtk_box_pack_end(GtkBox *box, GtkWidget *child, gboolean expand,
			  gboolean fill, guint padding)
{
  GtkWidget *end = nsp_box_first_end_child(GTK_WIDGET(box));
  if ( end == NULL )
    gtk_box_append(box, child);
  else
    gtk_box_insert_child_after(box, child, gtk_widget_get_prev_sibling(end));
  g_object_set_data(G_OBJECT(child), NSP_PACK_END, GINT_TO_POINTER(1));
  nsp_box_pack_options(box, child, expand, fill, padding);
}

/* gtk_container_add: the gtk4 function which adds a child depends on
 * the container class.
 */

void nsp_gtk_container_add(GtkWidget *w, GtkWidget *child)
{
  if ( GTK_IS_BOX(w) )
    gtk_box_append(GTK_BOX(w), child);
  else if ( GTK_IS_LIST_BOX(w) )
    gtk_list_box_append(GTK_LIST_BOX(w), child);
  else if ( GTK_IS_FLOW_BOX(w) )
    gtk_flow_box_append(GTK_FLOW_BOX(w), child);
  else if ( GTK_IS_STACK(w) )
    gtk_stack_add_child(GTK_STACK(w), child);
  else if ( GTK_IS_NOTEBOOK(w) )
    gtk_notebook_append_page(GTK_NOTEBOOK(w), child, NULL);
  else if ( GTK_IS_FIXED(w) )
    gtk_fixed_put(GTK_FIXED(w), child, 0, 0);
  else if ( GTK_IS_GRID(w) )
    {
      /* gtk3 puts the child after the last one */
      gtk_grid_attach_next_to(GTK_GRID(w), child, NULL, GTK_POS_RIGHT, 1, 1);
    }
  else if ( GTK_IS_PANED(w) )
    {
      if ( gtk_paned_get_start_child(GTK_PANED(w)) == NULL )
	gtk_paned_set_start_child(GTK_PANED(w), child);
      else
	gtk_paned_set_end_child(GTK_PANED(w), child);
    }
  else if ( GTK_IS_ACTION_BAR(w) )
    gtk_action_bar_pack_start(GTK_ACTION_BAR(w), child);
  else if ( GTK_IS_HEADER_BAR(w) )
    gtk_header_bar_pack_start(GTK_HEADER_BAR(w), child);
  else if ( GTK_IS_DIALOG(w) )
    gtk_box_append(GTK_BOX(gtk_dialog_get_content_area(GTK_DIALOG(w))), child);
  else if ( GTK_IS_SCROLLED_WINDOW(w) )
    gtk_scrolled_window_set_child(GTK_SCROLLED_WINDOW(w), child);
  else if ( GTK_IS_WINDOW(w) )
    nsp_gtk_window_add(w, child);
  else if ( g_object_class_find_property(G_OBJECT_GET_CLASS(w), "child") != NULL )
    /* GtkFrame, GtkButton, GtkExpander, GtkOverlay, GtkRevealer,
     * GtkPopover, GtkViewport, GtkAspectFrame, GtkSearchBar, ... */
    g_object_set(G_OBJECT(w), "child", child, NULL);
  else
    g_warning("add: cannot add a %s to a %s", G_OBJECT_TYPE_NAME(child), G_OBJECT_TYPE_NAME(w));
}

void nsp_gtk_container_remove(GtkWidget *w, GtkWidget *child)
{
  if ( gtk_widget_get_parent(child) == NULL ) return;
  if ( GTK_IS_BOX(w) )
    gtk_box_remove(GTK_BOX(w), child);
  else if ( GTK_IS_LIST_BOX(w) )
    gtk_list_box_remove(GTK_LIST_BOX(w), child);
  else if ( GTK_IS_FLOW_BOX(w) )
    gtk_flow_box_remove(GTK_FLOW_BOX(w), child);
  else if ( GTK_IS_STACK(w) )
    gtk_stack_remove(GTK_STACK(w), child);
  else if ( GTK_IS_NOTEBOOK(w) )
    gtk_notebook_remove_page(GTK_NOTEBOOK(w), gtk_notebook_page_num(GTK_NOTEBOOK(w), child));
  else if ( GTK_IS_FIXED(w) )
    gtk_fixed_remove(GTK_FIXED(w), child);
  else if ( GTK_IS_GRID(w) )
    gtk_grid_remove(GTK_GRID(w), child);
  else if ( GTK_IS_PANED(w) )
    {
      if ( gtk_paned_get_start_child(GTK_PANED(w)) == child )
	gtk_paned_set_start_child(GTK_PANED(w), NULL);
      else
	gtk_paned_set_end_child(GTK_PANED(w), NULL);
    }
  else if ( GTK_IS_ACTION_BAR(w) )
    gtk_action_bar_remove(GTK_ACTION_BAR(w), child);
  else if ( GTK_IS_HEADER_BAR(w) )
    gtk_header_bar_remove(GTK_HEADER_BAR(w), child);
  else if ( GTK_IS_SCROLLED_WINDOW(w) )
    gtk_scrolled_window_set_child(GTK_SCROLLED_WINDOW(w), NULL);
  else if ( g_object_class_find_property(G_OBJECT_GET_CLASS(w), "child") != NULL )
    g_object_set(G_OBJECT(w), "child", NULL, NULL);
  else
    gtk_widget_unparent(child);
}

/* gtk_widget_destroy: windows are destroyed, other widgets are removed
 * from their parent (they are destroyed when no more referenced).
 */

void nsp_gtk_widget_destroy(GtkWidget *w)
{
  GtkWidget *parent;
  if ( GTK_IS_WINDOW(w) )
    {
      gtk_window_destroy(GTK_WINDOW(w));
      return;
    }
  parent = gtk_widget_get_parent(w);
  if ( parent != NULL ) nsp_gtk_container_remove(parent, w);
}

/* gtk_widget_show_all: widgets are visible by default in gtk4 */

void nsp_gtk_widget_show_all(GtkWidget *w)
{
  if ( GTK_IS_WINDOW(w) )
    gtk_window_present(GTK_WINDOW(w));
  else
    gtk_widget_set_visible(w, TRUE);
}

/* gtk_widget_show: a window must be presented */

void nsp_gtk_widget_show(GtkWidget *w)
{
  nsp_gtk_widget_show_all(w);
}

/* gtk_container_set_border_width: the border becomes a margin */

void nsp_gtk_container_set_border_width(GtkWidget *w, guint border_width)
{
  if ( GTK_IS_WINDOW(w) )
    {
      /* the margin is given to the child of the window */
      GtkWidget *child = gtk_window_get_child(GTK_WINDOW(w));
      g_object_set_data(G_OBJECT(w), "nsp-border-width", GUINT_TO_POINTER(border_width));
      if ( child == NULL ) return;
      w = child;
    }
  gtk_widget_set_margin_start(w, border_width);
  gtk_widget_set_margin_end(w, border_width);
  gtk_widget_set_margin_top(w, border_width);
  gtk_widget_set_margin_bottom(w, border_width);
}

guint nsp_gtk_container_get_border_width(GtkWidget *w)
{
  if ( GTK_IS_WINDOW(w) )
    return GPOINTER_TO_UINT(g_object_get_data(G_OBJECT(w), "nsp-border-width"));
  return gtk_widget_get_margin_start(w);
}

/* gtk_window_set_child with the border width given before */

void nsp_gtk_window_add(GtkWidget *w, GtkWidget *child)
{
  guint border = GPOINTER_TO_UINT(g_object_get_data(G_OBJECT(w), "nsp-border-width"));
  gtk_window_set_child(GTK_WINDOW(w), child);
  if ( border > 0 ) nsp_gtk_container_set_border_width(w, border);
}

/* gtk3 methods without effect in gtk4 */

void nsp_gtk_widget_noop_int(GtkWidget *w, int v)
{
}

void nsp_gtk_widget_noop(GtkWidget *w)
{
}

void nsp_gtk_widget_noop_obj(GtkWidget *w, GObject *o)
{
}

/* gtk_scrolled_window_set_shadow_type, gtk_frame_set_shadow_type */

void nsp_gtk_widget_set_shadow_type(GtkWidget *w, int shadow)
{
  if ( GTK_IS_SCROLLED_WINDOW(w) )
    gtk_scrolled_window_set_has_frame(GTK_SCROLLED_WINDOW(w), shadow != 0);
}

/* gtk_main and friends: nested loops of nsp (src/gtksci/loops.c) */

void nsp_gtk_main(void)
{
  nsp_gtk_loop_run();
}

void nsp_gtk_main_quit(void)
{
  nsp_gtk_loop_quit();
}

int nsp_gtk_main_level(void)
{
  return nsp_gtk_loop_level();
}

gboolean nsp_gtk_events_pending(void)
{
  return g_main_context_pending(NULL);
}

gboolean nsp_gtk_main_iteration(void)
{
  g_main_context_iteration(NULL, TRUE);
  return FALSE;
}

int nsp_gtk_dialog_run_compat(GtkDialog *dialog)
{
  return nsp_gtk_dialog_run(dialog);
}

/* constants of the gtk3 bindings which are not in gtk4 (gtk3 values),
 * entered in the GTK hash table (see src/gtk3/to_be_done1.c) and the
 * style provider priorities (macros, not enums in gtk4).
 */

#include <nsp/object.h>
#include <nsp/hash.h>
#include <nsp/matrix.h>

static const struct { const char *name; double value; } nsp_gtk4_compat_constants[] = {
  {"WINDOW_TOPLEVEL", 0}, {"WINDOW_POPUP", 1},
  {"SHADOW_NONE", 0}, {"SHADOW_IN", 1}, {"SHADOW_OUT", 2},
  {"SHADOW_ETCHED_IN", 3}, {"SHADOW_ETCHED_OUT", 4},
  {"EXPAND", 1}, {"SHRINK", 2}, {"FILL", 4},
  {"ICON_SIZE_MENU", 1}, {"ICON_SIZE_SMALL_TOOLBAR", 2},
  {"ICON_SIZE_LARGE_TOOLBAR", 3}, {"ICON_SIZE_BUTTON", 4},
  {"ICON_SIZE_DND", 5}, {"ICON_SIZE_DIALOG", 6},
  {"CAN_DEFAULT", 1 << 13},
  {"BUTTONBOX_SPREAD", 1}, {"BUTTONBOX_EDGE", 2}, {"BUTTONBOX_START", 3},
  {"BUTTONBOX_END", 4}, {"BUTTONBOX_CENTER", 5}, {"BUTTONBOX_EXPAND", 6},
  {"TREE_SORTABLE_DEFAULT_SORT_COLUMN_ID", GTK_TREE_SORTABLE_DEFAULT_SORT_COLUMN_ID},
  {"TREE_SORTABLE_UNSORTED_SORT_COLUMN_ID", GTK_TREE_SORTABLE_UNSORTED_SORT_COLUMN_ID},
  {"STYLE_PROVIDER_PRIORITY_FALLBACK", GTK_STYLE_PROVIDER_PRIORITY_FALLBACK},
  {"STYLE_PROVIDER_PRIORITY_THEME", GTK_STYLE_PROVIDER_PRIORITY_THEME},
  {"STYLE_PROVIDER_PRIORITY_SETTINGS", GTK_STYLE_PROVIDER_PRIORITY_SETTINGS},
  {"STYLE_PROVIDER_PRIORITY_APPLICATION", GTK_STYLE_PROVIDER_PRIORITY_APPLICATION},
  {"STYLE_PROVIDER_PRIORITY_USER", GTK_STYLE_PROVIDER_PRIORITY_USER},
  {NULL, 0}
};

int nsp_gtk4_compat_add_constants(void *t)
{
  NspHash *table = t;
  int i;
  for ( i = 0 ; nsp_gtk4_compat_constants[i].name != NULL ; i++)
    {
      NspObject *obj;
      if ( nsp_hash_find(table, nsp_gtk4_compat_constants[i].name, &obj) == OK ) continue;
      obj = (NspObject *) nsp_matrix_create_from_doubles(nsp_gtk4_compat_constants[i].name, 1, 1,
							 nsp_gtk4_compat_constants[i].value);
      if ( obj == NULL ) return FAIL;
      if ( nsp_hash_enter(table, obj) == FAIL ) return FAIL;
    }
  return OK;
}

/* gtk3 signals used by the scripts (connect in src/gtk3/gobject.c):
 * - clicked of a check button: toggled;
 * - delete_event, delete-event of a window: close-request (the callback
 *   gets the window only, it returns TRUE to keep the window);
 * - draw of a drawing area: the draw function of the area, the callback
 *   gets the area and the cairo context (as the gtk3 signal).
 */

#include <cairo-gobject.h>

const char *nsp_gtk4_signal_alias(GObject *obj, const char *name)
{
  if ( GTK_IS_WINDOW(obj) && ( strcmp(name, "delete_event") == 0 || strcmp(name, "delete-event") == 0))
    return "close-request";
  if ( GTK_IS_CHECK_BUTTON(obj) && strcmp(name, "clicked") == 0 )
    return "toggled";
  return name;
}

int nsp_gtk4_signal_is_emulated(GObject *obj, const char *name)
{
  if ( GTK_IS_DRAWING_AREA(obj) && strcmp(name, "draw") == 0 ) return TRUE;
  return FALSE;
}

static void nsp_gtk4_draw_func(GtkDrawingArea *area, cairo_t *cr, int width, int height, gpointer data)
{
  GClosure *closure = data;
  GValue params[2] = { G_VALUE_INIT, G_VALUE_INIT };
  GValue ret = G_VALUE_INIT;
  g_value_init(&params[0], G_OBJECT_TYPE(area));
  g_value_set_object(&params[0], area);
  g_value_init(&params[1], CAIRO_GOBJECT_TYPE_CONTEXT);
  g_value_set_boxed(&params[1], cr);
  g_value_init(&ret, G_TYPE_BOOLEAN);
  g_closure_invoke(closure, &ret, 2, params, NULL);
  g_value_unset(&params[0]);
  g_value_unset(&params[1]);
  g_value_unset(&ret);
}

static void nsp_gtk4_closure_unref(gpointer data)
{
  g_closure_unref((GClosure *) data);
}

guint nsp_gtk4_signal_connect(GObject *obj, const char *name, GClosure *closure)
{
  if ( GTK_IS_DRAWING_AREA(obj) && strcmp(name, "draw") == 0 )
    {
      g_closure_ref(closure);
      g_closure_sink(closure);
      gtk_drawing_area_set_draw_func(GTK_DRAWING_AREA(obj), nsp_gtk4_draw_func,
				     closure, nsp_gtk4_closure_unref);
      gtk_widget_queue_draw(GTK_WIDGET(obj));
    }
  return 0;
}

/* GtkPaned pack1, pack2 */

void nsp_gtk_paned_pack1(GtkPaned *paned, GtkWidget *child, gboolean resize, gboolean shrink)
{
  gtk_paned_set_start_child(paned, child);
  gtk_paned_set_resize_start_child(paned, resize);
  gtk_paned_set_shrink_start_child(paned, shrink);
}

void nsp_gtk_paned_pack2(GtkPaned *paned, GtkWidget *child, gboolean resize, gboolean shrink)
{
  gtk_paned_set_end_child(paned, child);
  gtk_paned_set_resize_end_child(paned, resize);
  gtk_paned_set_shrink_end_child(paned, shrink);
}

/* gtk_button_box_new: a box with homogeneous children */

GtkWidget *nsp_gtk_button_box_new(GtkOrientation orientation)
{
  GtkWidget *box = gtk_box_new(orientation, 0);
  gtk_box_set_homogeneous(GTK_BOX(box), TRUE);
  return box;
}

void nsp_gtk_overlay_set_overlay_pass_through(GtkOverlay *overlay, GtkWidget *widget, gboolean pass)
{
  gtk_widget_set_can_target(widget, !pass);
}

/* child_set[child, expand=, fill=, padding=]: box children only */

void nsp_gtk_child_set_box(GtkWidget *w, GtkWidget *child, int expand, int fill, int padding)
{
  if ( ! GTK_IS_BOX(w) ) return;
  if ( expand < 0 )
    expand = (gtk_orientable_get_orientation(GTK_ORIENTABLE(w)) == GTK_ORIENTATION_HORIZONTAL)
      ? gtk_widget_get_hexpand(child) : gtk_widget_get_vexpand(child);
  nsp_box_pack_options(GTK_BOX(w), child, expand, (fill < 0) ? TRUE : fill, (padding < 0) ? 0 : padding);
}

/* GtkHeaderBar title and subtitle: a title widget with two labels */

static GtkWidget *nsp_header_bar_title_label(GtkHeaderBar *bar, int sub)
{
  GtkWidget *box = gtk_header_bar_get_title_widget(bar), *title, *subtitle;
  if ( box == NULL || g_object_get_data(G_OBJECT(box), "nsp-title") == NULL )
    {
      box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
      gtk_widget_set_valign(box, GTK_ALIGN_CENTER);
      title = gtk_label_new(NULL);
      gtk_widget_add_css_class(title, "title");
      subtitle = gtk_label_new(NULL);
      gtk_widget_add_css_class(subtitle, "subtitle");
      gtk_widget_set_visible(subtitle, FALSE);
      gtk_box_append(GTK_BOX(box), title);
      gtk_box_append(GTK_BOX(box), subtitle);
      g_object_set_data(G_OBJECT(box), "nsp-title", title);
      g_object_set_data(G_OBJECT(box), "nsp-subtitle", subtitle);
      gtk_header_bar_set_title_widget(bar, box);
    }
  return g_object_get_data(G_OBJECT(box), (sub) ? "nsp-subtitle" : "nsp-title");
}

void nsp_gtk_header_bar_set_title(GtkHeaderBar *bar, const char *title)
{
  gtk_label_set_text(GTK_LABEL(nsp_header_bar_title_label(bar, FALSE)), title);
}

void nsp_gtk_header_bar_set_subtitle(GtkHeaderBar *bar, const char *subtitle)
{
  GtkWidget *label = nsp_header_bar_title_label(bar, TRUE);
  gtk_label_set_text(GTK_LABEL(label), subtitle);
  gtk_widget_set_visible(label, subtitle != NULL && subtitle[0] != '\0');
}

/* gtk_container_get_children: the children of any widget */

GList *nsp_gtk_widget_get_children(GtkWidget *w)
{
  GList *l = NULL;
  GtkWidget *c;
  for ( c = gtk_widget_get_last_child(w) ; c != NULL ; c = gtk_widget_get_prev_sibling(c))
    l = g_list_prepend(l, c);
  return l;
}
