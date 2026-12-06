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

#include <math.h>
#include <nsp/object.h>
#include <nsp/hash.h>
#include <nsp/matrix.h>

typedef struct { const char *name; double value; } nsp_gtk4_constant;

static const nsp_gtk4_constant nsp_gtk4_compat_constants[] = {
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
  /* gtk3 GtkTargetFlags of drag targets (ignored by gtk4) */
  {"TARGET_SAME_APP", 1 << 0}, {"TARGET_SAME_WIDGET", 1 << 1},
  {"TARGET_OTHER_APP", 1 << 2}, {"TARGET_OTHER_WIDGET", 1 << 3},
  {NULL, 0}
};

static int nsp_gtk4_add_constants(NspHash *table, const nsp_gtk4_constant *tab)
{
  int i;
  for ( i = 0 ; tab[i].name != NULL ; i++)
    {
      NspObject *obj;
      if ( nsp_hash_find(table, tab[i].name, &obj) == OK ) continue;
      obj = (NspObject *) nsp_matrix_create_from_doubles(tab[i].name, 1, 1, tab[i].value);
      if ( obj == NULL ) return FAIL;
      if ( nsp_hash_enter(table, obj) == FAIL ) return FAIL;
    }
  return OK;
}

int nsp_gtk4_compat_add_constants(void *t)
{
  return nsp_gtk4_add_constants(t, nsp_gtk4_compat_constants);
}

/* gtk3 GDK constants: event masks (gtk_widget_add_events has no effect)
 * and the type of the emulated configure event.
 */

static const nsp_gtk4_constant nsp_gtk4_compat_gdk_constants[] = {
  {"EXPOSURE_MASK", 1 << 1}, {"POINTER_MOTION_MASK", 1 << 2},
  {"POINTER_MOTION_HINT_MASK", 1 << 3}, {"BUTTON_MOTION_MASK", 1 << 4},
  {"BUTTON1_MOTION_MASK", 1 << 5}, {"BUTTON2_MOTION_MASK", 1 << 6},
  {"BUTTON3_MOTION_MASK", 1 << 7}, {"BUTTON_PRESS_MASK", 1 << 8},
  {"BUTTON_RELEASE_MASK", 1 << 9}, {"KEY_PRESS_MASK", 1 << 10},
  {"KEY_RELEASE_MASK", 1 << 11}, {"ENTER_NOTIFY_MASK", 1 << 12},
  {"LEAVE_NOTIFY_MASK", 1 << 13}, {"FOCUS_CHANGE_MASK", 1 << 14},
  {"STRUCTURE_MASK", 1 << 15}, {"PROPERTY_CHANGE_MASK", 1 << 16},
  {"VISIBILITY_NOTIFY_MASK", 1 << 17}, {"PROXIMITY_IN_MASK", 1 << 18},
  {"PROXIMITY_OUT_MASK", 1 << 19}, {"SUBSTRUCTURE_MASK", 1 << 20},
  {"SCROLL_MASK", 1 << 21}, {"TOUCH_MASK", 1 << 22},
  {"SMOOTH_SCROLL_MASK", 1 << 23}, {"ALL_EVENTS_MASK", 0x3FFFFFE},
  {"CONFIGURE", 22},
  {NULL, 0}
};

int nsp_gtk4_compat_add_gdk_constants(void *t)
{
  return nsp_gtk4_add_constants(t, nsp_gtk4_compat_gdk_constants);
}

/* gtk3 signals used by the scripts (connect in src/gtk3/gobject.c):
 * - clicked of a check button: toggled;
 * - delete_event, delete-event of a window: close-request (the callback
 *   gets the window only, it returns TRUE to keep the window);
 * - draw of a drawing area: the draw function of the area, the callback
 *   gets the area and the cairo context (as the gtk3 signal).
 * - the event signals (button-press-event, key-press-event, ...):
 *   an event controller is added to the widget and the callback gets
 *   the widget and the event given as a hash table with the gtk3 event
 *   fields (type, x, y, button, state, time, keyval, ...). A callback
 *   which returns %t stops the event (claims the click or the key).
 *   Names with '_' are accepted (button_press_event).
 */

#include <cairo-gobject.h>

extern GType nsp_object_boxed_get_type(void);

const char *nsp_gtk4_signal_alias(GObject *obj, const char *name)
{
  if ( GTK_IS_WINDOW(obj) && ( strcmp(name, "delete_event") == 0 || strcmp(name, "delete-event") == 0))
    return "close-request";
  if ( GTK_IS_CHECK_BUTTON(obj) && strcmp(name, "clicked") == 0 )
    return "toggled";
  return name;
}

typedef enum {
  NSP_EV_NONE, NSP_EV_DRAW, NSP_EV_BUTTON_PRESS, NSP_EV_BUTTON_RELEASE,
  NSP_EV_MOTION, NSP_EV_ENTER, NSP_EV_LEAVE, NSP_EV_KEY_PRESS,
  NSP_EV_KEY_RELEASE, NSP_EV_SCROLL, NSP_EV_CONFIGURE, NSP_EV_WINDOW_CONFIGURE,
  NSP_EV_MONTH_CHANGED, NSP_EV_DOUBLE_CLICK, NSP_EV_IGNORED, NSP_EV_FORMAT_VALUE
} nsp_gtk4_ev;

static nsp_gtk4_ev nsp_gtk4_signal_kind(GObject *obj, const char *name)
{
  static const struct { const char *name; nsp_gtk4_ev kind; } tab[] = {
    {"button-press-event", NSP_EV_BUTTON_PRESS},
    {"button-release-event", NSP_EV_BUTTON_RELEASE},
    {"event-after", NSP_EV_BUTTON_RELEASE},
    {"motion-notify-event", NSP_EV_MOTION},
    {"enter-notify-event", NSP_EV_ENTER},
    {"leave-notify-event", NSP_EV_LEAVE},
    {"key-press-event", NSP_EV_KEY_PRESS},
    {"key-release-event", NSP_EV_KEY_RELEASE},
    {"scroll-event", NSP_EV_SCROLL},
    {NULL, NSP_EV_NONE}
  };
  char buf[64];
  int i;
  if ( ! GTK_IS_WIDGET(obj) || strlen(name) >= sizeof(buf)) return NSP_EV_NONE;
  for ( i = 0 ; name[i] != '\0' ; i++) buf[i] = (name[i] == '_') ? '-' : name[i];
  buf[i] = '\0';
  if ( GTK_IS_DRAWING_AREA(obj) && strcmp(buf, "draw") == 0 ) return NSP_EV_DRAW;
  if ( GTK_IS_DRAWING_AREA(obj) && strcmp(buf, "configure-event") == 0 ) return NSP_EV_CONFIGURE;
  if ( GTK_IS_WINDOW(obj) && strcmp(buf, "configure-event") == 0 ) return NSP_EV_WINDOW_CONFIGURE;
  if ( GTK_IS_CALENDAR(obj) && strcmp(buf, "month-changed") == 0 ) return NSP_EV_MONTH_CHANGED;
  if ( GTK_IS_SCALE(obj) && strcmp(buf, "format-value") == 0 ) return NSP_EV_FORMAT_VALUE;
  /* gtk3 signals without gtk4 equivalent: accepted, never emitted */
  if ( GTK_IS_FILE_CHOOSER(obj) && ( strcmp(buf, "selection-changed") == 0
				    || strcmp(buf, "update-preview") == 0
				    || strcmp(buf, "file-activated") == 0
				    || strcmp(buf, "current-folder-changed") == 0
				    || strcmp(buf, "confirm-overwrite") == 0))
    return NSP_EV_IGNORED;
  if ( GTK_IS_CALENDAR(obj) && strcmp(buf, "day-selected-double-click") == 0 ) return NSP_EV_DOUBLE_CLICK;
  for ( i = 0 ; tab[i].name != NULL ; i++)
    if ( strcmp(buf, tab[i].name) == 0 ) return tab[i].kind;
  return NSP_EV_NONE;
}

int nsp_gtk4_signal_is_emulated(GObject *obj, const char *name)
{
  return nsp_gtk4_signal_kind(obj, name) != NSP_EV_NONE;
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

static void nsp_gtk4_closure_notify(gpointer data, GClosure *unused)
{
  g_closure_unref((GClosure *) data);
}

/* the gtk3 event given to the callbacks */

static NspHash *nsp_gtk4_event_new(int type, GtkEventController *ctrl)
{
  NspHash *ev = nsp_hash_create(NVOID, 16);
  NspObject *obj;
  if ( ev == NULL ) return NULL;
  if ((obj = (NspObject *) nsp_matrix_create_from_doubles("type", 1, 1, (double) type)) != NULL)
    nsp_hash_enter(ev, obj);
  if ( ctrl != NULL )
    {
      double state = gtk_event_controller_get_current_event_state(ctrl);
      double time = gtk_event_controller_get_current_event_time(ctrl);
      if ((obj = (NspObject *) nsp_matrix_create_from_doubles("state", 1, 1, state)) != NULL)
	nsp_hash_enter(ev, obj);
      if ((obj = (NspObject *) nsp_matrix_create_from_doubles("time", 1, 1, time)) != NULL)
	nsp_hash_enter(ev, obj);
    }
  return ev;
}

static void nsp_gtk4_event_set(NspHash *ev, const char *name, double val)
{
  NspObject *obj;
  if ( ev == NULL ) return;
  if ((obj = (NspObject *) nsp_matrix_create_from_doubles(name, 1, 1, val)) != NULL)
    nsp_hash_enter(ev, obj);
}

/* calls the nsp callback with (widget, event): returns the value
 * returned by the callback (FALSE if none). The event is freed.
 */

static gboolean nsp_gtk4_event_invoke(GClosure *closure, GtkWidget *widget, NspHash *ev)
{
  GValue params[2] = { G_VALUE_INIT, G_VALUE_INIT };
  GValue ret = G_VALUE_INIT;
  gboolean val;
  if ( ev == NULL ) return FALSE;
  g_value_init(&params[0], G_OBJECT_TYPE(widget));
  g_value_set_object(&params[0], widget);
  g_value_init(&params[1], nsp_object_boxed_get_type());
  g_value_take_boxed(&params[1], ev);
  g_value_init(&ret, G_TYPE_BOOLEAN);
  g_closure_invoke(closure, &ret, 2, params, NULL);
  val = g_value_get_boolean(&ret);
  g_value_unset(&params[0]);
  g_value_unset(&params[1]);
  g_value_unset(&ret);
  return val;
}

#define NSP_CTRL_WIDGET(c) gtk_event_controller_get_widget(GTK_EVENT_CONTROLLER(c))

static void nsp_gtk4_click(GtkGestureClick *g, int n_press, double x, double y,
			   GClosure *closure, int type)
{
  NspHash *ev = nsp_gtk4_event_new(type, GTK_EVENT_CONTROLLER(g));
  nsp_gtk4_event_set(ev, "x", x);
  nsp_gtk4_event_set(ev, "y", y);
  nsp_gtk4_event_set(ev, "button", gtk_gesture_single_get_current_button(GTK_GESTURE_SINGLE(g)));
  nsp_gtk4_event_set(ev, "n_press", n_press);
  if ( nsp_gtk4_event_invoke(closure, NSP_CTRL_WIDGET(g), ev) )
    gtk_gesture_set_state(GTK_GESTURE(g), GTK_EVENT_SEQUENCE_CLAIMED);
}

static void nsp_gtk4_pressed(GtkGestureClick *g, int n_press, double x, double y, gpointer data)
{
  nsp_gtk4_click(g, n_press, x, y, data, GDK_BUTTON_PRESS);
}

static void nsp_gtk4_released(GtkGestureClick *g, int n_press, double x, double y, gpointer data)
{
  nsp_gtk4_click(g, n_press, x, y, data, GDK_BUTTON_RELEASE);
}

static void nsp_gtk4_motion_ev(GtkEventControllerMotion *c, double x, double y,
			       GClosure *closure, int type)
{
  NspHash *ev = nsp_gtk4_event_new(type, GTK_EVENT_CONTROLLER(c));
  nsp_gtk4_event_set(ev, "x", x);
  nsp_gtk4_event_set(ev, "y", y);
  nsp_gtk4_event_invoke(closure, NSP_CTRL_WIDGET(c), ev);
}

static void nsp_gtk4_motion(GtkEventControllerMotion *c, double x, double y, gpointer data)
{
  nsp_gtk4_motion_ev(c, x, y, data, GDK_MOTION_NOTIFY);
}

static void nsp_gtk4_enter(GtkEventControllerMotion *c, double x, double y, gpointer data)
{
  nsp_gtk4_motion_ev(c, x, y, data, GDK_ENTER_NOTIFY);
}

static void nsp_gtk4_leave(GtkEventControllerMotion *c, gpointer data)
{
  NspHash *ev = nsp_gtk4_event_new(GDK_LEAVE_NOTIFY, GTK_EVENT_CONTROLLER(c));
  nsp_gtk4_event_invoke(data, NSP_CTRL_WIDGET(c), ev);
}

static gboolean nsp_gtk4_key(GtkEventControllerKey *c, guint keyval, guint keycode,
			     GdkModifierType state, GClosure *closure, int type)
{
  NspHash *ev = nsp_gtk4_event_new(type, GTK_EVENT_CONTROLLER(c));
  nsp_gtk4_event_set(ev, "keyval", keyval);
  nsp_gtk4_event_set(ev, "hardware_keycode", keycode);
  nsp_gtk4_event_set(ev, "state", state);
  return nsp_gtk4_event_invoke(closure, NSP_CTRL_WIDGET(c), ev);
}

static gboolean nsp_gtk4_key_pressed(GtkEventControllerKey *c, guint keyval, guint keycode,
				     GdkModifierType state, gpointer data)
{
  return nsp_gtk4_key(c, keyval, keycode, state, data, GDK_KEY_PRESS);
}

static void nsp_gtk4_key_released(GtkEventControllerKey *c, guint keyval, guint keycode,
				  GdkModifierType state, gpointer data)
{
  nsp_gtk4_key(c, keyval, keycode, state, data, GDK_KEY_RELEASE);
}

static gboolean nsp_gtk4_scroll(GtkEventControllerScroll *c, double dx, double dy, gpointer data)
{
  NspHash *ev = nsp_gtk4_event_new(GDK_SCROLL, GTK_EVENT_CONTROLLER(c));
  int direction;
  if ( fabs(dy) >= fabs(dx) )
    direction = (dy < 0) ? GDK_SCROLL_UP : GDK_SCROLL_DOWN;
  else
    direction = (dx < 0) ? GDK_SCROLL_LEFT : GDK_SCROLL_RIGHT;
  nsp_gtk4_event_set(ev, "direction", direction);
  nsp_gtk4_event_set(ev, "delta_x", dx);
  nsp_gtk4_event_set(ev, "delta_y", dy);
  return nsp_gtk4_event_invoke(data, NSP_CTRL_WIDGET(c), ev);
}

static void nsp_gtk4_resize(GtkDrawingArea *area, int width, int height, gpointer data)
{
  NspHash *ev = nsp_gtk4_event_new(22, NULL); /* GDK.CONFIGURE in gtk3 */
  nsp_gtk4_event_set(ev, "x", 0);
  nsp_gtk4_event_set(ev, "y", 0);
  nsp_gtk4_event_set(ev, "width", width);
  nsp_gtk4_event_set(ev, "height", height);
  nsp_gtk4_event_invoke(data, GTK_WIDGET(area), ev);
}

/* configure-event of a window: the default size of a gtk4 window
 * follows its size */

static void nsp_gtk4_window_size(GObject *win, GParamSpec *pspec, gpointer data)
{
  NspHash *ev = nsp_gtk4_event_new(22, NULL); /* GDK.CONFIGURE in gtk3 */
  int width, height;
  gtk_window_get_default_size(GTK_WINDOW(win), &width, &height);
  nsp_gtk4_event_set(ev, "x", 0);
  nsp_gtk4_event_set(ev, "y", 0);
  nsp_gtk4_event_set(ev, "width", width);
  nsp_gtk4_event_set(ev, "height", height);
  nsp_gtk4_event_invoke(data, GTK_WIDGET(win), ev);
}

/* calls the nsp callback with the object only (gtk3 signals without
 * arguments) */

static void nsp_gtk4_invoke_object(GClosure *closure, GObject *obj)
{
  GValue param = G_VALUE_INIT;
  g_value_init(&param, G_OBJECT_TYPE(obj));
  g_value_set_object(&param, obj);
  g_closure_invoke(closure, NULL, 1, &param, NULL);
  g_value_unset(&param);
}

/* month-changed of a calendar: notify::month and notify::year */

static void nsp_gtk4_month_changed(GObject *obj, GParamSpec *pspec, gpointer data)
{
  nsp_gtk4_invoke_object(data, obj);
}

/* day-selected-double-click of a calendar: a double click */

static void nsp_gtk4_double_click(GtkGestureClick *g, int n_press, double x, double y, gpointer data)
{
  if ( n_press == 2 ) nsp_gtk4_invoke_object(data, G_OBJECT(NSP_CTRL_WIDGET(g)));
}

/* format-value of a scale: the format function of the scale, the
 * callback gets (scale, value) and returns a string */

static char *nsp_gtk4_format_value(GtkScale *scale, double value, gpointer data)
{
  GValue params[2] = { G_VALUE_INIT, G_VALUE_INIT };
  GValue ret = G_VALUE_INIT;
  char *str;
  g_value_init(&params[0], G_OBJECT_TYPE(scale));
  g_value_set_object(&params[0], scale);
  g_value_init(&params[1], G_TYPE_DOUBLE);
  g_value_set_double(&params[1], value);
  g_value_init(&ret, G_TYPE_STRING);
  g_closure_invoke(data, &ret, 2, params, NULL);
  str = (g_value_get_string(&ret) != NULL) ? g_strdup(g_value_get_string(&ret))
    : g_strdup_printf("%g", value);
  g_value_unset(&params[0]);
  g_value_unset(&params[1]);
  g_value_unset(&ret);
  return str;
}

guint nsp_gtk4_signal_connect(GObject *obj, const char *name, GClosure *closure)
{
  nsp_gtk4_ev kind = nsp_gtk4_signal_kind(obj, name);
  GtkEventController *ctrl = NULL;
  const char *signal = NULL;
  GCallback cb = NULL;
  gulong id;
  g_closure_ref(closure);
  g_closure_sink(closure);
  switch ( kind )
    {
    case NSP_EV_NONE:
    case NSP_EV_IGNORED:
      g_closure_unref(closure);
      return 0;
    case NSP_EV_DRAW:
      gtk_drawing_area_set_draw_func(GTK_DRAWING_AREA(obj), nsp_gtk4_draw_func,
				     closure, nsp_gtk4_closure_unref);
      gtk_widget_queue_draw(GTK_WIDGET(obj));
      return 0;
    case NSP_EV_CONFIGURE:
      return g_signal_connect_data(obj, "resize", G_CALLBACK(nsp_gtk4_resize),
				   closure, nsp_gtk4_closure_notify, 0);
    case NSP_EV_WINDOW_CONFIGURE:
      g_closure_ref(closure);
      g_signal_connect_data(obj, "notify::default-height", G_CALLBACK(nsp_gtk4_window_size),
			    closure, nsp_gtk4_closure_notify, 0);
      return g_signal_connect_data(obj, "notify::default-width", G_CALLBACK(nsp_gtk4_window_size),
				   closure, nsp_gtk4_closure_notify, 0);
    case NSP_EV_FORMAT_VALUE:
      gtk_scale_set_format_value_func(GTK_SCALE(obj), nsp_gtk4_format_value,
				      closure, nsp_gtk4_closure_unref);
      return 0;
    case NSP_EV_MONTH_CHANGED:
      g_closure_ref(closure);
      g_signal_connect_data(obj, "notify::year", G_CALLBACK(nsp_gtk4_month_changed),
			    closure, nsp_gtk4_closure_notify, 0);
      return g_signal_connect_data(obj, "notify::month", G_CALLBACK(nsp_gtk4_month_changed),
				   closure, nsp_gtk4_closure_notify, 0);
    case NSP_EV_DOUBLE_CLICK:
      ctrl = GTK_EVENT_CONTROLLER(gtk_gesture_click_new());
      signal = "pressed";
      cb = G_CALLBACK(nsp_gtk4_double_click);
      break;
    case NSP_EV_BUTTON_PRESS:
    case NSP_EV_BUTTON_RELEASE:
      ctrl = GTK_EVENT_CONTROLLER(gtk_gesture_click_new());
      gtk_gesture_single_set_button(GTK_GESTURE_SINGLE(ctrl), 0);
      gtk_event_controller_set_propagation_phase(ctrl, GTK_PHASE_CAPTURE);
      signal = (kind == NSP_EV_BUTTON_PRESS) ? "pressed" : "released";
      cb = (kind == NSP_EV_BUTTON_PRESS) ? G_CALLBACK(nsp_gtk4_pressed) : G_CALLBACK(nsp_gtk4_released);
      break;
    case NSP_EV_MOTION:
    case NSP_EV_ENTER:
    case NSP_EV_LEAVE:
      ctrl = gtk_event_controller_motion_new();
      signal = (kind == NSP_EV_MOTION) ? "motion" : (kind == NSP_EV_ENTER) ? "enter" : "leave";
      cb = (kind == NSP_EV_MOTION) ? G_CALLBACK(nsp_gtk4_motion)
	: (kind == NSP_EV_ENTER) ? G_CALLBACK(nsp_gtk4_enter) : G_CALLBACK(nsp_gtk4_leave);
      break;
    case NSP_EV_KEY_PRESS:
    case NSP_EV_KEY_RELEASE:
      ctrl = gtk_event_controller_key_new();
      gtk_event_controller_set_propagation_phase(ctrl, GTK_PHASE_CAPTURE);
      signal = (kind == NSP_EV_KEY_PRESS) ? "key-pressed" : "key-released";
      cb = (kind == NSP_EV_KEY_PRESS) ? G_CALLBACK(nsp_gtk4_key_pressed) : G_CALLBACK(nsp_gtk4_key_released);
      break;
    case NSP_EV_SCROLL:
      ctrl = gtk_event_controller_scroll_new(GTK_EVENT_CONTROLLER_SCROLL_BOTH_AXES);
      signal = "scroll";
      cb = G_CALLBACK(nsp_gtk4_scroll);
      break;
    }
  id = g_signal_connect_data(ctrl, signal, cb, closure, nsp_gtk4_closure_notify, 0);
  gtk_widget_add_controller(GTK_WIDGET(obj), ctrl);
  return id;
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

/* GtkBuilder: gtk3 builder.connect_signals[H,args]
 *
 * In gtk4 the signals of a .ui file are connected while the file is
 * read, with the closures given by the scope of the builder. The
 * builders created by nsp (gtk_builder_new*, gtk.override) get a
 * NspBuilderScope (a GtkBuilderCScope for the types) which returns
 * nsp closures without callback, recorded in the builder; they do
 * nothing until connect_signals sets their callback (H(handler)),
 * their extra arguments and the object of the signal.
 */

#include <nsp/plist.h>
#include <nsp/gtk/gobject.h>

typedef struct { GtkBuilderCScope parent; } NspBuilderScope;
typedef struct { GtkBuilderCScopeClass parent_class; } NspBuilderScopeClass;

typedef struct {
  GClosure *closure;
  char *handler;
  GObject *object;
} nsp_builder_closure;

static GtkBuilderScopeInterface *nsp_builder_scope_parent_iface = NULL;
static void nsp_builder_scope_iface_init(GtkBuilderScopeInterface *iface);

G_DEFINE_TYPE_WITH_CODE(NspBuilderScope, nsp_builder_scope, GTK_TYPE_BUILDER_CSCOPE,
			G_IMPLEMENT_INTERFACE(GTK_TYPE_BUILDER_SCOPE, nsp_builder_scope_iface_init))

static void nsp_builder_closure_free(gpointer data)
{
  nsp_builder_closure *bc = data;
  g_closure_unref(bc->closure);
  g_free(bc->handler);
  if ( bc->object != NULL) g_object_unref(bc->object);
  g_free(bc);
}

static GClosure *nsp_builder_scope_create_closure(GtkBuilderScope *self, GtkBuilder *builder,
						  const char *function_name,
						  GtkBuilderClosureFlags flags,
						  GObject *object, GError **error)
{
  GPtrArray *tab = g_object_get_data(G_OBJECT(builder), "nsp-builder-closures");
  nsp_builder_closure *bc;
  if ( tab == NULL )
    {
      tab = g_ptr_array_new_with_free_func(nsp_builder_closure_free);
      g_object_set_data_full(G_OBJECT(builder), "nsp-builder-closures", tab,
			     (GDestroyNotify) g_ptr_array_unref);
    }
  bc = g_new0(nsp_builder_closure, 1);
  bc->closure = nspg_closure_new(NULL, NULL, NULL);
  g_closure_ref(bc->closure);
  bc->handler = g_strdup(function_name);
  bc->object = (object != NULL) ? g_object_ref(object) : NULL;
  g_ptr_array_add(tab, bc);
  return bc->closure;
}

static void nsp_builder_scope_iface_init(GtkBuilderScopeInterface *iface)
{
  nsp_builder_scope_parent_iface = g_type_interface_peek_parent(iface);
  iface->create_closure = nsp_builder_scope_create_closure;
}

static void nsp_builder_scope_class_init(NspBuilderScopeClass *klass) {}
static void nsp_builder_scope_init(NspBuilderScope *self) {}

GtkBuilder *nsp_gtk_builder_new(void)
{
  GtkBuilder *builder = gtk_builder_new();
  GtkBuilderScope *scope = g_object_new(nsp_builder_scope_get_type(), NULL);
  gtk_builder_set_scope(builder, scope);
  g_object_unref(scope);
  return builder;
}

int nsp_gtk_builder_connect_signals(GtkBuilder *builder, NspHash *H, NspObject *args)
{
  GPtrArray *tab = g_object_get_data(G_OBJECT(builder), "nsp-builder-closures");
  guint i;
  if ( tab == NULL ) return OK;
  for ( i = 0 ; i < tab->len ; i++)
    {
      nsp_builder_closure *bc = g_ptr_array_index(tab, i);
      NspGClosure *pc = (NspGClosure *) bc->closure;
      NspObject *handler, *extra_args = NULL;
      if ( pc->callback != NULL ) continue; /* already connected */
      if ( nsp_hash_find_and_copy(H, bc->handler, &handler) == FAIL)
	{
	  Sciprintf("Error: in connect_signals, failed to find handler %s\n", bc->handler);
	  continue;
	}
      if ( IsNspPList(handler) == FALSE )
	{
	  Sciprintf("Error: in connect_signals, handler %s should be a function\n", bc->handler);
	  nsp_object_destroy(&handler);
	  continue;
	}
      if ( args != NULL && (extra_args = nsp_object_copy_and_name("data", args)) == NULL)
	{
	  nsp_object_destroy(&handler);
	  return FAIL;
	}
      if ( bc->object != NULL )
	{
	  NspObject *swap = (NspObject *) nspgobject_new("co_obj", bc->object);
	  if ( swap == NULL ) return FAIL;
	  pc->swap_data = swap;
	  bc->closure->derivative_flag = TRUE;
	}
      pc->callback = (NspPList *) handler;
      pc->extra_args = (NspList *) extra_args;
    }
  return OK;
}

/* gtk3 get_toplevel */

GtkWidget *nsp_gtk_widget_get_toplevel(GtkWidget *w)
{
  GtkRoot *root = gtk_widget_get_root(w);
  return (root != NULL) ? GTK_WIDGET(root) : w;
}

/* gtk3 reparent */

void nsp_gtk_widget_reparent(GtkWidget *w, GtkWidget *new_parent)
{
  GtkWidget *parent = gtk_widget_get_parent(w);
  g_object_ref(w);
  if ( parent != NULL ) nsp_gtk_container_remove(parent, w);
  nsp_gtk_container_add(new_parent, w);
  g_object_unref(w);
}

/*
 * gtk3 stock identifiers (gtk-ok, gtk-cancel, ...) used as button labels
 * by the scripts: stock items do not exist in gtk4, they are replaced by
 * the mnemonic label of the stock item. Other strings are returned unchanged.
 */

typedef struct { const char *id; const char *label; } nsp_gtk4_stock;

static const nsp_gtk4_stock nsp_gtk4_stock_items[] = {
  {"gtk-about", "_About"}, {"gtk-add", "_Add"}, {"gtk-apply", "_Apply"},
  {"gtk-cancel", "_Cancel"}, {"gtk-clear", "_Clear"}, {"gtk-close", "_Close"},
  {"gtk-copy", "_Copy"}, {"gtk-cut", "Cu_t"}, {"gtk-delete", "_Delete"},
  {"gtk-edit", "_Edit"}, {"gtk-execute", "_Execute"}, {"gtk-find", "_Find"},
  {"gtk-go-back", "_Back"}, {"gtk-go-forward", "_Forward"}, {"gtk-help", "_Help"},
  {"gtk-new", "_New"}, {"gtk-no", "_No"}, {"gtk-ok", "_OK"}, {"gtk-open", "_Open"},
  {"gtk-paste", "_Paste"}, {"gtk-preferences", "_Preferences"}, {"gtk-print", "_Print"},
  {"gtk-properties", "_Properties"}, {"gtk-quit", "_Quit"}, {"gtk-redo", "_Redo"},
  {"gtk-refresh", "_Refresh"}, {"gtk-remove", "_Remove"},
  {"gtk-revert-to-saved", "_Revert"}, {"gtk-save", "_Save"},
  {"gtk-save-as", "Save _As"}, {"gtk-stop", "_Stop"}, {"gtk-undo", "_Undo"},
  {"gtk-yes", "_Yes"},
  {NULL, NULL}
};

const char *nsp_gtk4_stock_label(const char *text)
{
  int i;
  if ( text == NULL || strncmp(text, "gtk-", 4) != 0 ) return text;
  for ( i = 0 ; nsp_gtk4_stock_items[i].id != NULL ; i++ )
    if ( strcmp(text, nsp_gtk4_stock_items[i].id) == 0 )
      return nsp_gtk4_stock_items[i].label;
  return text;
}
