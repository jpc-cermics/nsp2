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
 * Help window with WebKit2GTK: a single window with a WebKitWebView,
 * back/forward/home buttons, find in page, zoom and a button to open
 * the current page in the default system browser.
 *
 * The help is displayed in the default system browser instead of this
 * window when the environment variable NSP_HELP_BROWSER is set to
 * "system" (e.g. setenv('NSP_HELP_BROWSER','system') in nsp).
 *
 * This file provides nsp_open_webkit_window(); topic lookup and
 * thread handling are done in helpwebkit.c and the system browser
 * is handled in helpsystem.c (both must be linked too).
 *--------------------------------------------------------------------------*/

#include <string.h>
#include <gtk/gtk.h>
#include <nsp/gtkcompat.h>
#include <gdk/gdkkeysyms.h>
#if GTK_CHECK_VERSION(4,0,0)
#include <webkit/webkit.h>
#else
#include <webkit2/webkit2.h>
#endif

#include <nsp/nsp.h>
#include <nsp/sciio.h>
#include <nsp/gtksci.h>
#include <nsp/nsptcl.h> /* nsp_getenv */

int nsp_open_webkit_window (const gchar *help_path,const gchar *locale,const gchar *help_file);
extern gchar *nsp_help_file_to_uri (const gchar *help_file);
extern int nsp_help_system_browser (const gchar *help_file);

typedef struct _nsp_help_window nsp_help_window;

struct _nsp_help_window {
  GtkWidget *window;
  WebKitWebView *view;
  GtkWidget *back, *forward, *search;
  gchar *home;   /* uri of the manual main page */
  int dark;      /* -1: follow the system, 0: forced light, 1: forced dark */
};

static nsp_help_window *help_window = NULL;

static void help_update_navigation (nsp_help_window *hw)
{
  gtk_widget_set_sensitive (hw->back, webkit_web_view_can_go_back (hw->view));
  gtk_widget_set_sensitive (hw->forward, webkit_web_view_can_go_forward (hw->view));
}

static void help_load_changed (WebKitWebView *view, WebKitLoadEvent event, nsp_help_window *hw)
{
  help_update_navigation (hw);
}

static void help_title_changed (WebKitWebView *view, GParamSpec *pspec, nsp_help_window *hw)
{
  const gchar *title = webkit_web_view_get_title (view);
  gchar *str = g_strdup_printf ("Nsp help%s%s", (title && *title) ? ": " : "",
				(title) ? title : "");
  gtk_window_set_title (GTK_WINDOW (hw->window), str);
  g_free (str);
}

/* links to the web followed from a help page are opened in the system browser */

static gboolean help_decide_policy (WebKitWebView *view, WebKitPolicyDecision *decision,
				    WebKitPolicyDecisionType type, nsp_help_window *hw)
{
  WebKitNavigationAction *action;
  const gchar *uri, *current;
  if ( type != WEBKIT_POLICY_DECISION_TYPE_NAVIGATION_ACTION
       && type != WEBKIT_POLICY_DECISION_TYPE_NEW_WINDOW_ACTION )
    return FALSE;
  action = webkit_navigation_policy_decision_get_navigation_action (WEBKIT_NAVIGATION_POLICY_DECISION (decision));
  if ( ! webkit_navigation_action_is_user_gesture (action)) return FALSE;
  uri = webkit_uri_request_get_uri (webkit_navigation_action_get_request (action));
  current = webkit_web_view_get_uri (view);
  if ( uri == NULL || current == NULL ) return FALSE;
  if ( ( g_str_has_prefix (uri, "http:") || g_str_has_prefix (uri, "https:"))
       && g_str_has_prefix (current, "file:"))
    {
      webkit_policy_decision_ignore (decision);
      nsp_help_system_browser (uri);
      return TRUE;
    }
  return FALSE;
}

static void help_back_cb (GtkWidget *w, nsp_help_window *hw) { webkit_web_view_go_back (hw->view); }
static void help_forward_cb (GtkWidget *w, nsp_help_window *hw) { webkit_web_view_go_forward (hw->view); }

static void help_home_cb (GtkWidget *w, nsp_help_window *hw)
{
  if ( hw->home != NULL ) webkit_web_view_load_uri (hw->view, hw->home);
}

static void help_system_cb (GtkWidget *w, nsp_help_window *hw)
{
  const gchar *uri = webkit_web_view_get_uri (hw->view);
  if ( uri != NULL ) nsp_help_system_browser (uri);
}

/* light/dark theme of the page: the manual css follows prefers-color-scheme,
 * a user style sheet (with !important) overrides it for this view only.
 */

static const char *help_dark_css =
  "html, body { color-scheme: dark !important; }\n"
  "img[src^=\"manual\"] { filter: invert(1) !important; }\n"
  ".paragraphHead, .likeparagraphHead, h4, h3, h2, .likesubsectionHead,"
  ".itemdesc, .bitem { color: #9db7ff !important; }\n";
static const char *help_light_css =
  "html, body { color-scheme: light !important; }\n"
  "img[src^=\"manual\"] { filter: none !important; }\n"
  ".paragraphHead, .likeparagraphHead, h4, h3, h2, .likesubsectionHead,"
  ".itemdesc, .bitem { color: #000066 !important; }\n";

static gboolean help_system_is_dark (void)
{
  gboolean dark = FALSE;
  gchar *theme = NULL;
  GtkSettings *settings = gtk_settings_get_default ();
  if ( settings == NULL ) return FALSE;
  g_object_get (settings, "gtk-application-prefer-dark-theme", &dark,
		"gtk-theme-name", &theme, NULL);
  if ( theme != NULL && strstr (theme, "dark") != NULL ) dark = TRUE;
  g_free (theme);
  return dark;
}

static void help_apply_theme (nsp_help_window *hw)
{
  WebKitUserContentManager *ucm = webkit_web_view_get_user_content_manager (hw->view);
  WebKitUserStyleSheet *sheet;
  webkit_user_content_manager_remove_all_style_sheets (ucm);
  if ( hw->dark < 0 ) return;
  sheet = webkit_user_style_sheet_new ((hw->dark) ? help_dark_css : help_light_css,
				       WEBKIT_USER_CONTENT_INJECT_ALL_FRAMES,
				       WEBKIT_USER_STYLE_LEVEL_USER, NULL, NULL);
  webkit_user_content_manager_add_style_sheet (ucm, sheet);
  webkit_user_style_sheet_unref (sheet);
  /* make sure the page already displayed is restyled */
  webkit_web_view_reload (hw->view);
}

static void help_theme_cb (GtkWidget *w, nsp_help_window *hw)
{
  if ( hw->dark < 0 ) hw->dark = ! help_system_is_dark ();
  else hw->dark = ! hw->dark;
  help_apply_theme (hw);
}

static void help_zoom (nsp_help_window *hw, double factor)
{
  double level = (factor == 0) ? 1.0 : webkit_web_view_get_zoom_level (hw->view) * factor;
  webkit_web_view_set_zoom_level (hw->view, CLAMP (level, 0.3, 5.0));
}

static void help_zoom_in_cb (GtkWidget *w, nsp_help_window *hw) { help_zoom (hw, 1.2); }
static void help_zoom_out_cb (GtkWidget *w, nsp_help_window *hw) { help_zoom (hw, 1/1.2); }

/* find in page */

static void help_search (nsp_help_window *hw, gboolean backward)
{
  WebKitFindController *fc = webkit_web_view_get_find_controller (hw->view);
  const gchar *text = nsp_entry_get_text (hw->search);
  if ( text == NULL || *text == '\0' )
    {
      webkit_find_controller_search_finish (fc);
      return;
    }
  if ( g_strcmp0 (webkit_find_controller_get_search_text (fc), text) != 0 )
    webkit_find_controller_search (fc, text,
				   WEBKIT_FIND_OPTIONS_CASE_INSENSITIVE | WEBKIT_FIND_OPTIONS_WRAP_AROUND,
				   G_MAXUINT);
  else if ( backward )
    webkit_find_controller_search_previous (fc);
  else
    webkit_find_controller_search_next (fc);
}

static void help_search_changed_cb (GtkSearchEntry *entry, nsp_help_window *hw)
{
  help_search (hw, FALSE);
}

static void help_search_next_cb (GtkSearchEntry *entry, nsp_help_window *hw) { help_search (hw, FALSE); }
static void help_search_previous_cb (GtkSearchEntry *entry, nsp_help_window *hw) { help_search (hw, TRUE); }

static void help_search_stop_cb (GtkSearchEntry *entry, nsp_help_window *hw)
{
  nsp_entry_set_text (hw->search, "");
  webkit_find_controller_search_finish (webkit_web_view_get_find_controller (hw->view));
  gtk_widget_grab_focus (GTK_WIDGET (hw->view));
}

/* keyboard shortcuts */

static gboolean help_key (guint keyval, GdkModifierType state, nsp_help_window *hw)
{
  guint mods = state & gtk_accelerator_get_default_mod_mask ();
#if GTK_CHECK_VERSION(4,0,0)
  if ( mods == GDK_ALT_MASK )
#else
  if ( mods == GDK_MOD1_MASK )
#endif
    {
      switch (keyval)
	{
	case GDK_KEY_Left: webkit_web_view_go_back (hw->view); return TRUE;
	case GDK_KEY_Right: webkit_web_view_go_forward (hw->view); return TRUE;
	case GDK_KEY_Home: help_home_cb (NULL, hw); return TRUE;
	}
    }
  if ( mods == GDK_CONTROL_MASK || mods == (GDK_CONTROL_MASK|GDK_SHIFT_MASK) )
    {
      switch (keyval)
	{
	case GDK_KEY_f: case GDK_KEY_F:
	  gtk_widget_grab_focus (hw->search); return TRUE;
	case GDK_KEY_w: case GDK_KEY_W:
	  nsp_widget_destroy (hw->window); return TRUE;
	case GDK_KEY_plus: case GDK_KEY_equal: case GDK_KEY_KP_Add:
	  help_zoom (hw, 1.2); return TRUE;
	case GDK_KEY_minus: case GDK_KEY_KP_Subtract:
	  help_zoom (hw, 1/1.2); return TRUE;
	case GDK_KEY_0: case GDK_KEY_KP_0:
	  help_zoom (hw, 0); return TRUE;
	}
    }
  return FALSE;
}

#if GTK_CHECK_VERSION(4,0,0)
static gboolean help_key_press_cb (GtkEventControllerKey *controller, guint keyval, guint keycode,
				   GdkModifierType state, nsp_help_window *hw)
{
  return help_key (keyval, state, hw);
}
#else
static gboolean help_key_press_cb (GtkWidget *widget, GdkEventKey *event, nsp_help_window *hw)
{
  return help_key (event->keyval, event->state, hw);
}
#endif

static void help_destroy_cb (GtkWidget *widget, nsp_help_window *hw)
{
  g_free (hw->home);
  g_free (hw);
  help_window = NULL;
}

static GtkWidget *help_button (const gchar *icon, const gchar *tooltip, GCallback cb,
			       nsp_help_window *hw)
{
#if GTK_CHECK_VERSION(4,0,0)
  GtkWidget *button = gtk_button_new_from_icon_name (icon);
#else
  GtkWidget *button = gtk_button_new_from_icon_name (icon, GTK_ICON_SIZE_BUTTON);
#endif
  gtk_widget_set_tooltip_text (button, tooltip);
  gtk_widget_set_focus_on_click (button, FALSE);
  g_signal_connect (button, "clicked", cb, hw);
  return button;
}

static void help_box_linked (GtkWidget *box)
{
#if GTK_CHECK_VERSION(4,0,0)
  gtk_widget_add_css_class (box, "linked");
#else
  gtk_style_context_add_class (gtk_widget_get_style_context (box), GTK_STYLE_CLASS_LINKED);
#endif
}

static nsp_help_window *help_window_new (const gchar *home)
{
  nsp_help_window *hw = g_new0 (nsp_help_window, 1);
  GtkWidget *vbox, *bar, *nav;

  hw->home = (home != NULL) ? g_strdup (home) : NULL;
  hw->dark = -1;
  hw->window = nsp_window_new ();
  gtk_window_set_title (GTK_WINDOW (hw->window), "Nsp help");
  gtk_window_set_default_size (GTK_WINDOW (hw->window), 900, 700);

  hw->view = WEBKIT_WEB_VIEW (webkit_web_view_new ());

  /* tool bar */
  bar = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 6);
  nsp_container_set_border_width (bar, 4);
  nav = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 0);
  help_box_linked (nav);
  hw->back = help_button ("go-previous-symbolic", "Back (Alt+Left)", G_CALLBACK (help_back_cb), hw);
  hw->forward = help_button ("go-next-symbolic", "Forward (Alt+Right)", G_CALLBACK (help_forward_cb), hw);
  nsp_box_pack_start (GTK_BOX (nav), hw->back, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (nav), hw->forward, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (bar), nav, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (bar),
		      help_button ("go-home-symbolic", "Manual contents (Alt+Home)",
				   G_CALLBACK (help_home_cb), hw), FALSE, FALSE, 0);
  hw->search = gtk_search_entry_new ();
  g_object_set (hw->search, "placeholder-text", "Find in page (Ctrl+F)", NULL);
  nsp_box_pack_start (GTK_BOX (bar), hw->search, TRUE, TRUE, 0);
  nav = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 0);
  help_box_linked (nav);
  nsp_box_pack_start (GTK_BOX (nav),
		      help_button ("zoom-out-symbolic", "Zoom out (Ctrl+-)",
				   G_CALLBACK (help_zoom_out_cb), hw), FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (nav),
		      help_button ("zoom-in-symbolic", "Zoom in (Ctrl++)",
				   G_CALLBACK (help_zoom_in_cb), hw), FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (bar), nav, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (bar),
		      help_button ("weather-clear-night-symbolic", "Switch light/dark theme",
				   G_CALLBACK (help_theme_cb), hw), FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (bar),
		      help_button ("web-browser-symbolic", "Open this page in the system browser",
				   G_CALLBACK (help_system_cb), hw), FALSE, FALSE, 0);

  vbox = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0);
  nsp_box_pack_start (GTK_BOX (vbox), bar, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (vbox), GTK_WIDGET (hw->view), TRUE, TRUE, 0);
  nsp_container_add (hw->window, vbox);

  g_signal_connect (hw->view, "load-changed", G_CALLBACK (help_load_changed), hw);
  g_signal_connect (hw->view, "notify::title", G_CALLBACK (help_title_changed), hw);
  g_signal_connect (hw->view, "decide-policy", G_CALLBACK (help_decide_policy), hw);
  g_signal_connect (hw->search, "search-changed", G_CALLBACK (help_search_changed_cb), hw);
  g_signal_connect (hw->search, "activate", G_CALLBACK (help_search_next_cb), hw);
  g_signal_connect (hw->search, "next-match", G_CALLBACK (help_search_next_cb), hw);
  g_signal_connect (hw->search, "previous-match", G_CALLBACK (help_search_previous_cb), hw);
  g_signal_connect (hw->search, "stop-search", G_CALLBACK (help_search_stop_cb), hw);
#if GTK_CHECK_VERSION(4,0,0)
  {
    GtkEventController *keys = gtk_event_controller_key_new ();
    gtk_event_controller_set_propagation_phase (keys, GTK_PHASE_CAPTURE);
    g_signal_connect (keys, "key-pressed", G_CALLBACK (help_key_press_cb), hw);
    gtk_widget_add_controller (hw->window, keys);
  }
#else
  g_signal_connect (hw->window, "key-press-event", G_CALLBACK (help_key_press_cb), hw);
#endif
  g_signal_connect (hw->window, "destroy", G_CALLBACK (help_destroy_cb), hw);

  help_update_navigation (hw);
  nsp_widget_show_all (hw->window);
  gtk_widget_grab_focus (GTK_WIDGET (hw->view));
  return hw;
}

static gboolean help_use_system_browser (void)
{
  const char *str = nsp_getenv ("NSP_HELP_BROWSER");
  return ( str != NULL && g_ascii_strcasecmp (str, "system") == 0 );
}

/* help_path: the man html directory, help_file: an uri or a file name
 * possibly followed by an anchor.
 */

int nsp_open_webkit_window (const gchar *help_path,const gchar *locale,const gchar *help_file)
{
  gchar *uri;
  if ( help_file == NULL || help_file[0] == '\0') return 0;
  if ( help_use_system_browser ()) return nsp_help_system_browser (help_file);
  if ((uri = nsp_help_file_to_uri (help_file)) == NULL) return 1;
  if ( help_window == NULL )
    {
      gchar *home = NULL;
      if ( help_path != NULL )
	{
	  gchar *file = g_build_filename (help_path, "generated", "manual.html", NULL);
	  home = nsp_help_file_to_uri (file);
	  g_free (file);
	}
      help_window = help_window_new (home);
      g_free (home);
    }
  webkit_web_view_load_uri (help_window->view, uri);
  g_free (uri);
  gtk_window_present (GTK_WINDOW (help_window->window));
  return 0;
}
