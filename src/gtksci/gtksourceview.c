/* -*- Mode: C;
 *  test-widget.c
 *
 *  Copyright (C) 2001 -  Mikael Hermansson<tyan@linux.se>
 *  Copyright (C) 2003 - Gustavo Giraldez <gustavo.giraldez@gmx.net>
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, write to the Free Software
 *  Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *
 *  This file is a modified version of the test-widget.c file of gtksourceview
 *  with added functionality for nsp. Some of them inherited from testext.c demo file
 *  from the gtk distribution (see gtktextview.c).
 *  Copyright (C) 2010-2019 Jean-Philippe Chancelier Enpc/Cermics
 *
 */

#include <stdio.h>
#include <sys/stat.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <nsp/nsp.h>
#include <gtk/gtk.h>
#include <nsp/gtkcompat.h>

#if GTK_CHECK_VERSION(4,0,0)
/* gtksourceview-5: irreversible actions of the text buffer */
#define gtk_source_buffer_begin_not_undoable_action(b) gtk_text_buffer_begin_irreversible_action (GTK_TEXT_BUFFER (b))
#define gtk_source_buffer_end_not_undoable_action(b) gtk_text_buffer_end_irreversible_action (GTK_TEXT_BUFFER (b))
#endif
#include <gdk/gdkkeysyms.h>
#include <gio/gio.h>
#include <glib/gstdio.h>
#include <gtksourceview/gtksource.h>

#define gtk_source_iter_forward_search gtk_text_iter_forward_search
#define GtkSourceSearchFlags GtkTextSearchFlags
#define GTK_SOURCE_SEARCH_CASE_INSENSITIVE GTK_TEXT_SEARCH_TEXT_ONLY

#ifdef HAVE_GTKSOURCEVIEW_GUTTER
#include <gtksourceview/gtksourcegutter.h>
#endif

#include <nsp/object.h>
#include <nsp/smatrix.h>
#include <nsp/plist.h>
#include <nsp/parse.h>
#include <nsp/nsptcl.h>
#include <nsp/system.h> /* FSIZE */
#include <nsp/gtksci.h> /* start_sci_gtk */

extern void nsp_eval_str_in_terminal(const gchar *str, int execute_silently);

/* Global list of open windows */
static GList *windows = NULL;
static GtkSourceStyleScheme *style_scheme = NULL;
static int execute_silently= TRUE;

/* Private data structures */
#define MARK_TYPE_2      "two"

static void view_set_title (GtkTextView  *view, int read_only);
static char *buffer_pretty_name (GtkSourceBuffer *buffer);
static gboolean save_buffer (GtkSourceBuffer *buffer,const char *filename );
static GtkSourceLanguage *nsp_gtksource_language (void);

static void open_file_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void close_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void execute_selection_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void execute_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void execute_tag_error(GtkSourceBuffer *buffer,int line);
static void save_as_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void save_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void print_file_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void find_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void replace_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
/* change-state handlers of stateful actions (check and radio menu items) */
static void numbers_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void marks_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void margin_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void hl_bracket_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void hl_line_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void draw_spaces_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void wrap_lines_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void auto_indent_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void insert_spaces_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void silent_execute_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void tabs_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void indent_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);
static void smart_home_end_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data);

#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
static void forward_string_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
static void backward_string_cb (GSimpleAction *action, GVariant *param, gpointer user_data);
#endif

static GtkWidget *
create_view_window (GtkSourceBuffer *buffer, GtkSourceView *from, const char *comment, int close);

/* Actions & menu definition ------------------------------------------------------
 * View actions ("view." prefix) act on the GtkSourceView,
 * buffer actions ("buf." prefix) act on the GtkSourceBuffer.
 * Boolean stateful actions are check menu items and integer stateful
 * actions are radio menu items (one menu item per target value).
 */

static GActionEntry buffer_action_entries[] = {
  { "Open", open_file_cb, NULL, NULL, NULL },
  { "Save", save_cb, NULL, NULL, NULL },
  { "SaveAs", save_as_cb, NULL, NULL, NULL },
  { "Close", close_cb, NULL, NULL, NULL },
  { "Execute", execute_cb, NULL, NULL, NULL },
  { "ExecuteSelection", execute_selection_cb, NULL, NULL, NULL },
};

static GActionEntry view_action_entries[] = {
  { "Print", print_file_cb, NULL, NULL, NULL },
  { "Find", find_cb, NULL, NULL, NULL },
  { "Replace", replace_cb, NULL, NULL, NULL },
#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
  { "ForwardString", forward_string_cb, NULL, NULL, NULL },
  { "BackwardString", backward_string_cb, NULL, NULL, NULL },
#endif
  { "HlBracket", NULL, NULL, "false", hl_bracket_toggled_cb },
  { "ShowNumbers", NULL, NULL, "false", numbers_toggled_cb },
  { "ShowMarks", NULL, NULL, "false", marks_toggled_cb },
  { "ShowMargin", NULL, NULL, "false", margin_toggled_cb },
  { "HlLine", NULL, NULL, "false", hl_line_toggled_cb },
  { "DrawSpaces", NULL, NULL, "false", draw_spaces_toggled_cb },
  { "WrapLines", NULL, NULL, "false", wrap_lines_toggled_cb },
  { "AutoIndent", NULL, NULL, "false", auto_indent_toggled_cb },
  { "InsertSpaces", NULL, NULL, "false", insert_spaces_toggled_cb },
  { "SilentExecute", NULL, NULL, "true", silent_execute_toggled_cb },
  { "TabWidth", NULL, "i", "2", tabs_toggled_cb },
  { "IndentWidth", NULL, "i", "-1", indent_toggled_cb },
  { "SmartHomeEnd", NULL, "i", "0", smart_home_end_toggled_cb },
};

/* keyboard accelerators: action (with prefix) and accelerator */

typedef struct { const char *action; const char *accel; } nsp_edit_accel;

static const nsp_edit_accel edit_accels[] = {
  { "buf.Open", "<control>O" },
  { "buf.Execute", "<control>l" },
  { "buf.ExecuteSelection", "<control>y" },
  { "view.Replace", "<control>R" },
#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
  { "view.ForwardString", "<control>S" },
  { "view.BackwardString", "<control><shift>S" },
#endif
};

static const char *edit_accel_for(const char *action)
{
  guint i;
  for ( i = 0 ; i < G_N_ELEMENTS (edit_accels) ; i++)
    if ( strcmp (edit_accels[i].action, action) == 0) return edit_accels[i].accel;
  return NULL;
}

#if GTK_CHECK_VERSION(4,0,0)

/* gtk4: shortcuts of a controller of the window activating actions
 * prefix.* found in @group by name */

static void edit_add_accels (GtkWidget *window, GActionGroup *group, const char *prefix)
{
  guint i, len = strlen (prefix);
  GtkEventController *controller = g_object_get_data (G_OBJECT (window), "accel_controller");
  if ( controller == NULL )
    {
      controller = gtk_shortcut_controller_new ();
      gtk_shortcut_controller_set_scope (GTK_SHORTCUT_CONTROLLER (controller), GTK_SHORTCUT_SCOPE_MANAGED);
      gtk_widget_add_controller (window, controller);
      g_object_set_data (G_OBJECT (window), "accel_controller", controller);
    }
  for ( i = 0 ; i < G_N_ELEMENTS (edit_accels) ; i++)
    {
      const char *action = edit_accels[i].action;
      GtkShortcutTrigger *trigger;
      if ( strncmp (action, prefix, len) != 0 || action[len] != '.') continue;
      if ( ! g_action_group_has_action (group, action + len + 1)) continue;
      if ((trigger = gtk_shortcut_trigger_parse_string (edit_accels[i].accel)) == NULL) continue;
      gtk_shortcut_controller_add_shortcut (GTK_SHORTCUT_CONTROLLER (controller),
					    gtk_shortcut_new (trigger, gtk_named_action_new (action)));
    }
}

#else

typedef struct { GActionGroup *group; gchar *name; } nsp_edit_accel_data;

static gboolean edit_accel_activate (GtkAccelGroup *accel_group, GObject *acceleratable,
				     guint keyval, GdkModifierType modifier, gpointer user_data)
{
  nsp_edit_accel_data *data = user_data;
  if ( g_action_group_get_action_enabled (data->group, data->name))
    g_action_group_activate_action (data->group, data->name, NULL);
  return TRUE;
}

static void edit_accel_data_free (gpointer user_data, GClosure *closure)
{
  nsp_edit_accel_data *data = user_data;
  g_object_unref (data->group);
  g_free (data->name);
  g_free (data);
}

/* connect the accelerators of actions prefix.* found in @group */

static void edit_add_accels (GtkWidget *window, GActionGroup *group, const char *prefix)
{
  GtkAccelGroup *accel_group = g_object_get_data (G_OBJECT (window), "accel_group");
  guint i, len = strlen (prefix);
  for ( i = 0 ; i < G_N_ELEMENTS (edit_accels) ; i++)
    {
      const char *action = edit_accels[i].action;
      nsp_edit_accel_data *data;
      guint key;
      GdkModifierType mods;
      if ( strncmp (action, prefix, len) != 0 || action[len] != '.') continue;
      if ( ! g_action_group_has_action (group, action + len + 1)) continue;
      gtk_accelerator_parse (edit_accels[i].accel, &key, &mods);
      if ( key == 0 ) continue;
      data = g_new (nsp_edit_accel_data, 1);
      data->group = g_object_ref (group);
      data->name = g_strdup (action + len + 1);
      gtk_accel_group_connect (accel_group, key, mods, GTK_ACCEL_VISIBLE,
			       g_cclosure_new (G_CALLBACK (edit_accel_activate), data,
					       edit_accel_data_free));
    }
}

#endif

/* menu model helpers */

static void edit_menu_add (GMenu *menu, const char *label, const char *action)
{
  GMenuItem *item = g_menu_item_new (label, action);
  const char *accel = edit_accel_for (action);
  if ( accel != NULL ) g_menu_item_set_attribute (item, "accel", "s", accel);
  g_menu_append_item (menu, item);
  g_object_unref (item);
}

static void edit_menu_add_radio (GMenu *menu, const char *label, const char *action, int value)
{
  GMenuItem *item = g_menu_item_new (label, NULL);
  g_menu_item_set_action_and_target_value (item, action, g_variant_new_int32 (value));
  g_menu_append_item (menu, item);
  g_object_unref (item);
}

static void edit_menu_add_section (GMenu *menu, GMenu *section)
{
  g_menu_append_section (menu, NULL, G_MENU_MODEL (section));
  g_object_unref (section);
}

static void edit_menu_add_submenu (GMenu *menu, const char *label, GMenu *submenu)
{
  g_menu_append_submenu (menu, label, G_MENU_MODEL (submenu));
  g_object_unref (submenu);
}

/* the menu bar model: @flag is TRUE for a file buffer and
 * FALSE for a string matrix buffer
 */

static GMenuModel *edit_menubar_model (int flag)
{
  static const int widths[] = { 2, 4, 6, 8, 10, 12 };
  GMenu *bar = g_menu_new (), *menu, *section, *sub;
  char label[8];
  guint i;

  /* File */
  menu = g_menu_new ();
  section = g_menu_new ();
  if ( flag )
    {
      edit_menu_add (section, "_Open", "buf.Open");
      edit_menu_add (section, "Save", "buf.Save");
      edit_menu_add (section, "Save _As...", "buf.SaveAs");
    }
  edit_menu_add (section, "_Print", "view.Print");
  edit_menu_add (section, "_Find", "view.Find");
  edit_menu_add (section, "Search and _Replace", "view.Replace");
  edit_menu_add_section (menu, section);
  section = g_menu_new ();
  edit_menu_add (section, "_Close", "buf.Close");
  edit_menu_add_section (menu, section);
  edit_menu_add_submenu (bar, "_File", menu);

  /* View */
  menu = g_menu_new ();
  section = g_menu_new ();
  edit_menu_add (section, "Highlight Matching _Bracket", "view.HlBracket");
  edit_menu_add (section, "Show _Line Numbers", "view.ShowNumbers");
  edit_menu_add (section, "Show Line _Marks", "view.ShowMarks");
  edit_menu_add (section, "Show Right M_argin", "view.ShowMargin");
  edit_menu_add (section, "_Highlight Current Line", "view.HlLine");
  edit_menu_add (section, "_Draw Spaces", "view.DrawSpaces");
  edit_menu_add (section, "_Wrap Lines", "view.WrapLines");
  edit_menu_add_section (menu, section);
  section = g_menu_new ();
  edit_menu_add (section, "Enable _Auto Indent", "view.AutoIndent");
  edit_menu_add (section, "Insert _Spaces Instead of Tabs", "view.InsertSpaces");
  edit_menu_add_section (menu, section);
  section = g_menu_new ();
  sub = g_menu_new ();
  for ( i = 0 ; i < G_N_ELEMENTS (widths) ; i++)
    {
      g_snprintf (label, sizeof (label), "%d", widths[i]);
      edit_menu_add_radio (sub, label, "view.TabWidth", widths[i]);
    }
  edit_menu_add_submenu (section, "_Tab Width", sub);
  sub = g_menu_new ();
  edit_menu_add_radio (sub, "Use Tab Width", "view.IndentWidth", -1);
  for ( i = 0 ; i < G_N_ELEMENTS (widths) ; i++)
    {
      g_snprintf (label, sizeof (label), "%d", widths[i]);
      edit_menu_add_radio (sub, label, "view.IndentWidth", widths[i]);
    }
  edit_menu_add_submenu (section, "I_ndent Width", sub);
  edit_menu_add_section (menu, section);
  section = g_menu_new ();
  sub = g_menu_new ();
  edit_menu_add_radio (sub, "Disabled", "view.SmartHomeEnd", GTK_SOURCE_SMART_HOME_END_DISABLED);
  edit_menu_add_radio (sub, "Before", "view.SmartHomeEnd", GTK_SOURCE_SMART_HOME_END_BEFORE);
  edit_menu_add_radio (sub, "After", "view.SmartHomeEnd", GTK_SOURCE_SMART_HOME_END_AFTER);
  edit_menu_add_radio (sub, "Always", "view.SmartHomeEnd", GTK_SOURCE_SMART_HOME_END_ALWAYS);
  edit_menu_add_submenu (section, "_Smart Home/End", sub);
  edit_menu_add_section (menu, section);
#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
  section = g_menu_new ();
  edit_menu_add (section, "_Forward to string toggle", "view.ForwardString");
  edit_menu_add (section, "_Backward to string toggle", "view.BackwardString");
  edit_menu_add_section (menu, section);
#endif
  edit_menu_add_submenu (bar, "_View", menu);

  /* Tools */
  if ( flag )
    {
      menu = g_menu_new ();
      edit_menu_add (menu, "_Execute...", "buf.Execute");
      edit_menu_add (menu, "Execute Selection", "buf.ExecuteSelection");
      edit_menu_add (menu, "Execute code silently", "view.SilentExecute");
      edit_menu_add_submenu (bar, "Tools", menu);
    }
  return G_MENU_MODEL (bar);
}

static void edit_set_bool_state (GActionGroup *group, const char *name, gboolean value)
{
  g_action_group_change_action_state (group, name, g_variant_new_boolean (value));
}

static void edit_set_int_state (GActionGroup *group, const char *name, int value)
{
  g_action_group_change_action_state (group, name, g_variant_new_int32 (value));
}

/* File loading code ----------------------------------------------------------------- */

static void error_dialog (GtkWindow *parent, const gchar *msg, ...)
{
  va_list ap;
  gchar *tmp;
  GtkWidget *dialog;

  va_start (ap, msg);
  tmp = g_strdup_vprintf (msg, ap);
  va_end (ap);

  dialog = gtk_message_dialog_new (parent,
				   GTK_DIALOG_DESTROY_WITH_PARENT,
				   GTK_MESSAGE_ERROR,
				   GTK_BUTTONS_OK,
				   "%s", tmp);
  g_free (tmp);

  nsp_gtk_dialog_run (GTK_DIALOG (dialog));
  nsp_widget_destroy (dialog);
}

static gboolean
gtk_source_buffer_load_file (GtkSourceBuffer *source_buffer,
			     const gchar     *filename,
			     GError         **error)
{
  GtkTextIter iter;
  gchar *buffer,*buffer_utf8 ;
  GError *error_here = NULL;
  g_return_val_if_fail (GTK_IS_TEXT_BUFFER (source_buffer), FALSE);
  g_return_val_if_fail (filename != NULL, FALSE);

  if (!g_file_get_contents (filename, &buffer, NULL, &error_here))
    {
      error_dialog (NULL, "%s\nFile %s", error_here->message, filename);
      g_propagate_error (error, error_here);
      return FALSE;
    }
  if ((buffer_utf8= nsp_string_to_utf8(buffer)) == NULL)
    {
      Sciprintf("File %s is not utf8 \n",filename);
      g_free(buffer);
      return FALSE;
    }

  gtk_source_buffer_begin_not_undoable_action (source_buffer);
  gtk_text_buffer_set_text (GTK_TEXT_BUFFER (source_buffer), buffer_utf8, -1);
  gtk_source_buffer_end_not_undoable_action (source_buffer);
  gtk_text_buffer_set_modified (GTK_TEXT_BUFFER (source_buffer), FALSE);

  /* move cursor to the beginning */
  gtk_text_buffer_get_start_iter (GTK_TEXT_BUFFER (source_buffer), &iter);
  gtk_text_buffer_place_cursor (GTK_TEXT_BUFFER (source_buffer), &iter);

  /*
  {
    GtkTextIter start, end;
    char *text;
    gtk_text_buffer_get_bounds (GTK_TEXT_BUFFER (source_buffer), &start, &end);
    text = gtk_text_buffer_get_text (GTK_TEXT_BUFFER (source_buffer), &start, &end, TRUE);
    g_assert (!strcmp (text, buffer));
    g_free (text);
  }
  */
  g_free (buffer);
  if ( buffer_utf8 != buffer) g_free (buffer_utf8);
  return TRUE;
}

static void
remove_all_marks (GtkSourceBuffer *buffer)
{
  GtkTextIter s, e;

  gtk_text_buffer_get_bounds (GTK_TEXT_BUFFER (buffer), &s, &e);

  gtk_source_buffer_remove_source_marks (buffer, &s, &e, NULL);
}

static GtkSourceLanguage *
get_language_for_file (GtkTextBuffer *buffer, const gchar *filename)
{
  GtkSourceLanguageManager *manager;
  GtkSourceLanguage *language;
  GtkTextIter start, end;
  gchar *text;
  gchar *content_type;
  gboolean result_uncertain;

  gtk_text_buffer_get_start_iter (buffer, &start);
  if (gtk_text_buffer_get_char_count (buffer) < 1024)
    gtk_text_buffer_get_end_iter (buffer, &end);
  else
    gtk_text_buffer_get_iter_at_offset (buffer, &end, 1024);
  text = gtk_text_buffer_get_slice (buffer, &start, &end, TRUE);

  content_type = g_content_type_guess (filename,
				       (guchar*) text,
				       strlen (text),
				       &result_uncertain);
  if (result_uncertain)
    {
      g_free (content_type);
      content_type = NULL;
    }

  manager = gtk_source_language_manager_get_default ();
  language = gtk_source_language_manager_guess_language (manager,
							 filename,
							 content_type);
  /*
  g_message ("Detected '%s' mime type for file %s, chose language %s",
	     content_type ? content_type : "(null)",
	     filename,
	     language ? gtk_source_language_get_id (language) : "(none)");
  */
  g_free (content_type);
  g_free (text);
  return language;
}

static GtkSourceLanguage *
get_language_by_id (const gchar *id)
{
  GtkSourceLanguageManager *manager;
  manager = gtk_source_language_manager_get_default ();
  return gtk_source_language_manager_get_language (manager, id);
}

static GtkSourceLanguage *
get_language (GtkTextBuffer *buffer, const gchar *filename)
{
  GtkSourceLanguage *language = NULL;
  GtkTextIter start, end;
  gchar *text;
  gchar *lang_string;
  const char *ext;
  gtk_text_buffer_get_start_iter (buffer, &start);
  end = start;
  gtk_text_iter_forward_line (&end);

#define LANG_STRING "gtk-source-lang:"
  text = gtk_text_iter_get_slice (&start, &end);
  lang_string = strstr (text, LANG_STRING);
  if (lang_string != NULL)
    {
      gchar **tokens;

      lang_string += strlen (LANG_STRING);
      g_strchug (lang_string);

      tokens = g_strsplit_set (lang_string, " \t\n", 2);

      if (tokens != NULL && tokens[0] != NULL)
	language = get_language_by_id (tokens[0]);

      g_strfreev (tokens);
    }

  if (!language && filename != NULL )
    language = get_language_for_file (buffer, filename);

  ext= nsp_get_extension(filename);
  if (!language || strcmp(ext,".sci")== 0 || strcmp(ext,".sce")==0 )
    language = nsp_gtksource_language ();

  g_free (text);
  return language;
}

static gboolean
open_file (GtkSourceBuffer *buffer, const gchar *filename)
{
  GtkSourceLanguage *language = NULL;
  gchar *freeme = NULL;
  gboolean success = FALSE;

  if ( filename == NULL)
    {
       remove_all_marks (buffer);
       language = nsp_gtksource_language ();
       gtk_source_buffer_set_language (buffer, language);
       return TRUE;
    }

  if (!g_path_is_absolute (filename))
    {
      gchar *curdir = g_get_current_dir ();
      freeme = g_build_filename (curdir, filename, NULL);
      filename = freeme;
      g_free (curdir);
    }

  remove_all_marks (buffer);

  success = gtk_source_buffer_load_file (buffer, filename, NULL);

  /* this will set language to nsp if filename == NULL */

  language = get_language (GTK_TEXT_BUFFER (buffer), filename);
  if (language == NULL)
    g_print ("No language found for file `%s'\n", filename);
  gtk_source_buffer_set_language (buffer, language);

  if ( success )
    {
      GtkWidget *view;
      g_object_set_data_full (G_OBJECT (buffer),
			      "filename", g_strdup (filename),
			      (GDestroyNotify) g_free);
      view =  g_object_get_data (G_OBJECT (buffer), "buffer_view");
      if ( view)
	view_set_title (GTK_TEXT_VIEW(view), FALSE);
    }
  g_free (freeme);
  return success;
}

/* S is assumed to be a utf8 matrix
 */

static gboolean
gtk_source_buffer_load_smatrix (GtkSourceBuffer *source_buffer,
				NspSMatrix *S)
{
  int i;
  GtkTextIter iter;

  g_return_val_if_fail (GTK_IS_TEXT_BUFFER (source_buffer), FALSE);
  g_return_val_if_fail (S != NULL, FALSE);

  gtk_source_buffer_begin_not_undoable_action (source_buffer);
  gtk_text_buffer_get_start_iter (GTK_TEXT_BUFFER (source_buffer), &iter);
  for ( i = 0 ; i < S->mn ; i++)
    {
      gtk_text_buffer_insert(GTK_TEXT_BUFFER (source_buffer),&iter, S->S[i],-1);
      gtk_text_buffer_insert(GTK_TEXT_BUFFER (source_buffer),&iter, "\n",-1);
    }
  gtk_source_buffer_end_not_undoable_action (source_buffer);
  gtk_text_buffer_set_modified (GTK_TEXT_BUFFER (source_buffer), FALSE);
  /* move cursor to the beginning */
  gtk_text_buffer_get_start_iter (GTK_TEXT_BUFFER (source_buffer), &iter);
  gtk_text_buffer_place_cursor (GTK_TEXT_BUFFER (source_buffer), &iter);
  return TRUE;
}

static gboolean
open_smatrix (GtkSourceBuffer *buffer,const char *title, NspSMatrix *S)
{
  GtkWidget *window;
  GtkSourceLanguage *language = NULL;
  gboolean success = FALSE;
  remove_all_marks (buffer);
  language = nsp_gtksource_language ();
  gtk_source_buffer_set_language (buffer, language);
  success = gtk_source_buffer_load_smatrix(buffer,S);
  /* to keep track that this is a smatrix buffer */
  g_object_set_data(G_OBJECT (buffer),"smatrix",GINT_TO_POINTER(1));
  if ( success == FALSE ) return success;
  window =  g_object_get_data (G_OBJECT (buffer), "buffer_window");
  if ( window)  gtk_window_set_title (GTK_WINDOW (window), title);
  return success;
}


/* get buffer content in a SMatrix  */

static NspSMatrix *save_buffer_in_smatrix(GtkSourceBuffer *buffer)
{
  NspSMatrix *S=NULL;
  GtkTextIter start, end;
  gchar *chars,*chars1;
  gtk_text_buffer_get_iter_at_offset (GTK_TEXT_BUFFER (buffer), &start, 0);
  gtk_text_buffer_get_end_iter (GTK_TEXT_BUFFER (buffer), &end);
  chars1= chars = gtk_text_buffer_get_slice (GTK_TEXT_BUFFER (buffer), &start, &end, FALSE);
  gtk_text_buffer_set_modified (GTK_TEXT_BUFFER (buffer), FALSE);
  if ((S = nsp_smatrix_create(NVOID,0,0,"",0))== NULLSMAT)
    return S;
  while ( *chars != '\0')
    {
      char *tag = strstr(chars,"\n");
      if(tag != NULL) *tag ='\0';
      if ( nsp_row_smatrix_append_string(S,chars) == FAIL)
	goto err;
      if ( tag == NULL) break;
      chars = tag+1;
    }
  g_free (chars1);
  /* return a non-empty object if buffer is empty */
  if (S->mn==0) {
    if ( nsp_row_smatrix_append_string(S,"") == FAIL)
      goto err;
  }
  return S;
 err:
  if ( S != NULL) nsp_smatrix_destroy(S);
  return NULL;
}


/* View action callbacks -------------------------------------------------------- */


static void execute_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  char *filename;
  GtkSourceBuffer *buffer = user_data;
  GtkTextIter start,end;
  int display=FALSE,echo =FALSE,errcatch=TRUE,rep,pausecatch=TRUE,mtlb=FALSE;
  g_return_if_fail (GTK_IS_TEXT_BUFFER (user_data));

  /* save first */
  /* push_active_window (GTK_WINDOW (view->window)); */

  remove_all_marks (buffer);
  gtk_text_buffer_get_bounds (GTK_TEXT_BUFFER (buffer), &start, &end);
  filename = g_object_get_data (G_OBJECT (buffer), "filename");

  if ( filename )
    {
      if (  save_buffer (buffer,filename)== FALSE) return;
      /* execute the file contents */
      if ( execute_silently == FALSE )
	{
	  display = echo = TRUE;
	}
      rep =nsp_parse_eval_file(filename,display,echo,errcatch,
			       (pausecatch == TRUE) ? FALSE: TRUE,mtlb);
      if ( rep < 0 )
	{
	  char fname[FSIZE+1];
	  /* get the line number of the Error */
	  int line=-1,i;
	  NspSMatrix *error_msg = nsp_lasterror_get();
	  for ( i=0; i < error_msg->mn ; i++)
	    {
	      Sciprintf("%s",error_msg->S[i]);
	      if ( sscanf(error_msg->S[i],"\tline %d of file %s",&line,fname)==2)
		{
		  if ( strcmp(fname,filename) == 0)
		    {
		      execute_tag_error(buffer,line);
		      break;
		    }
		}
	    }
	  /*
	  if ( sscanf(error_msg->S[error_msg->mn-1],"Error: at line %d of file",&line)==1)
	    {
	      execute_tag_error(view,line);
	    }
	  */
	  nsp_lasterror_clear();
	}
    }
  else
    {
      /* execute the file contents through matrix */
      const char *buf_str= gtk_text_iter_get_text (&start, &end);
      nsp_eval_str_in_terminal(buf_str, execute_silently);
    }
  /*
     pop_active_window ();
  */
}

static void execute_selection_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceBuffer *buffer = user_data;
  GtkTextIter start,end;
  const gchar *str;

  g_return_if_fail (GTK_IS_TEXT_BUFFER (user_data));
  /* save first */
  /* push_active_window (GTK_WINDOW (view->window)); */
  remove_all_marks (buffer);

  if (! gtk_text_buffer_get_selection_bounds (GTK_TEXT_BUFFER (buffer), &start, &end))
    return;
  str = gtk_text_iter_get_visible_text (&start, &end);
  nsp_eval_str_in_terminal(str,execute_silently);
  /* pop_active_window (); */
}

/* put line in red
 *
 */

static void execute_tag_error(GtkSourceBuffer *buffer,int line)
{
  GtkWidget *view;
  GSList *mark_list;
  GtkTextIter istart;
  gtk_text_buffer_get_iter_at_line(GTK_TEXT_BUFFER(buffer),&istart,line-1);
  view =  g_object_get_data (G_OBJECT (buffer), "buffer_view");
  if ( view )
    {
      gtk_text_view_scroll_to_iter(GTK_TEXT_VIEW(view),&istart,0.0,FALSE,0,0);
    }

  /* get the marks already in the line */
  mark_list = gtk_source_buffer_get_source_marks_at_line(buffer,line-1, MARK_TYPE_2);

  if (mark_list == NULL)
    {
      /* no mark found: create one */
      gtk_source_buffer_create_source_mark (buffer,
					    NULL,
					    MARK_TYPE_2,
					    &istart);
    }
  g_slist_free (mark_list);
}

static void
numbers_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_show_line_numbers (
					 GTK_SOURCE_VIEW (user_data),
					 g_variant_get_boolean (state));
}

static void
marks_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_show_line_marks (
				       GTK_SOURCE_VIEW (user_data),
				       g_variant_get_boolean (state));
}

static void
margin_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_show_right_margin (
					 GTK_SOURCE_VIEW (user_data),
					 g_variant_get_boolean (state));
}

static void
hl_bracket_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  GtkTextBuffer *buffer;
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  buffer = gtk_text_view_get_buffer (user_data);
  gtk_source_buffer_set_highlight_matching_brackets (
						     GTK_SOURCE_BUFFER (buffer),
						     g_variant_get_boolean (state));
}

static void
hl_line_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_highlight_current_line (
					      GTK_SOURCE_VIEW (user_data),
					      g_variant_get_boolean (state));
}

static void
draw_spaces_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  gboolean draw_spaces;

  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  draw_spaces = g_variant_get_boolean (state);

#if defined(GTK_SOURCE_CHECK_VERSION) && GTK_SOURCE_CHECK_VERSION(3,24,0)
  /* gtk_source_view_set_draw_spaces is deprecated since 3.24
   * and removed in gtksourceview-4: use a GtkSourceSpaceDrawer */
  {
    GtkSourceSpaceDrawer *drawer =
      gtk_source_view_get_space_drawer (GTK_SOURCE_VIEW (user_data));
    gtk_source_space_drawer_set_types_for_locations (drawer,
						     GTK_SOURCE_SPACE_LOCATION_ALL,
						     (draw_spaces) ? GTK_SOURCE_SPACE_TYPE_ALL
						     : GTK_SOURCE_SPACE_TYPE_NONE);
    gtk_source_space_drawer_set_enable_matrix (drawer, draw_spaces);
  }
#else
  if (draw_spaces)
    gtk_source_view_set_draw_spaces (GTK_SOURCE_VIEW (user_data),
				     GTK_SOURCE_DRAW_SPACES_ALL);
  else
    gtk_source_view_set_draw_spaces (GTK_SOURCE_VIEW (user_data),
				     0);
#endif
}

static void
wrap_lines_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_text_view_set_wrap_mode (user_data,
			       g_variant_get_boolean (state) ?
			       GTK_WRAP_WORD : GTK_WRAP_NONE);
}

static void
auto_indent_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_auto_indent (
				   GTK_SOURCE_VIEW (user_data),
				   g_variant_get_boolean (state));
}

static void
insert_spaces_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_insert_spaces_instead_of_tabs (
						     GTK_SOURCE_VIEW (user_data),
						     g_variant_get_boolean (state));
}

static void
silent_execute_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  execute_silently = g_variant_get_boolean (state);

}

static void
tabs_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_tab_width (
				 GTK_SOURCE_VIEW (user_data),
				 g_variant_get_int32 (state));
}

static void
indent_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_indent_width (
				    GTK_SOURCE_VIEW (user_data),
				    g_variant_get_int32 (state));
}

static void
smart_home_end_toggled_cb (GSimpleAction *action, GVariant *state, gpointer user_data)
{
  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));
  g_simple_action_set_state (action, state);
  gtk_source_view_set_smart_home_end (
				      GTK_SOURCE_VIEW (user_data),
				      g_variant_get_int32 (state));
}

#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
/* 2.10.0 ? version */

static void
forward_string_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceBuffer *buffer;
  GtkSourceView *view;
  GtkTextIter iter;
  GtkTextMark *insert;

  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));

  view = GTK_SOURCE_VIEW (user_data);
  buffer = GTK_SOURCE_BUFFER (gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));
  insert = gtk_text_buffer_get_insert (GTK_TEXT_BUFFER (buffer));

  gtk_text_buffer_get_iter_at_mark (GTK_TEXT_BUFFER (buffer),
				    &iter,
				    insert);

  if (gtk_source_buffer_iter_forward_to_context_class_toggle (buffer,
							      &iter,
							      "string"))
    {
      gtk_text_buffer_place_cursor (GTK_TEXT_BUFFER (buffer), &iter);
      gtk_text_view_scroll_mark_onscreen (GTK_TEXT_VIEW (view), insert);
    }
}

static void
backward_string_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceBuffer *buffer;
  GtkSourceView *view;
  GtkTextIter iter;
  GtkTextMark *insert;

  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));

  view = GTK_SOURCE_VIEW (user_data);
  buffer = GTK_SOURCE_BUFFER (gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));
  insert = gtk_text_buffer_get_insert (GTK_TEXT_BUFFER (buffer));

  gtk_text_buffer_get_iter_at_mark (GTK_TEXT_BUFFER (buffer),
				    &iter,
				    insert);

  if (gtk_source_buffer_iter_backward_to_context_class_toggle (buffer,
							       &iter,
							       "string"))
    {
      gtk_text_buffer_place_cursor (GTK_TEXT_BUFFER (buffer), &iter);
      gtk_text_view_scroll_mark_onscreen (GTK_TEXT_VIEW (view), insert);
    }
}
#endif

/* Buffer action callbacks ------------------------------------------------------------ */

static struct {
  char *what;
  char *replacement;
  GtkSourceSearchFlags flags;
} search_data = {
  NULL,
  NULL,

  GTK_SOURCE_SEARCH_CASE_INSENSITIVE
};

static gboolean
search_dialog (GtkWidget            *widget,
	       gboolean              replace,
	       char                **what_p,
	       char                **replacement_p,
	       GtkSourceSearchFlags *flags_p)
{
  GtkWidget *dialog;
  GtkEntry *entry1, *entry2;
  GtkToggleButton *case_sensitive;

  dialog = gtk_dialog_new_with_buttons (replace ? "Replace" : "Find",
					GTK_WINDOW (nsp_widget_get_toplevel (widget)),
					GTK_DIALOG_MODAL,
					"_Cancel",
					GTK_RESPONSE_CANCEL,
					"_OK",
					GTK_RESPONSE_OK,
					NULL);
  gtk_dialog_set_default_response (GTK_DIALOG (dialog), GTK_RESPONSE_OK);

  entry1 = g_object_new (GTK_TYPE_ENTRY,
			 "visible", TRUE,
			 "text", search_data.what ? search_data.what : "",
			 "activates-default", TRUE,
			 NULL);
  nsp_box_pack_start (GTK_BOX (gtk_dialog_get_content_area (GTK_DIALOG (dialog))),
		      GTK_WIDGET (entry1), TRUE, TRUE, 0);
  entry2 = g_object_new (GTK_TYPE_ENTRY,
			 "visible", replace,
			 "text", search_data.replacement ? search_data.replacement : "",
			 "activates-default", TRUE,
			 NULL);
  nsp_box_pack_start (GTK_BOX (gtk_dialog_get_content_area (GTK_DIALOG (dialog))),
		      GTK_WIDGET (entry2), TRUE, TRUE, 0);

  case_sensitive = g_object_new (GTK_TYPE_CHECK_BUTTON,
				 "visible", TRUE,
				 "label", "Case sensitive",
				 "active", !(search_data.flags & GTK_SOURCE_SEARCH_CASE_INSENSITIVE),
				 NULL);
  nsp_box_pack_start (GTK_BOX (gtk_dialog_get_content_area (GTK_DIALOG (dialog))),
		      GTK_WIDGET (case_sensitive), FALSE, FALSE, 0);

  while (TRUE)
    {
      if (nsp_gtk_dialog_run (GTK_DIALOG (dialog)) != GTK_RESPONSE_OK)
	{
	  nsp_widget_destroy (dialog);
	  return FALSE;
	}

      if (*nsp_entry_get_text (entry1))
	break;
    }

  g_free (search_data.what);
  *what_p = search_data.what = g_strdup (nsp_entry_get_text (entry1));
  g_free (search_data.replacement);
  *replacement_p = search_data.replacement = g_strdup (nsp_entry_get_text (entry2));
#if GTK_CHECK_VERSION(4,0,0)
  /* gtk4: check buttons are not toggle buttons */
  *flags_p = search_data.flags = gtk_check_button_get_active (GTK_CHECK_BUTTON (case_sensitive)) ?
#else
  *flags_p = search_data.flags = gtk_toggle_button_get_active (case_sensitive) ?
#endif
    0 : GTK_SOURCE_SEARCH_CASE_INSENSITIVE;

  nsp_widget_destroy (dialog);
  return TRUE;
}

static void
do_search_replace (GtkTextView *view,
		   gboolean     replace)
{
  GtkTextBuffer *buffer = gtk_text_view_get_buffer (view);
  GtkTextIter iter;
  char *what, *replacement;
  GtkSourceSearchFlags flags;

  if (!search_dialog (GTK_WIDGET (view), replace, &what, &replacement, &flags))
    return;

  if (replace)
    {
      gtk_text_buffer_get_iter_at_offset (buffer, &iter, 0);

      while (TRUE)
	{
	  GtkTextIter match_start, match_end;

	  if (!gtk_source_iter_forward_search (&iter, what, flags,
					       &match_start,
					       &match_end,
					       NULL))
	    {
	      break;
	    }

	  gtk_text_buffer_delete (buffer, &match_start, &match_end);
	  gtk_text_buffer_insert (buffer, &match_start, replacement, -1);
	  iter = match_start;
	}
    }
  else
    {
      GtkTextIter match_start, match_end;

      gtk_text_buffer_get_iter_at_mark (buffer, &iter, gtk_text_buffer_get_insert (buffer));

      if (gtk_source_iter_forward_search (&iter, what, flags, &match_start, &match_end, NULL))
	{
	  gtk_text_buffer_select_range (buffer, &match_start, &match_end);
	}
      else
	{
	  GtkTextIter insert = iter;
	  gtk_text_buffer_get_start_iter (buffer, &iter);
	  if (gtk_source_iter_forward_search (&iter, what, flags, &match_start, &match_end, &insert))
	    gtk_text_buffer_select_range (buffer, &match_start, &match_end);
	}
    }
}

static void
find_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  do_search_replace (user_data, FALSE);
}

static void
replace_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  do_search_replace (user_data, TRUE);
}

static void
open_file_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkWidget *chooser;
  gint response;
  static gchar *last_dir = NULL;
  g_return_if_fail (GTK_IS_TEXT_BUFFER (user_data));

  chooser = gtk_file_chooser_dialog_new ("Open file...",
					 NULL,
					 GTK_FILE_CHOOSER_ACTION_OPEN,
					 "_Cancel", GTK_RESPONSE_CANCEL,
					 "_Open", GTK_RESPONSE_OK,
					 NULL);

  if (last_dir != NULL && g_path_is_absolute (last_dir))
    nsp_file_chooser_set_current_folder (GTK_FILE_CHOOSER (chooser),
					 last_dir);

  response = nsp_gtk_dialog_run (GTK_DIALOG (chooser));

  if (response == GTK_RESPONSE_OK)
    {
      gchar *filename;
      filename = nsp_file_chooser_get_filename (GTK_FILE_CHOOSER (chooser));
      if (filename != NULL)
	{
	  g_free (last_dir);
	  last_dir = nsp_file_chooser_get_current_folder (GTK_FILE_CHOOSER (chooser));
	  open_file (GTK_SOURCE_BUFFER (user_data), filename);
	  g_free (filename);
	}
    }
  nsp_widget_destroy (chooser);
}

#define NON_BLOCKING_PAGINATION
#ifndef NON_BLOCKING_PAGINATION

static void
begin_print (GtkPrintOperation        *operation,
	     GtkPrintContext          *context,
	     GtkSourcePrintCompositor *compositor)
{
  gint n_pages;

  while (!gtk_source_print_compositor_paginate (compositor, context))
    ;

  n_pages = gtk_source_print_compositor_get_n_pages (compositor);
  gtk_print_operation_set_n_pages (operation, n_pages);
}

#else

static gboolean
paginate (GtkPrintOperation        *operation,
	  GtkPrintContext          *context,
	  GtkSourcePrintCompositor *compositor)
{
  g_print ("Pagination progress: %.2f %%\n", gtk_source_print_compositor_get_pagination_progress (compositor) * 100.0);

  if (gtk_source_print_compositor_paginate (compositor, context))
    {
      gint n_pages;

      g_assert (gtk_source_print_compositor_get_pagination_progress (compositor) == 1.0);
      g_print ("Pagination progress: %.2f %%\n", gtk_source_print_compositor_get_pagination_progress (compositor) * 100.0);

      n_pages = gtk_source_print_compositor_get_n_pages (compositor);
      gtk_print_operation_set_n_pages (operation, n_pages);



      return TRUE;
    }

  return FALSE;
}

#endif

#define ENABLE_CUSTOM_OVERLAY

static void
draw_page (GtkPrintOperation        *operation,
	   GtkPrintContext          *context,
	   gint                      page_nr,
	   GtkSourcePrintCompositor *compositor)
{
#ifdef ENABLE_CUSTOM_OVERLAY

  /* This part of the code shows how to add a custom overlay to the
     printed text generated by GtkSourcePrintCompositor */

  cairo_t *cr;
  PangoLayout *layout;
  PangoFontDescription *desc;
  PangoRectangle rect;


  cr = gtk_print_context_get_cairo_context (context);

  cairo_save (cr);

  layout = gtk_print_context_create_pango_layout (context);

  pango_layout_set_text (layout, "Draft", -1);

  desc = pango_font_description_from_string ("Sans Bold 120");
  pango_layout_set_font_description (layout, desc);
  pango_font_description_free (desc);

  pango_layout_get_extents (layout, NULL, &rect);

  cairo_move_to (cr,
		 (gtk_print_context_get_width (context) - ((double) rect.width / (double) PANGO_SCALE)) / 2,
		 (gtk_print_context_get_height (context) - ((double) rect.height / (double) PANGO_SCALE)) / 2);

  pango_cairo_layout_path (cr, layout);

  /* Font Outline */
  cairo_set_source_rgba (cr, 0.85, 0.85, 0.85, 0.80);
  cairo_set_line_width (cr, 0.5);
  cairo_stroke_preserve (cr);

  /* Font Fill */
  cairo_set_source_rgba (cr, 0.8, 0.8, 0.8, 0.60);
  cairo_fill (cr);

  g_object_unref (layout);
  cairo_restore (cr);
#endif

  /* To print page_nr you only need to call the following function */
  gtk_source_print_compositor_draw_page (compositor, context, page_nr);
}

static void
end_print (GtkPrintOperation        *operation,
	   GtkPrintContext          *context,
	   GtkSourcePrintCompositor *compositor)
{
  g_object_unref (compositor);
}

#define LINE_NUMBERS_FONT_NAME	"Sans 8"
#define HEADER_FONT_NAME	"Sans 11"
#define FOOTER_FONT_NAME	"Sans 11"
#define BODY_FONT_NAME		"Monospace 9"

/*
  #define SETUP_FROM_VIEW
*/

#undef SETUP_FROM_VIEW


static void
print_file_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceView *view;
  GtkSourceBuffer *buffer;
  GtkSourcePrintCompositor *compositor;
  GtkPrintOperation *operation;
  const gchar *filename;
  gchar *basename;

  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));

  view = GTK_SOURCE_VIEW (user_data);

  buffer = GTK_SOURCE_BUFFER (gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));

  filename = g_object_get_data (G_OBJECT (buffer), "filename");
  basename = g_filename_display_basename (filename);

#ifdef SETUP_FROM_VIEW
  compositor = gtk_source_print_compositor_new_from_view (view);
#else

  compositor = gtk_source_print_compositor_new (buffer);

  gtk_source_print_compositor_set_tab_width (compositor,
					     gtk_source_view_get_tab_width (view));

  gtk_source_print_compositor_set_wrap_mode (compositor,
					     gtk_text_view_get_wrap_mode (GTK_TEXT_VIEW (view)));

  gtk_source_print_compositor_set_print_line_numbers (compositor, 1);

  gtk_source_print_compositor_set_body_font_name (compositor,
						  BODY_FONT_NAME);

  /* To test line numbers font != text font */
  gtk_source_print_compositor_set_line_numbers_font_name (compositor,
							  LINE_NUMBERS_FONT_NAME);

  gtk_source_print_compositor_set_header_format (compositor,
						 TRUE,
						 "Printed on %A",
						 "test-widget",
						 "%F");

  gtk_source_print_compositor_set_footer_format (compositor,
						 TRUE,
						 "%T",
						 basename,
						 "Page %N/%Q");

  gtk_source_print_compositor_set_print_header (compositor, TRUE);
  gtk_source_print_compositor_set_print_footer (compositor, TRUE);

  gtk_source_print_compositor_set_header_font_name (compositor,
						    HEADER_FONT_NAME);

  gtk_source_print_compositor_set_footer_font_name (compositor,
						    FOOTER_FONT_NAME);
#endif
  operation = gtk_print_operation_new ();

  gtk_print_operation_set_job_name (operation, basename);

  gtk_print_operation_set_show_progress (operation, TRUE);

#ifndef NON_BLOCKING_PAGINATION
  g_signal_connect (G_OBJECT (operation), "begin-print",
		    G_CALLBACK (begin_print), compositor);
#else
  g_signal_connect (G_OBJECT (operation), "paginate",
		    G_CALLBACK (paginate), compositor);
#endif
  g_signal_connect (G_OBJECT (operation), "draw-page",
		    G_CALLBACK (draw_page), compositor);
  g_signal_connect (G_OBJECT (operation), "end-print",
		    G_CALLBACK (end_print), compositor);

  gtk_print_operation_run (operation,
			   GTK_PRINT_OPERATION_ACTION_PRINT_DIALOG,
			   NULL, NULL);

  g_object_unref (operation);
  g_free (basename);
}


/* View UI callbacks ------------------------------------------------------------------ */

typedef gboolean (*FileselOKFunc) (const char *filename, gpointer data);

static gboolean filechooser_save_run (GtkWindow    *parent,
				      const char   *title,
				      const char   *start_file,
				      FileselOKFunc func,
				      gpointer      data)
{
  gboolean result = FALSE;
  char *filename=NULL;
  GtkWidget *dialog;

  /* XXX if (!parent)  parent = get_active_window (); */

  dialog = gtk_file_chooser_dialog_new (title,
					parent,
					GTK_FILE_CHOOSER_ACTION_SAVE,
					"_Cancel", GTK_RESPONSE_CANCEL,
					"_Save", GTK_RESPONSE_ACCEPT,
					NULL);

  /* if (parent)  gtk_window_set_transient_for (GTK_WINDOW (dialog), parent); */

  if (start_file)
    gtk_file_chooser_set_current_name (GTK_FILE_CHOOSER (dialog), start_file);

  while (1)
    {
      int rep = nsp_gtk_dialog_run (GTK_DIALOG (dialog));
      if ( rep ==  GTK_RESPONSE_ACCEPT )
	{
	  filename = nsp_file_chooser_get_filename (GTK_FILE_CHOOSER (dialog));
	  if ((*func) (filename,data))
	    {
	      result = TRUE;
	      break;
	    }
	}
      else if ( rep == GTK_RESPONSE_CANCEL )
	{
	  break;
	}
    }
  nsp_widget_destroy (dialog);
  return result;
}

/* save buffer in filename
 */

static gboolean save_buffer (GtkSourceBuffer *buffer,const char *filename )
{
  GtkTextIter start, end;
  gchar *chars;
  gboolean result = FALSE;
  gboolean have_backup = FALSE;
  gchar *bak_filename;
  FILE *file;

  g_return_val_if_fail (filename != NULL, FALSE);
  bak_filename = g_strconcat (filename, "~", NULL);
  if ( g_rename (filename, bak_filename) != 0)
    {
      if (errno != ENOENT)
	{
	  gchar *err = g_strdup_printf ("Cannot back up '%s' to '%s': %s",
					filename, bak_filename, g_strerror (errno));
	  error_dialog (NULL,"%s",err);
	  g_free (err);
          return FALSE;
	}
    }
  else
    have_backup = TRUE;

  file = fopen (filename, "wb"); /* see porting issue bellow for binary */
  if (!file)
    {
      error_dialog (NULL,"Cannot back up '%s' to '%s': %s",filename, bak_filename, g_strerror (errno));
    }
  else
    {
      gtk_text_buffer_get_iter_at_offset (GTK_TEXT_BUFFER (buffer), &start, 0);
      gtk_text_buffer_get_end_iter (GTK_TEXT_BUFFER (buffer), &end);

      chars = gtk_text_buffer_get_slice (GTK_TEXT_BUFFER (buffer), &start, &end, FALSE);

      /* porting issue for win32
       * If the stream is from a file opened in text mode, any linefeed embedded
       * in the output string is translated to carriage-return linefeed on output
       */
      if (fputs (chars, file) == EOF ||
	  fclose (file) == EOF)
	{
	  error_dialog (NULL,"Error writing to '%s': %s",filename, g_strerror (errno));
	}
      else
	{
	  /* Success
	   */
	  result = TRUE;
	  gtk_text_buffer_set_modified (GTK_TEXT_BUFFER (buffer), FALSE);
	}

      g_free (chars);
    }

  if (!result && have_backup)
    {
      if ( g_rename (bak_filename, filename) != 0)
	{
	  error_dialog (NULL,"Error restoring backup file '%s' to '%s': %s\nBackup left as '%s'",
			filename, bak_filename, g_strerror (errno), bak_filename);
	}
    }
  g_free (bak_filename);
  return result;
}


static gboolean
save_as_ok_func (const char *filename, gpointer data)
{
  GtkSourceBuffer *buffer= data;
  char *old_filename = g_object_get_data (G_OBJECT (buffer), "filename");

  if (! old_filename  || strcmp (filename, old_filename) != 0)
    {
      struct stat statbuf;
      if (stat (filename, &statbuf) == 0)
	{
	  gint result;
	  gchar *err = g_strdup_printf ("Overwrite existing file '%s'?", filename);
	  GtkWidget *dialog = gtk_dialog_new_with_buttons (err,
							   NULL,
							   GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT,
							   "_OK",
							   GTK_RESPONSE_ACCEPT,
							   "_Cancel",
							   GTK_RESPONSE_REJECT,
							   NULL);
	  gtk_dialog_set_default_response (GTK_DIALOG (dialog), GTK_RESPONSE_OK);
	  result = nsp_gtk_dialog_run (GTK_DIALOG (dialog));
	  g_free (err);
	  nsp_widget_destroy (dialog);
	  if (result != GTK_RESPONSE_ACCEPT ) return FALSE;
	}
    }

  if (save_buffer (buffer, filename ))
    {
      static GtkSourceLanguage *language;
      /* this will free old value */
      g_object_set_data_full (G_OBJECT (buffer),
			      "filename", g_strdup (filename),
			      (GDestroyNotify) g_free);
      /* language may have changed */
      language = get_language (GTK_TEXT_BUFFER (buffer), filename);
      if ( language != NULL)
	gtk_source_buffer_set_language (buffer, language);
      return TRUE;
    }
  else
    {
      return FALSE;
    }
}

static void
save_as_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceBuffer *buffer;
  g_return_if_fail (GTK_IS_TEXT_BUFFER (user_data));
  buffer = GTK_SOURCE_BUFFER (user_data);
  filechooser_save_run(NULL, "Save File", NULL, save_as_ok_func, buffer);
}

static void
save_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GtkSourceBuffer *buffer= user_data;
  char *filename = g_object_get_data (G_OBJECT (buffer), "filename");
  g_return_if_fail (GTK_IS_TEXT_BUFFER (user_data));
  buffer = GTK_SOURCE_BUFFER (user_data);
  if ( filename == NULL)
    save_as_cb(action,param,user_data);
  else
    save_buffer (buffer, filename );
}

/*
 *
 */

static gboolean check_buffer_saved (gpointer user_data)
{
  GtkSourceBuffer *buffer= user_data;
  if (gtk_text_buffer_get_modified (GTK_TEXT_BUFFER (buffer)))
    {
      char *pretty_name = buffer_pretty_name (buffer);
      char *msg = g_strdup_printf ("Save changes to '%s'?", pretty_name);
      gint result;
      g_free (pretty_name);
      GtkWidget *dialog = gtk_dialog_new_with_buttons (msg,
						       NULL,
						       GTK_DIALOG_MODAL | GTK_DIALOG_DESTROY_WITH_PARENT,
						       "_Yes",
						       GTK_RESPONSE_ACCEPT,
						       "_No",
						       GTK_RESPONSE_REJECT,
						       "_Cancel",
						       GTK_RESPONSE_REJECT,
						       NULL);
      gtk_dialog_set_default_response (GTK_DIALOG (dialog), GTK_RESPONSE_OK);
      result = nsp_gtk_dialog_run (GTK_DIALOG (dialog));
      g_free (msg);
      nsp_widget_destroy (dialog);
      if (result == GTK_RESPONSE_REJECT ) return FALSE;
      save_cb(NULL, NULL, user_data);
    }
  return TRUE;
}

static void
close_cb (GSimpleAction *action, GVariant *param, gpointer user_data)
{
  GMainLoop *loop;
  GtkWidget *window;
  GtkSourceBuffer *buffer= user_data;
  int *hus = g_object_get_data (G_OBJECT (buffer), "smatrix");
  if ( hus != NULL)
    {
      NspSMatrix *S;
      /* this is a smatrix buffer */
      S = save_buffer_in_smatrix(buffer);
      g_object_set_data (G_OBJECT (buffer), "smatrix_value",S);
      /* we do not unref buffer */
    }
  else
    {
      if ( action != NULL)
	check_buffer_saved (buffer);
      g_object_unref (buffer);
    }
  window =  g_object_get_data (G_OBJECT (buffer), "buffer_window");
  loop = g_object_get_data (G_OBJECT (window), "main_loop");
  if ( loop != NULL) g_main_loop_quit (loop);
  nsp_widget_destroy (window);
}

/* View UI callbacks ------------------------------------------------------------------ */

static void
update_cursor_position (GtkTextBuffer *buffer, gpointer user_data)
{
  gchar *msg;
  gint row, col, chars, tabwidth;
  GtkTextIter iter, start;
  GtkSourceView *view;
  GtkLabel *pos_label;
  GString *str;
#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
  gchar **classes;
  gchar **classes_ptr;
#endif


  g_return_if_fail (GTK_IS_TEXT_VIEW (user_data));

  view = GTK_SOURCE_VIEW (user_data);
  tabwidth = gtk_source_view_get_tab_width (view);
  pos_label = GTK_LABEL (g_object_get_data (G_OBJECT (view), "pos_label"));

  gtk_text_buffer_get_iter_at_mark (buffer,
				    &iter,
				    gtk_text_buffer_get_insert (buffer));

  chars = gtk_text_iter_get_offset (&iter);
  row = gtk_text_iter_get_line (&iter) + 1;

  start = iter;
  gtk_text_iter_set_line_offset (&start, 0);
  col = 0;

  while (!gtk_text_iter_equal (&start, &iter))
    {
      if (gtk_text_iter_get_char (&start) == '\t')
	{
	  col += (tabwidth - (col % tabwidth));
	}
      else
	++col;

      gtk_text_iter_forward_char (&start);
    }

  str = g_string_new ("");

#ifdef HAVE_GTKSOURCEVIEW_CONTEXT_CLASS
  classes = gtk_source_buffer_get_context_classes_at_iter (GTK_SOURCE_BUFFER (buffer),
							   &iter);
  classes_ptr = classes;

  while (classes_ptr && *classes_ptr)
    {
      if (classes_ptr != classes)
	{
	  g_string_append (str, ", ");
	}

      g_string_append_printf (str, "%s", *classes_ptr);
      ++classes_ptr;
    }
  g_strfreev (classes);
#endif

  msg = g_strdup_printf ("char: %d, line: %d, column: %d, classes: %s", chars, row, col, str->str);
  gtk_label_set_text (pos_label, msg);

  g_free (msg);
  g_string_free (str, TRUE);
}

static void
move_cursor_cb (GtkTextBuffer *buffer,
		GtkTextIter   *cursoriter,
		GtkTextMark   *mark,
		gpointer       user_data)
{
  if (mark != gtk_text_buffer_get_insert (buffer))
    return;

  update_cursor_position (buffer, user_data);
}

#if GTK_CHECK_VERSION(4,0,0)
static gboolean
window_deleted_cb (GtkWindow *window, gpointer user_data)
{
  GtkWidget *widget = GTK_WIDGET (window);
#else
static gboolean
window_deleted_cb (GtkWidget *widget, GdkEvent *ev, gpointer user_data)
{
#endif
  GMainLoop *loop=NULL;
  GtkSourceBuffer *buffer;
  GtkSourceView *view = GTK_SOURCE_VIEW (user_data);
  g_return_val_if_fail (GTK_IS_TEXT_VIEW (user_data), TRUE);
  buffer = GTK_SOURCE_BUFFER ( gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));
  windows = g_list_remove (windows, widget);
  /* deinstall buffer motion signal handlers */
  g_signal_handlers_disconnect_matched (buffer,
					G_SIGNAL_MATCH_DATA,
					0, /* signal_id */
					0, /* detail */
					NULL, /* closure */
					NULL, /* func */
					user_data);
  /* be sure to quit the loop if edit was entered in a wait mode (asynchronous) */
  loop = g_object_get_data (G_OBJECT (widget), "main_loop");
  if ( loop != NULL) g_main_loop_quit (loop);
  /* we return FALSE since we want the window destroyed */
  return FALSE;
}

#ifdef HAVE_GTKSOURCEVIEW_GUTTER
#if GTK_CHECK_VERSION(4,0,0)
static void
line_mark_activated (GtkSourceView   *src,
                     GtkTextIter     *iter,
                     guint            button,
                     GdkModifierType  state,
                     gint             n_presses,
                     GtkSourceView   *view)
#else
static void
line_mark_activated (GtkSourceGutter *gutter,
                     GtkTextIter     *iter,
                     GdkEventButton  *ev,
                     GtkSourceView   *view)
#endif
{
  GtkSourceBuffer *buffer;
  GSList *mark_list;
  const gchar *mark_type = MARK_TYPE_2;

  buffer = GTK_SOURCE_BUFFER (gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));

  /* get the marks already in the line */
  mark_list = gtk_source_buffer_get_source_marks_at_line (buffer,
							  gtk_text_iter_get_line (iter),
							  mark_type);

  if (mark_list != NULL)
    {
      /* just take the first and delete it */
      gtk_text_buffer_delete_mark (GTK_TEXT_BUFFER (buffer),
				   GTK_TEXT_MARK (mark_list->data));
    }
  else
    {
      /* no mark found: create one */
      gtk_source_buffer_create_source_mark (buffer,
					    NULL,
					    mark_type,
					    iter);
    }
  g_slist_free (mark_list);
}
#endif

#if 0
static void
drag_data_received_cb (GtkWidget        *widget,
		       GdkDragContext   *context,
		       gint              x,
		       gint              y,
		       GtkSelectionData *selection_data,
		       guint             info,
		       guint             timestamp,
		       gpointer          data)
{
  /* GtkSourceView *view = GTK_SOURCE_VIEW (data); */
  char *drop= (gchar *) gtk_selection_data_get_data (selection_data);
  Sciprintf("drop: %s\n",drop);
}
#endif

/* Window creation functions  */


#ifdef HAVE_GTKSOURCEVIEW_GUTTER

#if 0
static gchar *
mark_tooltip_func (GtkSourceMark *mark,
		   gpointer	  user_data)
{
  GtkTextBuffer *buf;
  GtkTextIter iter;
  gint line, column;

  buf = gtk_text_mark_get_buffer (GTK_TEXT_MARK (mark));

  gtk_text_buffer_get_iter_at_mark (buf, &iter, GTK_TEXT_MARK (mark));
  line = gtk_text_iter_get_line (&iter) + 1;
  column = gtk_text_iter_get_line_offset (&iter);
  /*   if (strcmp (gtk_source_mark_get_category (mark), MARK_TYPE_1) == 0) */
  return g_strdup_printf ("<b>Line</b>: %d\n<i>Column</i>: %d", line, column);
}
#endif

static void
add_source_mark_pixbufs (GtkSourceView *view)
{
  /*
  gtk_source_view_set_mark_category_background (view, MARK_TYPE_2, &color);
  gtk_source_view_set_mark_category_icon_from_stock (view, MARK_TYPE_2, "_No");
  gtk_source_view_set_mark_category_priority (view, MARK_TYPE_2, 2);
  gtk_source_view_set_mark_category_tooltip_markup_func (view,
							 MARK_TYPE_2,
							 mark_tooltip_func,
							 NULL,
							 NULL);
  */
}
#endif

static void button_ok_clicked(GtkWidget *widget, void *user_data)
{
  close_cb (NULL,NULL,user_data);
}

static void button_cancel_clicked(GtkWidget *widget, void *user_data)
{
  GMainLoop *loop;
  GtkWidget *window;
  GtkSourceBuffer *buffer= user_data;
  window =  g_object_get_data (G_OBJECT (buffer), "buffer_window");
  loop = g_object_get_data (G_OBJECT (window), "main_loop");
  if ( loop != NULL) g_main_loop_quit (loop);
  nsp_widget_destroy (window);
}

/* choose a dark style scheme when the gtk theme is dark: the default
 * (classic) scheme is designed for light themes and with a dark theme
 * its current line background is too light for the (light) theme text color.
 * When the theme gives colors to gnome-terminal screens (e.g. aubergine
 * for Yaru-dark) the editor uses the same background (as the nsp terminal).
 * Returns NULL when the default scheme is to be used.
 */

static gchar *edit_rgba_to_hex (const GdkRGBA *c)
{
  return g_strdup_printf ("#%02x%02x%02x", (int) (255*c->red+0.5),
			  (int) (255*c->green+0.5), (int) (255*c->blue+0.5));
}

/* foreground attribute of style @name in @scheme as an xml attribute string */

static gchar *edit_style_foreground (GtkSourceStyleScheme *scheme, const char *name)
{
  GtkSourceStyle *style = gtk_source_style_scheme_get_style (scheme, name);
  gchar *fg = NULL, *res;
  gboolean set = FALSE;
  if ( style != NULL)
    g_object_get (style, "foreground", &fg, "foreground-set", &set, NULL);
  res = ( set && fg != NULL ) ? g_strdup_printf (" foreground=\"%s\"", fg) : g_strdup ("");
  g_free (fg);
  return res;
}

/* a scheme derived from @parent with the gnome-terminal background color:
 * written in the user cache directory and loaded by the scheme manager.
 */

static GtkSourceStyleScheme *edit_terminal_style_scheme (GtkSourceStyleScheme *parent)
{
  GtkSourceStyleSchemeManager *sm = gtk_source_style_scheme_manager_get_default ();
  GdkRGBA fg, bg, cur;
  gchar *dir, *file, *xml, *bg_s, *fg_s, *cur_s, *ln_fg, *cln_fg;
  gboolean ok;

  if ( ! nsp_terminal_theme_colors (&fg, &bg)) return NULL;
  /* current line: background lightened by 8% */
  cur.red = bg.red + 0.08*(1-bg.red);
  cur.green = bg.green + 0.08*(1-bg.green);
  cur.blue = bg.blue + 0.08*(1-bg.blue);
  bg_s = edit_rgba_to_hex (&bg);
  fg_s = edit_rgba_to_hex (&fg);
  cur_s = edit_rgba_to_hex (&cur);
  ln_fg = edit_style_foreground (parent, "line-numbers");
  cln_fg = edit_style_foreground (parent, "current-line-number");
  xml = g_strdup_printf ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
			 "<!-- generated by nsp: %s with the gnome-terminal theme background -->\n"
			 "<style-scheme id=\"nsp-terminal\" name=\"Nsp terminal\" version=\"1.0\" parent-scheme=\"%s\">\n"
			 "  <style name=\"text\" background=\"%s\" foreground=\"%s\"/>\n"
			 "  <style name=\"line-numbers\" background=\"%s\"%s/>\n"
			 "  <style name=\"current-line\" background=\"%s\"/>\n"
			 "  <style name=\"current-line-number\" background=\"%s\"%s/>\n"
			 "</style-scheme>\n",
			 gtk_source_style_scheme_get_id (parent),
			 gtk_source_style_scheme_get_id (parent),
			 bg_s, fg_s, bg_s, ln_fg, cur_s, cur_s, cln_fg);
  dir = g_build_filename (g_get_user_cache_dir (), "nsp", "styles", NULL);
  file = g_build_filename (dir, "nsp-terminal.xml", NULL);
  ok = g_mkdir_with_parents (dir, 0755) == 0 && g_file_set_contents (file, xml, -1, NULL);
  g_free (bg_s); g_free (fg_s); g_free (cur_s); g_free (ln_fg); g_free (cln_fg);
  g_free (xml); g_free (file);
  if ( ! ok ) { g_free (dir); return NULL; }
  gtk_source_style_scheme_manager_prepend_search_path (sm, dir);
  g_free (dir);
  gtk_source_style_scheme_manager_force_rescan (sm);
  return gtk_source_style_scheme_manager_get_scheme (sm, "nsp-terminal");
}

static GtkSourceStyleScheme *edit_default_style_scheme (GtkWidget *view)
{
  static const char *dark_schemes[] = { "Yaru-dark", "oblivion", "solarized-dark", "cobalt", NULL };
  GtkSourceStyleSchemeManager *sm;
  GdkRGBA fg;
  int i;
#if GTK_CHECK_VERSION(4,0,0)
  gtk_widget_get_color (view, &fg);
#else
  gtk_style_context_get_color (gtk_widget_get_style_context (view), GTK_STATE_FLAG_NORMAL, &fg);
#endif
  /* light text color means dark theme */
  if ( 0.299*fg.red + 0.587*fg.green + 0.114*fg.blue < 0.5 ) return NULL;
  sm = gtk_source_style_scheme_manager_get_default ();
  for ( i = 0 ; dark_schemes[i] != NULL ; i++)
    {
      GtkSourceStyleScheme *scheme = gtk_source_style_scheme_manager_get_scheme (sm, dark_schemes[i]);
      if ( scheme != NULL )
	{
	  GtkSourceStyleScheme *terminal = edit_terminal_style_scheme (scheme);
	  return ( terminal != NULL ) ? terminal : scheme;
	}
    }
  return NULL;
}

static GtkWidget *
create_view_window (GtkSourceBuffer *buffer, GtkSourceView *from, const char *comment,
		    int close)
{
  GtkWidget *window, *sw, *view, *vbox, *pos_label,*descr_label;
  GSimpleActionGroup *view_actions;
  GActionGroup *group;

  g_return_val_if_fail (GTK_IS_TEXT_BUFFER (buffer), NULL);
  g_return_val_if_fail (from == NULL || GTK_IS_TEXT_VIEW (from), NULL);

  /* window */
  window = nsp_window_new ();
  nsp_container_set_border_width (window, 0);
  gtk_window_set_title (GTK_WINDOW (window), "GtkSourceView Demo");
  windows = g_list_append (windows, window);

  /* view */
  view = gtk_source_view_new_with_buffer (buffer);

  /* gtk4: the color of a widget not yet in a window is not the theme one */
  if (style_scheme == NULL)
#if GTK_CHECK_VERSION(4,0,0)
    style_scheme = edit_default_style_scheme (window);
#else
    style_scheme = edit_default_style_scheme (view);
#endif
  if (style_scheme)
    gtk_source_buffer_set_style_scheme (buffer, style_scheme);

  g_signal_connect (buffer, "mark-set", G_CALLBACK (move_cursor_cb), view);
  g_signal_connect (buffer, "changed", G_CALLBACK (update_cursor_position), view);
#ifdef HAVE_GTKSOURCEVIEW_GUTTER
  g_signal_connect (view,   "line-mark-activated", G_CALLBACK (line_mark_activated), view);
#endif
#if 0
  g_signal_connect (view,
		    "drag_data_received",
		    G_CALLBACK (drag_data_received_cb),
		    view);
#endif

#if GTK_CHECK_VERSION(4,0,0)
  g_signal_connect (window, "close-request", (GCallback) window_deleted_cb, view);
#else
  g_signal_connect (window, "delete-event", (GCallback) window_deleted_cb, view);
#endif

  /* view actions: inserted in the window with the "view" prefix */
  view_actions = g_simple_action_group_new ();
  g_action_map_add_action_entries (G_ACTION_MAP (view_actions), view_action_entries,
				   G_N_ELEMENTS (view_action_entries), view);
  group = G_ACTION_GROUP (view_actions);
  gtk_widget_insert_action_group (window, "view", group);
  /* the window keeps the reference */
  g_object_set_data_full (G_OBJECT (window), "view_actions",
			  view_actions, (GDestroyNotify) g_object_unref);

  /* save a reference to the window in the buffer for later use
   * but we could have more than one window for a unique buffer
   */
  g_object_set_data (G_OBJECT (buffer), "buffer_window", window);
  g_object_set_data (G_OBJECT (buffer), "buffer_view", view);

  /* keyboard accelerators of view actions */
#if ! GTK_CHECK_VERSION(4,0,0)
  {
    GtkAccelGroup *accel_group = gtk_accel_group_new ();
    gtk_window_add_accel_group (GTK_WINDOW (window), accel_group);
    g_object_set_data_full (G_OBJECT (window), "accel_group",
			    accel_group, (GDestroyNotify) g_object_unref);
  }
#endif
  edit_add_accels (window, group, "view");

  /* misc widgets: the menu bar is inserted at the top of vbox by create_main_window */
  vbox = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0);
  g_object_set_data (G_OBJECT (window), "vbox", vbox);
  sw = nsp_scrolled_window_new ();
#if GTK_CHECK_VERSION(4,0,0)
  gtk_scrolled_window_set_has_frame (GTK_SCROLLED_WINDOW (sw), TRUE);
#else
  gtk_scrolled_window_set_shadow_type (GTK_SCROLLED_WINDOW (sw),
				       GTK_SHADOW_IN);
#endif
  pos_label = gtk_label_new ("Position");
  g_object_set_data (G_OBJECT (view), "pos_label", pos_label);
  if ( comment != NULL )
    {
      descr_label = gtk_label_new (comment);
      g_object_set_data (G_OBJECT (view), "descr_label", descr_label);
    }
  /* layout widgets */
  nsp_container_add (window, vbox);
  if ( comment != NULL )
    nsp_box_pack_start (GTK_BOX (vbox), descr_label, FALSE, FALSE, 0);
  nsp_box_pack_start (GTK_BOX (vbox), sw, TRUE, TRUE, 0);
  nsp_container_add (sw, view);
  nsp_box_pack_start (GTK_BOX (vbox), pos_label, FALSE, FALSE, 0);

  if (close )
    {
      GtkWidget *button,*hbox;
      hbox = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 0);
      button = gtk_button_new_with_mnemonic ("_OK");
      g_signal_connect (button,"clicked",G_CALLBACK (button_ok_clicked),buffer);
      nsp_box_pack_end (GTK_BOX (hbox), button, FALSE, FALSE, 0);
      button = gtk_button_new_with_mnemonic ("_Cancel");
      g_signal_connect (button,"clicked",G_CALLBACK (button_cancel_clicked),buffer);
      nsp_box_pack_end (GTK_BOX (hbox), button, FALSE, FALSE, 0);
      nsp_box_pack_start (GTK_BOX (vbox), hbox, FALSE, FALSE, 0);
    }

  /* setup view */
  gtk_text_view_set_monospace (GTK_TEXT_VIEW (view), TRUE);
  /* default value used */
  gtk_source_view_set_tab_width (GTK_SOURCE_VIEW(view),2);

  /* change view attributes to match those of from */
  if (from)
    {
      edit_set_bool_state (group, "ShowNumbers",
			   gtk_source_view_get_show_line_numbers (from));
      edit_set_bool_state (group, "ShowMarks",
			   gtk_source_view_get_show_line_marks (from));
      edit_set_bool_state (group, "ShowMargin",
			   gtk_source_view_get_show_right_margin (from));
      edit_set_bool_state (group, "HlLine",
			   gtk_source_view_get_highlight_current_line (from));
      edit_set_bool_state (group, "WrapLines",
			   gtk_text_view_get_wrap_mode (GTK_TEXT_VIEW (from)) != GTK_WRAP_NONE);
      edit_set_bool_state (group, "AutoIndent",
			   gtk_source_view_get_auto_indent (from));
      edit_set_bool_state (group, "InsertSpaces",
			   gtk_source_view_get_insert_spaces_instead_of_tabs (from));
      edit_set_int_state (group, "TabWidth", gtk_source_view_get_tab_width (from));
      edit_set_int_state (group, "IndentWidth", gtk_source_view_get_indent_width (from));
    }

#ifdef HAVE_GTKSOURCEVIEW_GUTTER
  add_source_mark_pixbufs (GTK_SOURCE_VIEW (view));
#endif

  /* update the name */
  view_set_title (GTK_TEXT_VIEW (view),FALSE);

  nsp_widget_show_all (vbox);

  return window;
}

static GtkWidget *
create_main_window (GtkSourceBuffer *buffer,int flag,const char *comment,int close)
{
  GtkWidget *window, *vbox, *menubar;
  GSimpleActionGroup *buffer_actions;
  GActionGroup *view_group;
  GMenuModel *model;

  window = create_view_window (buffer, NULL,comment,close);

  /* buffer actions: inserted in the window with the "buf" prefix */
  buffer_actions = g_simple_action_group_new ();
  g_action_map_add_action_entries (G_ACTION_MAP (buffer_actions), buffer_action_entries,
				   G_N_ELEMENTS (buffer_action_entries), buffer);
  gtk_widget_insert_action_group (window, "buf", G_ACTION_GROUP (buffer_actions));
  edit_add_accels (window, G_ACTION_GROUP (buffer_actions), "buf");
  g_object_unref (buffer_actions);

  /* menu bar at the top of the window */
  model = edit_menubar_model (flag);
  vbox = g_object_get_data (G_OBJECT (window), "vbox");
#if GTK_CHECK_VERSION(4,0,0)
  menubar = gtk_popover_menu_bar_new_from_model (model);
  gtk_box_prepend (GTK_BOX (vbox), menubar);
#else
  menubar = gtk_menu_bar_new_from_model (model);
  nsp_box_pack_start (GTK_BOX (vbox), menubar, FALSE, FALSE, 0);
  gtk_box_reorder_child (GTK_BOX (vbox), menubar, 0);
#endif
  g_object_unref (model);
  nsp_widget_show_all (menubar);

  /* preselect menu check items: this also sets up the view */
  view_group = G_ACTION_GROUP (g_object_get_data (G_OBJECT (window), "view_actions"));
  edit_set_bool_state (view_group, "HlBracket", TRUE);
  edit_set_bool_state (view_group, "ShowNumbers", TRUE);
  edit_set_bool_state (view_group, "ShowMarks", TRUE);
  edit_set_bool_state (view_group, "ShowMargin", FALSE);
  edit_set_bool_state (view_group, "AutoIndent", TRUE);
  edit_set_bool_state (view_group, "InsertSpaces", FALSE);
  edit_set_int_state (view_group, "TabWidth", 2);
  edit_set_int_state (view_group, "IndentWidth", -1);

  return window;
}

#ifdef TEST
static void test_get_language (void);
#endif

/**
 * nsp_edit:
 * @fname: file name of file to be edited or %NULL
 * @read_only: a boolean
 * @wait:  a boolean
 *
 * creates a new edit function
 */

int nsp_edit(const char *fname,int read_only, int wait)
{
  GtkWidget *window;
  GtkSourceBuffer *buffer;
  GMainLoop *loop=NULL;
#ifdef TEST
  test_schemes () ;
  test_get_language ();
#endif
  start_sci_gtk(); /* be sure that gtk is started (nsp -nw) */
  /* create buffer */
  buffer = gtk_source_buffer_new (NULL);
  open_file (buffer, fname);
  /* create first window */
  window = create_main_window (buffer,TRUE,NULL,FALSE);
  gtk_window_set_default_size (GTK_WINDOW (window), 600, 400);
  gtk_widget_show (window);
  if ( wait == TRUE )
    {
      loop = g_main_loop_new (NULL,FALSE);
    }
  g_object_set_data (G_OBJECT (window), "main_loop", loop);
  if ( wait == TRUE )
    {
      g_main_loop_run (loop);
    }
  return 0;
}

NspSMatrix *nsp_edit_smatrix(const char *title,const char *comment, NspSMatrix *S)
{
  NspSMatrix *Res;
  int wait = TRUE;
  GtkWidget *window;
  GtkSourceBuffer *buffer;
  GMainLoop *loop=NULL;
  start_sci_gtk(); /* be sure that gtk is started (nsp -nw) */
  /* create buffer */
  buffer = gtk_source_buffer_new (NULL);
  open_smatrix (buffer,title,S);
  /* create first window */
  window = create_main_window (buffer,FALSE,comment,TRUE);
  gtk_window_set_default_size (GTK_WINDOW (window), 600, 400);
  gtk_window_set_title (GTK_WINDOW (window), title);
  gtk_widget_show (window);
  if ( wait == TRUE )
    {
      loop = g_main_loop_new (NULL,FALSE);
    }
  g_object_set_data (G_OBJECT (window), "main_loop", loop);
  if ( wait == TRUE )
    {
      g_main_loop_run (loop);
    }

  Res = g_object_get_data (G_OBJECT (buffer), "smatrix_value");
  g_object_unref (buffer);
  return Res;
}

int nsp_sourceview_cleanup(void)
{
  /* cleanup
  g_list_foreach (windows, (GFunc) nsp_widget_destroy, NULL);
  g_list_free (windows);
  g_object_unref (buffer);
  g_free (style_scheme_id);
  */
  return 0;
}

/*
 * list the schemes
 */

#ifdef TEST
static void test_schemes()
{
  const gchar * const * schemes;
  GtkSourceStyleSchemeManager *sm;
  sm = gtk_source_style_scheme_manager_get_default ();
  schemes = gtk_source_style_scheme_manager_get_scheme_ids (sm);
  g_print ("Available style schemes:\n");
  while (*schemes != NULL)
    {
      const gchar* const *authors;
      gchar *authors_str = NULL;
      style_scheme = gtk_source_style_scheme_manager_get_scheme (sm, *schemes);
      authors = gtk_source_style_scheme_get_authors (style_scheme);
      if (authors != NULL)
	authors_str = g_strjoinv (", ", (gchar **)authors);

      g_print (" - [%s] %s: %s\n",
	       gtk_source_style_scheme_get_id (style_scheme),
	       gtk_source_style_scheme_get_name (style_scheme),
	       gtk_source_style_scheme_get_description (style_scheme) ?
	       gtk_source_style_scheme_get_description (style_scheme) : "");

      if (authors_str) {
	g_print ("   by %s\n",  authors_str);
	g_free (authors_str);
      }
      ++schemes;
    }
  g_print("\n");
}

/*
 * test function which list the languages
 */

static void test_get_language (void)
{
  GtkSourceLanguageManager *lm;
  const gchar * const *ids;
  lm = gtk_source_language_manager_get_default ();
  ids = gtk_source_language_manager_get_language_ids (lm);
  g_assert (ids != NULL);
  g_print ("Available languages:\n");
  while (*ids != NULL)
    {
      GtkSourceLanguage *lang1, *lang2;
      g_print ("[%s]\n",*ids);
      lang1 = gtk_source_language_manager_get_language (lm, *ids);
      g_assert (lang1 != NULL);
      g_assert (GTK_IS_SOURCE_LANGUAGE (lang1));
      g_assert_cmpstr (*ids, == , gtk_source_language_get_id (lang1));
      /* langs are owned by the manager */
      lang2 = gtk_source_language_manager_get_language (lm, *ids);
      g_assert (lang1 == lang2);
      ++ids;
    }
}
#endif


static GtkSourceLanguage *nsp_gtksource_language (void)
{
  static  GtkSourceLanguageManager *lm=NULL;
  GtkSourceLanguage *nsp;
  gchar *lang_dirs[] = {NULL, NULL};
  char nsp_lang[FSIZE+1];
  if ( lm == NULL )
    {
      nsp_path_expand("NSP/config/language-specs",nsp_lang,FSIZE);
      lang_dirs[0]= nsp_lang;
      lm = gtk_source_language_manager_new ();
      gtk_source_language_manager_set_search_path (lm, (void *) lang_dirs);
    }
  nsp = gtk_source_language_manager_get_language(lm,"nsp");
  return nsp;
}

static void view_set_title (GtkTextView   *view, int read_only)
{
  GtkWidget *window;
  GtkSourceBuffer *buffer = GTK_SOURCE_BUFFER (gtk_text_view_get_buffer (GTK_TEXT_VIEW (view)));
  char *pretty_name = buffer_pretty_name (buffer);
  char *title;
  if (read_only == TRUE )
    title = g_strconcat ("nsp view - ", pretty_name, NULL);
  else
    title = g_strconcat ("nsp edit - ", pretty_name, NULL);
  window =  g_object_get_data (G_OBJECT (buffer), "buffer_window");
  if ( window)   gtk_window_set_title (GTK_WINDOW (window), title);
  g_free (pretty_name);
  g_free (title);
}

/* return a name to store in the view
 */

static char *buffer_pretty_name (GtkSourceBuffer *buffer)
{
  static int untitled_serial=1;
  char *filename = g_object_get_data (G_OBJECT (buffer), "filename");
  if (filename)
    {
      char *p;
      char *result = g_path_get_basename (filename);
      p = strchr (result, '/');
      if (p)
	*p = '\0';
      return result;
    }
  else
    {
      int *hus = g_object_get_data (G_OBJECT (buffer), "untitled_serial"),us;
      if ( hus == NULL)
	{
	  us = untitled_serial++;
	  g_object_set_data (G_OBJECT (buffer), "untitled_serial", GINT_TO_POINTER(us));
	}
      else
	{
	  us = GPOINTER_TO_INT(hus);
	}
      return  ( us == 1 ) ?  g_strdup ("Untitled"): g_strdup_printf ("Untitled #%d", us);
    }
}
