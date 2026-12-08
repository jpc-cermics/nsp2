/* testtext.c
 * Copyright (C) 2000 Red Hat, Inc
 * Author: Havoc Pennington
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License as published by the Free Software Foundation; either
 * version 2 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, write to the
 * Free Software Foundation, Inc., 59 Temple Place - Suite 330,
 * Boston, MA 02111-1307, USA.
 *
 *
 * Adapted from the testtext.c file in gtk+/tests
 * to be used as a terminal for Nsp jpc (2006-2019).
 * Note: you can use
 *   gconftool-2 -s /desktop/gnome/interface/gtk_key_theme -t string Emacs
 * to set up emacs editing mode in gtk widgets but note that some editing
 * keys are redefined here as in emacs mode.
 *
 */

#include <stdio.h>
#include <sys/stat.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <setjmp.h>
#include <signal.h>
#include <unistd.h> /* for isatty */
#ifndef _WIN32
#include <fcntl.h>
#include <poll.h>
#endif
#include <readline/readline.h>
#include <readline/history.h>

#include <nsp/nsp.h>
#include <nsp/nsptcl.h> /* for nsp_get_extension */
#include <nsp/file.h>
#include <nsp/smatrix.h>
#include <nsp/gtksci.h>
#include <nsp/command.h>
#include <nsp/sciio.h>
#include <nsp/eval.h>
#include <nsp/nspthreads.h>
#include <nsp/system.h>

#include <gtk/gtk.h>
#include <nsp/gtkcompat.h>
#include <gdk/gdkkeysyms.h>

/* gtk3: stop the emission of the key-press-event signal (gtk4 key
 * controllers stop the propagation by returning TRUE)
 */
#if GTK_CHECK_VERSION(4,0,0)
#define NSPTV_STOP_KEY(widget)
#else
#define NSPTV_STOP_KEY(widget) g_signal_stop_emission_by_name (widget, "key_press_event")
#endif

#ifdef WIN32
#define sigsetjmp(x,y) setjmp(x)
#define siglongjmp(x,y) longjmp(x,y)
#endif


extern void controlC_handler (int sig);
extern void controlC_handler_void (int sig);
extern GtkWidget *create_main_menu( GtkWidget  *window);
extern pGet_char nsp_set_getchar_fun(pGet_char F);
extern SciReadFunction nsp_set_readline_fun(SciReadFunction F);
extern char *nsp_prompt(void);

typedef struct _view_history view_history;

struct _view_history {
  GList *history, *history_tail, *history_cur;
  int history_size, dir ; /* dir = 0,1,-1 */
};

#define MAX_HISTORY_SIZE 512

typedef struct _Buffer Buffer;

struct _Buffer
{
  gint refcount;
  GtkTextBuffer *buffer;
  GtkTextTag *not_editable_tag;
  GtkTextTag *center_tag;
  GtkTextMark *mark;
  GtkTextMark *completion_mark;
};

typedef struct _View View;

struct _View
{
  GtkWidget *window;
  GtkWidget *text_view;
  Buffer *buffer;
  view_history *view_history;
  gchar *nsp_expr; /* used to store string to pass to nsp interpreter*/
  GAsyncQueue *read_queue, *write_queue;
  gpointer user_data;
};

static jmp_buf my_env;
/* static View *view=NULL; */

static Buffer *nsptv_create_buffer(void);
static View   *nsptv_create_view(Buffer *buffer);
static void    nsp_insert_prompt(View *view,const char *prompt);
static void    nsp_eval_pasted_from_clipboard(const gchar *nsp_expr,View *view,
					      int position, GtkTextIter iter);
static int     Xorgetchar_textview(void);
static void    readline_textview(Tokenizer *T,char *prompt, char *buffer,
				 int *buf_size, int *len_line, int *eof);
static int     nsp_print_to_textview(const char *fmt, va_list ap);
static int  nsp_print_to_textview_internal(View *view,const char *fmt, va_list ap);
static void nsptv_insert_text(View *view,const char *text);
static void nsptv_stdout_drain(View *view);
static void nsptv_stdout_redirect(void);
static void nsptv_font_init(View *view);
static gboolean nsptv_font_key(guint keyval, GdkModifierType state);
static View *nsptv_get_view(const char *str);

static void    nsp_textview_gtk_main(void);
static void    nsp_textview_gtk_main_quit(void);

/**
 * nsptv_insert_logo:
 * @view:
 *
 * insert the nsp logo in textview at first position.
 * must be called from gtk main thread
 *
 **/

static void nsptv_buffer_insert_pixbuf (GtkTextBuffer *buffer, GtkTextIter *iter, GdkPixbuf *pixbuf)
{
#if GTK_CHECK_VERSION(4,0,0)
  GdkTexture *texture = gdk_texture_new_for_pixbuf (pixbuf);
  gtk_text_buffer_insert_paintable (buffer, iter, GDK_PAINTABLE (texture));
  g_object_unref (texture);
#else
  gtk_text_buffer_insert_pixbuf (buffer, iter, pixbuf);
#endif
}

static void nsptv_insert_logo (View *view)
{
  GtkTextIter iter,start,end;
  GdkPixbuf *pixbuf;
  if ((pixbuf = nsp_gtksci_pixbuf("nsp-logo.png")) == NULL) return;
  gtk_text_buffer_get_iter_at_offset (view->buffer->buffer, &iter, 0);
  nsptv_buffer_insert_pixbuf (view->buffer->buffer, &iter, pixbuf);
  gtk_text_buffer_insert (view->buffer->buffer, &iter, "\n",-1);
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);
  g_object_unref (pixbuf);
}

/**
 * nsptv_delete_callback:
 * @window:
 * @event:
 * @data:
 *
 * delete callback for the text_view widget
 *
 * Returns:
 **/

#if GTK_CHECK_VERSION(4,0,0)
static gboolean nsptv_delete_callback (GtkWindow *window, gpointer data)
#else
static gint nsptv_delete_callback (GtkWidget *window, GdkEventAny *event, gpointer data)
#endif
{
  /* take care here that we want to quit the gtk_main */
  sci_clear_and_exit(0);
  return TRUE;
}

/**
 * nsptv_create_buffer:
 * @void:
 *
 * GtkTextBuffer creation.
 *
 * Returns: a new #Buffer object.
 **/

static Buffer *nsptv_create_buffer (void)
{
  Buffer *buffer;
  buffer = g_new (Buffer, 1);
  buffer->buffer = gtk_text_buffer_new (NULL);
  buffer->refcount = 1;
  buffer->not_editable_tag =
#ifdef BEBUG_EDITABLE
    gtk_text_buffer_create_tag (buffer->buffer, NULL,
                                "editable", FALSE,
                                "foreground", "purple", NULL);
#else
  gtk_text_buffer_create_tag (buffer->buffer, NULL,
			      "editable", FALSE,NULL);
#endif
  buffer->center_tag =
    gtk_text_buffer_create_tag (buffer->buffer,NULL,
				"justification", GTK_JUSTIFY_CENTER,NULL,
				"editable",FALSE,"foreground", "purple", NULL);
  buffer->mark = NULL;
  buffer->completion_mark = gtk_text_mark_new("completion",FALSE);
  return buffer;
}

static void nsptv_buffer_ref (Buffer *buffer)
{
  buffer->refcount++;
}

static void nsptv_buffer_unref (Buffer *buffer)
{
  buffer->refcount--;
  if (buffer->refcount == 0)
    {
      g_object_unref (buffer->buffer);
      g_free (buffer);
    }
}


static void nsptv_cursor_set_callback (GtkTextBuffer     *buffer,
				       const GtkTextIter *location,
				       GtkTextMark       *mark,
				       gpointer           user_data)
{
  /* Redraw tab windows if the cursor moves
   * on the mapped widget (windows may not exist before realization).
   */
  GtkTextView *text_view = GTK_TEXT_VIEW (user_data);
  if (gtk_widget_get_mapped (GTK_WIDGET (text_view)) &&
      mark == gtk_text_buffer_get_insert (buffer))
    {

    }
}

static void nsptv_append_history(char *text,view_history *data, int readline_add)
{
  /* readline history */
  if ( readline_add == TRUE)  add_history (text);
  /* textview history */
  if ( data == NULL) return ;
  if ( data->history_tail == NULL)
    {
      /* first insertion.
       */
      data->history = g_list_append (NULL, g_strdup (text));
      data->history_tail =data->history_cur= data->history;
      data->dir = 0;
      return;
    }
  if (text[0] != '\0' && strcmp (text, data->history_tail->data) != 0)
    {
      /* do not insert repetitions */
      GList *loc=  g_list_append(data->history_tail, g_strdup (text));
      if ( loc == NULL) {}
      data->history_tail =data->history_cur= data->history_tail->next;
      data->dir = 0;
    }
  else
    {
      /* no insertion */
      data->history_cur=data->history_tail;
      data->dir = 0;
      return;
    }

  if (data->history_size == MAX_HISTORY_SIZE)
    {
      /* delete the first item in history
       * but we should only get here if an insertion
       * was performed.
       */
      g_free (data->history->data);
      data->history = g_list_delete_link (data->history, data->history);
      data->dir = 0;
    }
  else
    {
      data->history_size++;
    }
}

static void nsptv_clear_history(View *view)
{
  view_history *data = view->view_history;
  GList *history = data->history;
  while ( history != NULL)
    {
      g_free (history->data);
      history = g_list_delete_link (history, history);
    }
}

static char *nsptv_history_up(view_history *data)
{
  if ( data == NULL) return NULL;
  if ( data->history_cur == NULL) return NULL;
  if (data->dir != 0 && data->history_cur->prev != NULL) {
    data->history_cur = data->history_cur->prev;
  }
  data->dir = 1;
  return data->history_cur->data;
}

static char *nsptv_history_down(view_history *data)
{
  if ( data == NULL) return NULL;
  if ( data->history_cur == NULL) return NULL;
  if ( data->dir == 0 ) return NULL;
  if ( data->history_cur->next != NULL) {
    data->dir = -1;
    data->history_cur = data->history_cur->next;
  } else {
    data->dir = 0;
    return NULL;
  }
  return data->history_cur->data;
}

/* delete the info text added when completion is inserted
 */

static void nsptv_delete_completion_infos(View *view)
{
  GtkTextIter start, end;
  GtkTextMark *completion_mark;
  /* test if we have a completion mark by testing if the text buffer contains a
   * mark named completion.
   * if yes then delete the characters from the completion mark (in fact the completion mark + one
   * character) to the end of the buffer.
   */
  completion_mark = gtk_text_buffer_get_mark(view->buffer->buffer, "completion");
  if ( completion_mark == NULL) return ;
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &start,
				    completion_mark);
  /* delete from start+1 to end of buffer
   */
  gtk_text_iter_forward_char (&start);
  gtk_text_buffer_delete(view->buffer->buffer,&start,&end);
  gtk_text_buffer_delete_mark(view->buffer->buffer,
			      view->buffer->completion_mark);
}

/* insert possible completions for pathnames using
 * readline to build the possible list.
 */

static void nsptv_insert_completions(View *view)
{
  char str_expanded[FSIZE+1];
  GtkTextIter start, end,iter;
  int i=1,ln;
  char **matches;
  gchar *search_string=NULL, *str;
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  /*
   * search_string is the current statement inserted after the nsp prompt.
   */
  if ( view->buffer->mark != NULL )
    {
      gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
      search_string = gtk_text_iter_get_text (&iter, &end);
    }
  else
    {
      search_string = gtk_text_iter_get_text (&start, &end);
    }

  if ( (ln= strlen(search_string)) == 0) return;
  str = search_string;
  for ( i = ln -1 ; i >= 0 ; i--)
    {
      char c = search_string[i];
      if ( c == '"' || c == '\'' || c == ' ' ) str = search_string + i+1;
    }
  nsp_path_expand(str,str_expanded,FSIZE);
  matches = rl_completion_matches (str_expanded, rl_filename_completion_function);
  if ( matches == NULL || matches[0] == NULL ) return ;
  /* we insert the proposed completion */

  gtk_text_buffer_insert (view->buffer->buffer, &end,
			  matches[0] +strlen(str_expanded) ,-1);
  if ( matches[1] != NULL )
    {
      int i=1;
      /* fix the completion mark before inserting possible completions */
      gtk_text_iter_backward_char (&end);
      gtk_text_buffer_add_mark(view->buffer->buffer, view->buffer->completion_mark, &end);
      gtk_text_iter_forward_char (&end);
      gtk_text_buffer_insert (view->buffer->buffer, &end,"\n",-1);
      while ( matches[i] != NULL)
	{
	  gtk_text_buffer_insert (view->buffer->buffer, &end,matches[i],-1);
	  gtk_text_buffer_insert (view->buffer->buffer, &end,"\n",-1);
	  i++;
	}
      /* put the mark before the completion */
      gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,
					view->buffer->completion_mark);
      gtk_text_iter_forward_char (&iter);
      gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
    }
  i=0;while ( matches[i] != NULL) { free(matches[i]);i++;} free(matches);
}


static void nsptv_key_press_return(View *view,int stop_signal)
{
  GtkTextIter start, end,iter;
  gchar *search_string=NULL;
  GtkTextBuffer *buffer = view->buffer->buffer;
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  if ( view->buffer->mark != NULL )
    {
      gtk_text_buffer_get_iter_at_mark (buffer, &iter,view->buffer->mark);
      search_string = gtk_text_iter_get_text (&iter, &end);
    }
  else
    {
      search_string = gtk_text_iter_get_text (&start, &end);
    }
  if ( search_string[0] != '\0' && search_string[0] != '\n' )
    nsptv_append_history(search_string,  view->view_history, TRUE);
  if (1) /* search_string[strlen(search_string)-1] != '\n') */
    {
      gtk_text_buffer_insert (buffer, &end, "\n",-1);
      gtk_text_buffer_get_bounds (buffer, &start, &end);
      if ( view->buffer->mark == NULL)
	view->buffer->mark = gtk_text_buffer_create_mark (buffer, NULL, &end, TRUE);
      else
	gtk_text_buffer_move_mark (buffer, view->buffer->mark, &end);
    }
  gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
				view->buffer->mark,
				0, TRUE, 0.0, 1.0);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);
  gtk_text_buffer_place_cursor (view->buffer->buffer,&end);
  if ( stop_signal == TRUE )
    NSPTV_STOP_KEY (view->text_view);
  view->nsp_expr= search_string;
  nsp_textview_gtk_main_quit();
}

/* callback dealing with keypressed in text view
 */

#define GDK_KEY(name) CNAME(GDK_KEY_,name) 

#if GTK_CHECK_VERSION(4,0,0)
/* gtk4 has no key themes: emulate the bindings of the gtk3 Emacs key theme
 * (share/themes/Emacs/gtk-3.0/gtk-keys.css, text entry and text view sets)
 * which are not handled by nsptv_key_press (Ctrl+p,n,a,b,c,l are).
 * Deletions through "delete-from-cursor" are interactive: non editable
 * text (prompt, previous output) is kept.
 */

static void nsptv_emacs_move(GtkWidget *tv, GtkMovementStep step, int count, gboolean extend)
{
  g_signal_emit_by_name (tv, "move-cursor", step, count, extend);
}

static void nsptv_emacs_delete(GtkWidget *tv, GtkDeleteType type, int count)
{
  g_signal_emit_by_name (tv, "delete-from-cursor", type, count);
}

static gboolean nsptv_emacs_key(GtkWidget *tv, guint keyval, GdkModifierType state)
{
  GdkModifierType mods = state & (GDK_CONTROL_MASK|GDK_ALT_MASK|GDK_SHIFT_MASK);
  gboolean extend = (mods & GDK_SHIFT_MASK) != 0;
  mods &= ~GDK_SHIFT_MASK;
  keyval = gdk_keyval_to_lower (keyval);
  if ( mods == GDK_CONTROL_MASK )
    {
      switch ( keyval )
	{
	case GDK_KEY_f: nsptv_emacs_move (tv, GTK_MOVEMENT_LOGICAL_POSITIONS, 1, extend); return TRUE;
	case GDK_KEY_e: nsptv_emacs_move (tv, GTK_MOVEMENT_PARAGRAPH_ENDS, 1, extend); return TRUE;
	case GDK_KEY_d: nsptv_emacs_delete (tv, GTK_DELETE_CHARS, 1); return TRUE;
	case GDK_KEY_h: nsptv_emacs_delete (tv, GTK_DELETE_CHARS, -1); return TRUE;
	case GDK_KEY_k: nsptv_emacs_delete (tv, GTK_DELETE_PARAGRAPH_ENDS, 1); return TRUE;
	case GDK_KEY_u:
	  nsptv_emacs_move (tv, GTK_MOVEMENT_PARAGRAPH_ENDS, -1, FALSE);
	  nsptv_emacs_delete (tv, GTK_DELETE_PARAGRAPH_ENDS, 1);
	  return TRUE;
	case GDK_KEY_w: nsptv_emacs_delete (tv, GTK_DELETE_WORD_ENDS, -1); return TRUE;
	case GDK_KEY_y: g_signal_emit_by_name (tv, "paste-clipboard"); return TRUE;
	case GDK_KEY_space:
	case GDK_KEY_KP_Space: g_signal_emit_by_name (tv, "set-anchor"); return TRUE;
	}
    }
  else if ( mods == GDK_ALT_MASK )
    {
      switch ( keyval )
	{
	case GDK_KEY_b: nsptv_emacs_move (tv, GTK_MOVEMENT_WORDS, -1, extend); return TRUE;
	case GDK_KEY_f: nsptv_emacs_move (tv, GTK_MOVEMENT_WORDS, 1, extend); return TRUE;
	case GDK_KEY_d: nsptv_emacs_delete (tv, GTK_DELETE_WORD_ENDS, 1); return TRUE;
	case GDK_KEY_backslash: nsptv_emacs_delete (tv, GTK_DELETE_WHITESPACE, 1); return TRUE;
	case GDK_KEY_space:
	case GDK_KEY_KP_Space:
	  nsptv_emacs_delete (tv, GTK_DELETE_WHITESPACE, 1);
	  g_signal_emit_by_name (tv, "insert-at-cursor", " ");
	  return TRUE;
	}
    }
  return FALSE;
}
#endif

static gboolean nsptv_key_press(GtkWidget *widget, guint keyval, GdkModifierType state, gpointer xdata)
{
  GtkTextIter start, end,iter;
  GtkTextMark *cursor_mark;
  View *view= xdata;
  char *str;
  view_history *data  = view->view_history;

  /* Ctrl+plus, Ctrl+minus, Ctrl+0: font size */
  if ( nsptv_font_key(keyval,state) ) return TRUE;

  /* delete extra info added by completion  */
  nsptv_delete_completion_infos(view);

#if GTK_CHECK_VERSION(4,0,0)
  /* emacs bindings of the gtk3 key theme */
  if ( nsptv_emacs_key (view->text_view, keyval, state) ) return TRUE;
#endif

  /*fprintf(stderr,"key pressed\n");*/
  switch ( keyval )
    {
    case GDK_KEY(Page_Up):
    case GDK_KEY(Page_Down):
      return FALSE;
    case GDK_KEY(Tab ):
      nsptv_insert_completions(view);
      return TRUE;
    case GDK_KEY(KP_Enter):
    case GDK_KEY(Return):
      nsptv_key_press_return(view,TRUE);
      return TRUE;
    case GDK_KEY(Up):
      if ( state & GDK_SHIFT_MASK ) {
        return FALSE;
      }
      goto up;
      break;
    case GDK_KEY(Down):
      if ( state & GDK_SHIFT_MASK ) {
        return FALSE;
      }
      goto down;
      break;
    case 'p':
      if ( state & GDK_CONTROL_MASK )
	{
	  goto up;
	}
      goto def;
      break;
    case 'n':
      if ( state & GDK_CONTROL_MASK )
	{
	  goto down;
	}
      goto def;
      break;
    case 'c':
      if ( state & GDK_CONTROL_MASK )
	{
	  goto ctrl_c;
	}
      goto def;
      break;
    case 'l' :
      if ( state & GDK_CONTROL_MASK )
	{
	  goto ctrl_l;
	}
      goto def;
      break;
    case GDK_KEY(Left ):
      if ( state & GDK_SHIFT_MASK ) {
        return FALSE;
      }
      cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
      gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,cursor_mark);
      gtk_text_iter_backward_char (&iter);
      if (gtk_text_iter_can_insert (&iter,gtk_text_view_get_editable(GTK_TEXT_VIEW(view->text_view)))) {
        gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
        gtk_text_view_scroll_to_iter(GTK_TEXT_VIEW (view->text_view),
                                     &iter,
                                     0, FALSE, 0.0, 1.0);
      } else {
        if ( view->buffer->mark != NULL) {
          gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
          gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
          gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
                                        view->buffer->mark,
                                        0, TRUE, 1.0, 1.0);
          }

      }
      return TRUE;
    case 'b' :
      if ( state & GDK_CONTROL_MASK )
	{
	  cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
	  gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,cursor_mark);
	  gtk_text_iter_backward_char (&iter);
	  if (gtk_text_iter_can_insert (&iter,gtk_text_view_get_editable(GTK_TEXT_VIEW(view->text_view))))
	    {
	      gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
	    }
          gtk_text_view_scroll_to_iter(GTK_TEXT_VIEW (view->text_view),
					&iter,
					0, TRUE, 0.0, 1.0);
	  return TRUE;
	}
      goto def;
      break;
    case 'a':
      if ( state & GDK_CONTROL_MASK )
	{
	  if ( view->buffer->mark != NULL)
	    {
	      gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
	      gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
              gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
					    view->buffer->mark,
					    0, TRUE, 1.0, 1.0);
	    }
	  return TRUE;
	}
      goto def;
      break;
 case GDK_KEY(KP_Home):
 case GDK_KEY(Home):
      if ( state & GDK_SHIFT_MASK ) {
        gtk_text_buffer_get_selection_bounds(view->buffer->buffer,&start, &end);
      }
      if (view->buffer->mark != NULL) {
        gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
        gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
        if ( state & GDK_SHIFT_MASK ) {
          gtk_text_buffer_select_range(view->buffer->buffer,&iter,&end);
        }
        /*gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
	*			view->buffer->mark,
	*			0, TRUE, 1.0, 1.0);
        */
       }
      return TRUE;
 case GDK_KEY(KP_End):
 case GDK_KEY(End):
      if ( state & GDK_SHIFT_MASK ) {
        gtk_text_buffer_get_selection_bounds(view->buffer->buffer,&start, &end);
      }
      if (view->buffer->mark != NULL) {
        gtk_text_buffer_get_bounds (view->buffer->buffer, &end, &iter);
        gtk_text_buffer_place_cursor (view->buffer->buffer,&iter);
        if ( state & GDK_SHIFT_MASK ) {
          gtk_text_buffer_select_range(view->buffer->buffer,&iter,&start);
        }
        cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
        gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
                                      cursor_mark,
                                      0, TRUE, 1.0, 1.0);

       }
      return TRUE;
 case GDK_KEY(Control_L ):
 case GDK_KEY(Control_R ):
      /* fprintf(stderr,"un controle \n"); */
      return FALSE;
    default:
      goto def;
      break;
    }
  return FALSE;
 up:    str = nsptv_history_up(data);
  /* fprintf(stdout,"up pressed\n"); */
  if (str != NULL) {
    /* fprintf(stdout,"insert text\n"); */
    gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
    if (view->buffer->mark != NULL) {
      gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
      gtk_text_buffer_delete(view->buffer->buffer,&iter,&end);
    }
    gtk_text_buffer_insert (view->buffer->buffer, &end, str, -1);
    gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
    gtk_text_buffer_place_cursor (view->buffer->buffer,&end);
    cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
    gtk_text_view_scroll_to_mark(GTK_TEXT_VIEW (view->text_view),
				   cursor_mark,
				   0, TRUE, 1.0, 1.0);
  }
  NSPTV_STOP_KEY (widget);
  return TRUE;
 down:
  str = nsptv_history_down(data);
  /* fprintf(stdout,"down pressed\n"); */
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  if (view->buffer->mark != NULL) {
     gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,view->buffer->mark);
     gtk_text_buffer_delete(view->buffer->buffer,&iter,&end);
  }
  if (str != NULL) {
    /* fprintf(stdout,"insert text\n"); */
    gtk_text_buffer_insert (view->buffer->buffer, &end, str, -1);
    gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
    gtk_text_buffer_place_cursor (view->buffer->buffer,&end);
    cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
    gtk_text_view_scroll_to_mark(GTK_TEXT_VIEW (view->text_view),
				   cursor_mark,
				   0, TRUE, 1.0, 1.0);
  } else {
    if (view->buffer->mark != NULL) {
        gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
				view->buffer->mark,
				0, TRUE, 1.0, 1.0);
    }
  }
  NSPTV_STOP_KEY (widget);
  return TRUE;
 ctrl_l :
  /* clear the terminal window */
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  gtk_text_buffer_delete(view->buffer->buffer,&start,&end);
  gtk_text_buffer_move_mark (view->buffer->buffer, view->buffer->mark, &end);
  /* nsp_textview_insert_logo(view); */
  nsptv_key_press_return(view,TRUE);
  return TRUE;
 ctrl_c:
  /* fprintf(stderr,"un controle C\n"); */
  return FALSE;
 def:
  /* if we are at a position when insertion is not possible
   * we jump to end of text view where we are allowed
   * to enter text
   */
  cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
  gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,cursor_mark);
  if ( ! gtk_text_iter_can_insert (&iter,gtk_text_view_get_editable(GTK_TEXT_VIEW(view->text_view))))
    {
      gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
      gtk_text_buffer_place_cursor (view->buffer->buffer,&end);
      cursor_mark = gtk_text_buffer_get_insert (view->buffer->buffer);
      gtk_text_view_scroll_to_mark(GTK_TEXT_VIEW (view->text_view),
				   cursor_mark,
				   0, FALSE, 1.0, 1.0);
    }
  /* we can here return TRUE or FALSE
   * TRUE and character won't be echoed
   * FALSE and character will be echoed
   */
  return FALSE;
}

#if GTK_CHECK_VERSION(4,0,0) && defined(G_OS_WIN32)
/* from <windows.h> (not included here to avoid name clashes) */
__declspec(dllimport) short __stdcall GetKeyState (int nVirtKey);
#ifndef VK_SHIFT
#define VK_SHIFT   0x10
#define VK_CONTROL 0x11
#define VK_MENU    0x12
#endif
#endif

#if GTK_CHECK_VERSION(4,0,0)
static gboolean nsptv_key_pressed_callback(GtkEventControllerKey *controller, guint keyval,
					   guint keycode, GdkModifierType state, gpointer xdata)
{
  GtkWidget *widget = gtk_event_controller_get_widget (GTK_EVENT_CONTROLLER (controller));
  /* XXX temporary debug: NSP_DEBUG_KEYS=1 prints the key events */
  if ( g_getenv ("NSP_DEBUG_KEYS") != NULL )
    fprintf (stderr, "key: keyval=0x%x (%s) keycode=0x%x state=0x%x\n",
	     keyval, gdk_keyval_name (keyval) ? gdk_keyval_name (keyval) : "?",
	     keycode, (unsigned) state);
#ifdef G_OS_WIN32
  /* When gdk cannot load the Windows keyboard layout dll (e.g. under wine:
   * "Failed to load keyboard layout DLL") letters come with keyval
   * VoidSymbol and the modifiers are lost (state 0), but the keycode is
   * still the virtual-key code ('A'..'Z' for letters). Ctrl+letter and
   * Alt+letter are then rebuilt with the modifier state asked to Windows;
   * plain letters are left unchanged (inserted through the input method).
   */
  if ( keyval == GDK_KEY_VoidSymbol && keycode >= 'A' && keycode <= 'Z'
       && ((GetKeyState (VK_CONTROL) & 0x8000) || (GetKeyState (VK_MENU) & 0x8000)) )
    {
      keyval = GDK_KEY_a + (keycode - 'A');
      if ( GetKeyState (VK_CONTROL) & 0x8000 ) state |= GDK_CONTROL_MASK;
      if ( GetKeyState (VK_MENU) & 0x8000 ) state |= GDK_ALT_MASK;
      if ( GetKeyState (VK_SHIFT) & 0x8000 ) state |= GDK_SHIFT_MASK;
    }
#endif
  return nsptv_key_press(widget, keyval, state, xdata);
}
#else
static gboolean nsptv_key_press_callback(GtkWidget *widget, GdkEventKey *event, gpointer xdata)
{
  return nsptv_key_press(widget, event->keyval, event->state, xdata);
}
#endif

void nsp_clc(void)
{
  GtkTextIter start,end;
  View *view= nsptv_get_view("clc");
  if ( view == NULL )
    {
      /* send a Ctrl-l to the terminal */
      printf("\033[2J\033[H");
      return;
    }
  else
    {
      gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
      gtk_text_buffer_delete(view->buffer->buffer,&start,&end);
      gtk_text_buffer_move_mark (view->buffer->buffer, view->buffer->mark, &end);
      /* nsp_textview_insert_logo(view); */
      nsptv_key_press_return(view,TRUE);
    }
}

/* paste with middle button, redefined: the text is evaluated */

static void nsptv_middle_paste(View *view, const gchar *str, double wx, double wy)
{
  GtkTextIter iter;
  gint x,y;
  GtkTextView *text_view =GTK_TEXT_VIEW(view->text_view);
  /* place the cursor mark at clicked position */
  gtk_text_view_window_to_buffer_coords(text_view,GTK_TEXT_WINDOW_WIDGET,
					wx,wy,&x,&y);
  gtk_text_view_get_iter_at_position (text_view,&iter,NULL,x,y);
  gtk_text_iter_forward_char (&iter);
  nsptv_delete_completion_infos(view);
  if ( str ) nsp_eval_pasted_from_clipboard(str,view,0,iter);
}

#if GTK_CHECK_VERSION(4,0,0)

typedef struct { View *view; double x, y;} nsptv_paste_info;

static void nsptv_primary_text_ready(GObject *source, GAsyncResult *res, gpointer data)
{
  nsptv_paste_info *info = data;
  gchar *str = gdk_clipboard_read_text_finish (GDK_CLIPBOARD (source), res, NULL);
  if ( str != NULL )
    {
      nsptv_middle_paste(info->view, str, info->x, info->y);
      g_free(str);
    }
  g_free(info);
}

static void nsptv_middle_pressed(GtkGestureClick *gesture, gint n_press, gdouble x, gdouble y,
				 gpointer xdata)
{
  View *view= xdata;
  nsptv_paste_info *info = g_new(nsptv_paste_info,1);
  /* the default paste of the text view is not wanted */
  gtk_gesture_set_state (GTK_GESTURE (gesture), GTK_EVENT_SEQUENCE_CLAIMED);
  gtk_widget_grab_focus (view->text_view);
  info->view = view; info->x = x; info->y = y;
  gdk_clipboard_read_text_async (gtk_widget_get_primary_clipboard (view->text_view),
				 NULL, nsptv_primary_text_ready, info);
}

#else

static gint
nsptv_button_press_callback(GtkWidget *widget, GdkEventButton *event,gpointer xdata)
{
  View *view= xdata;
  GtkTextView *text_view =GTK_TEXT_VIEW(view->text_view);
  gtk_widget_grab_focus (view->text_view);
  if (event->type == GDK_BUTTON_PRESS && event->button == 2 )
    {
      GtkClipboard *clipboard = gtk_widget_get_clipboard (GTK_WIDGET (text_view),
							    GDK_SELECTION_PRIMARY);
      gchar *str = gtk_clipboard_wait_for_text(clipboard);
      g_signal_stop_emission_by_name (text_view, "button_press_event");
      nsptv_middle_paste(view, str, event->x, event->y);
      if ( str ) g_free(str);
      return TRUE;
    }
  return FALSE;
}

#endif

/**
 * Xorgetchar_textview:
 * @void:
 *
 * wait for a character when top level
 * is a textview. This function is only used
 * through  nsp_set_getchar_fun(Xorgetchar_textview).
 *
 * Returns: an integer
 **/

static int Xorgetchar_textview(void)
{
  static int count=0;
  View *view;
  if ( nsp_check_events_activated()== FALSE) return(getchar());
  view = nsptv_get_view("Xorgetchar_textview");
  if ( view->nsp_expr != NULL )
    {
      int val1;
      if (count <= strlen(view->nsp_expr))
	{
	  val1 = view->nsp_expr[count];
	  g_print ("char returned '%c'\n",val1);
	  count++;
	}
      else
	{
	  g_print ("char returned <return>\n");
	  val1 = '\n';
	  /* g_free(nsp_expr);*/ view->nsp_expr=NULL;count=0;
	}
      return val1;
    }

  nsp_textview_gtk_main();

  count=1;
  g_print ("char returned '%c'\n",view->nsp_expr[0]);
  return view->nsp_expr[0];
}

/**
 * nsp_eval_pasted_from_clipboard:
 * @nsp_expr: a string to be evaluated
 * @view: the view object.
 *
 * used for evaluation of sequence obtained
 * by drag-drop or copy-paste. If the sequence
 * is a string without return we paste it into the textview
 * else we evaluate the sequence.
 *
 **/

static void nsp_eval_pasted_from_clipboard(const gchar *nsp_expr,View *view, int position, GtkTextIter iter)
{
  GtkTextIter start, end;
  int  i;
  NspSMatrix *S = nsp_smatrix_split_string(nsp_expr,"\n",1);
  if ( S->mn == 1 && strlen(nsp_expr) >=1 && nsp_expr[strlen(nsp_expr)-1] != '\n')
    {
      if (gtk_text_iter_can_insert (&iter,gtk_text_view_get_editable(GTK_TEXT_VIEW(view->text_view))))
	{
	  gtk_text_buffer_insert (view->buffer->buffer, &iter, nsp_expr,-1);
	  /* set the cursor at the end of insertion :
	   * not done since it also has the effect that the selection is unselected
	   */
	  /* gtk_text_buffer_place_cursor (view->buffer->buffer,&iter); */
	}
      else
	{
	  /* insert at the end */
	  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
	  gtk_text_buffer_insert (view->buffer->buffer, &end, nsp_expr,-1);
	  /* set the cursor at the end of insertion :
	   * not done since it also has the effect that the selection is unselected
	   */
	}
      return;
    }
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  gtk_text_buffer_insert (view->buffer->buffer, &end, "\n",-1);
  for ( i = 0 ; i < S->mn ; i++ )
    {
      nsptv_append_history(S->S[i], view->view_history, TRUE);
    }
  /* rep =*/  nsp_parse_eval_from_smat(S,TRUE,TRUE,FALSE,FALSE);
  nsp_smatrix_destroy(S);
  if ( get_is_reading() == TRUE )
    {
      /* force a key_press_return, to scroll to end
       * and recover a prompt
       */
      nsptv_key_press_return(view,FALSE);
    }
}

/**
 * nsp_eval_str_in_textview:
 * @nsp_expr: a string to be evaluated
 *
 * used when an execute selection is performed
 * from an edit buffer.
 *
 **/

void nsp_eval_str_in_textview(const gchar *nsp_expr, int execute_silently)
{
  int key_press= FALSE;
  GtkTextIter start, end;
  int rep,  i;
  NspSMatrix *S;
  View *view= nsptv_get_view("nsp_eval_str_in_textview");
  if ( view == NULL) return;
  S = nsp_smatrix_split_string(nsp_expr,"\n",1);
  if ( execute_silently == FALSE )
    {
      gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
      gtk_text_buffer_insert (view->buffer->buffer, &end, "\n",-1);
    }
  for ( i = 0 ; i < S->mn ; i++ )
    {
      nsptv_append_history(S->S[i], view->view_history, TRUE);
    }
  if ( execute_silently == TRUE )
    {
      rep = nsp_parse_eval_from_smat(S,FALSE,FALSE,FALSE,TRUE);
      if ( rep < 0 )
	{
	  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
	  gtk_text_buffer_insert (view->buffer->buffer, &end, "\n",-1);
	  nsp_error_message_show();
	  key_press=TRUE;
	}
    }
  else
    {
      rep = nsp_parse_eval_from_smat(S,TRUE,TRUE,FALSE,FALSE);
    }

  nsp_smatrix_destroy(S);
  if ( get_is_reading() == TRUE )
    {
      /* force a key_press_return, to scroll to end
       * and recover a promp.
       */
      if ( execute_silently == FALSE || key_press==TRUE)
	nsptv_key_press_return(view,FALSE);
    }
}

void nsp_eval_str_in_terminal(const gchar *str, int execute_silently)
{
  if ( nsp_get_in_text_view() == TRUE )
    {
      nsp_eval_str_in_textview(str,execute_silently);
    }
  else
    {
      NspSMatrix *S = nsp_smatrix_split_string(str,"\n",1);
      nsp_readline_clear_line();
      Sciprintf("\n");
      if ( execute_silently == TRUE )
	nsp_parse_eval_from_smat(S,FALSE,FALSE,FALSE,FALSE);
      else
	nsp_parse_eval_from_smat(S,TRUE,TRUE,FALSE,FALSE);
      nsp_smatrix_destroy(S);
      /* restore a prompt */
      Sciprintf(nsp_prompt());
    }
}

/* drop of files (file manager, desktop) in the console */

#define NSPTV_TARGET_INFO_URI 1

/* nsp command for a dropped file: depends on the file extension,
 * the quotes in the name are doubled (nsp string syntax).
 */

static gchar *nsptv_file_command(const char *fname)
{
  const char *ext = nsp_get_extension(fname);
  const char *fmt = "'%s'";
  gchar **parts, *q, *cmd;
  if ( ext != NULL )
    {
      if ( strcmp(ext,".cos")== 0 || strcmp(ext,".cosf")== 0 )
	fmt = "scicos('%s');";
      else if (strcmp(ext,".sce")== 0 || strcmp(ext,".sci")== 0 || strcmp(ext,".m")== 0)
	fmt = "exec('%s');";
      else if (strcmp(ext,".bin")== 0)
	fmt = "load('%s');";
    }
  parts = g_strsplit(fname,"'",-1);
  q = g_strjoinv("''",parts);
  g_strfreev(parts);
  parts = g_strsplit(q,"\"",-1);
  g_free(q);
  q = g_strjoinv("\"\"",parts);
  g_strfreev(parts);
  cmd = g_strdup_printf(fmt,q);
  g_free(q);
  return cmd;
}

/* returns a filename (to be freed) if str is a file uri or
 * an absolute path of an existing file, NULL otherwise.
 */

static gchar *nsptv_dropped_filename(const char *str)
{
  if ( g_str_has_prefix(str,"file:") )
    return g_filename_from_uri(str,NULL,NULL);
  if ( g_path_is_absolute(str) && g_file_test(str,G_FILE_TEST_EXISTS) )
    return g_strdup(str);
  return NULL;
}

/* insert text at the end of the edited line, then evaluate it
 * if nsp is waiting for a command.
 */

static void nsptv_insert_dropped(View *view, const gchar *text)
{
  GtkTextIter start, pos;
  if ( text == NULL || text[0] == '\0' ) return;
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &pos);
  gtk_text_buffer_insert (view->buffer->buffer, &pos, text,-1);
  if ( get_is_reading() == TRUE )
    {
      /* force a key_press_return, to scroll to end
       * and recover a prompt
       */
      nsptv_key_press_return(view,FALSE);
    }
}

/* a list of uris (text/uri-list) or a text: when each line of the text
 * is a file (uri or absolute path) the files are converted to commands,
 * else the text is inserted as is (drag of code e.g from help).
 */

static void nsptv_drop_lines(View *view, gchar **lines, int is_uri_list, const gchar *text)
{
  GString *cmds = g_string_new(NULL);
  int i, nfiles = 0, others = 0;
  for ( i = 0 ; lines[i] != NULL ; i++)
    {
      gchar *line = g_strstrip(lines[i]), *fname;
      if ( line[0] == '\0' || line[0] == '#' ) continue;
      fname = nsptv_dropped_filename(line);
      if ( fname == NULL ) { others++; continue;}
      {
	gchar *cmd = nsptv_file_command(fname);
	if ( nfiles > 0 ) g_string_append_c(cmds,' ');
	g_string_append(cmds,cmd);
	g_free(cmd);
      }
      g_free(fname);
      nfiles++;
    }
  if ( nfiles > 0 && ( others == 0 || is_uri_list ) )
    nsptv_insert_dropped(view,cmds->str);
  else if ( text != NULL )
    nsptv_insert_dropped(view,text);
  g_string_free(cmds,TRUE);
}

/**
 * readline_textview_internal:
 * @prompt: a string giving the prompt to be used
 *
 * this is the function used to read lines when interaction
 * is performed in a textview.
 *
 * Returns: the next acquired character
 **/

static char *readline_textview_internal(const char *prompt)
{
  View *view;
  static int use_prompt=1;
  if ( nsp_check_events_activated()== FALSE) return readline(prompt);
  view= nsptv_get_view("readline_textview_internal");

  if ( use_prompt == 1)
    {
      nsp_insert_prompt(view,prompt);
    }

  nsp_textview_gtk_main();

  if ( checkqueue_nsp_command() == TRUE)
    {
      char buf[256];
      dequeue_nsp_command(buf,255);
      use_prompt=1;
      /* fprintf(stderr,"Something in queue %s\n",buf); */
      /* we should check here if echo is done or not
       * depending on which command is echoed
       * it's not a good idea to echo event_handlers
       * but event handlers do not use the nsp_command
       * queue any more.
       */
      if ( buf[0] != '\0' && buf[0] != '\n' )
        nsptv_append_history(buf,  view->view_history, TRUE);
      Sciprintf("%s\n",buf);
      return g_strdup(buf);
    }
  else
    {
      gchar *str = g_strdup(view->nsp_expr);
      use_prompt=1;
      view->nsp_expr = NULL;
      return str;
    }
  return NULL;
}


/* when we copy a zone : we change the zone to set it
 * editable. The whole buffer is set to non editable
 * after a <Return>.
 * ZZZZ: est-ce que cela risque pas de finir par etre tres lent
 * quand la taille va croitre ?
 */

static void copy_clipboard_callback(GtkTextView *text_view, gpointer  user_data)
{
  View *view= user_data;
#if GTK_CHECK_VERSION(4,0,0)
  GdkClipboard *clipboard = gtk_widget_get_clipboard (GTK_WIDGET(text_view));
#else
  GtkClipboard *clipboard = gtk_widget_get_clipboard (GTK_WIDGET(text_view),GDK_SELECTION_CLIPBOARD);
#endif
  gtk_text_buffer_copy_clipboard(view->buffer->buffer,clipboard);
}

/* Note that even if paste_clipboard_callback is called after
 * the default one we do not get the pasted date because
 * gtk_text_buffer_paste_clipboard is asynchronous.
 * The pasted text is evaluated.
 */

static void nsptv_paste_text(View *view, const gchar *str)
{
  GtkTextIter iter;
  GtkTextMark *mark;
  if ( str == NULL ) return;
  mark =  gtk_text_buffer_get_insert (view->buffer->buffer);
  gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter, mark);
  nsp_eval_pasted_from_clipboard(str,view,0,iter);
}

#if GTK_CHECK_VERSION(4,0,0)
static void nsptv_clipboard_text_ready(GObject *source, GAsyncResult *res, gpointer data)
{
  gchar *str = gdk_clipboard_read_text_finish (GDK_CLIPBOARD (source), res, NULL);
  nsptv_paste_text((View *) data, str);
  g_free(str);
}
#endif

static void paste_clipboard_callback(GtkTextView *text_view, gpointer  user_data)
{
  View *view= user_data;
#if GTK_CHECK_VERSION(4,0,0)
  g_signal_stop_emission_by_name (text_view, "paste-clipboard");
  gdk_clipboard_read_text_async (gtk_widget_get_clipboard (GTK_WIDGET (text_view)),
				 NULL, nsptv_clipboard_text_ready, view);
#else
  GtkClipboard *clipboard = gtk_widget_get_clipboard (GTK_WIDGET (text_view),
						      GDK_SELECTION_CLIPBOARD);
  gchar *str = gtk_clipboard_wait_for_text(clipboard);
  g_signal_stop_emission_by_name (text_view, "paste_clipboard");
  nsptv_paste_text(view, str);
  g_free(str);
#endif
}

#if GTK_CHECK_VERSION(4,0,0)

/* gtk4: drop of files (file list) or of text anywhere in the console,
 * even in non editable zones, the result is inserted at the end.
 */

static gboolean nsptv_drop(GtkDropTarget *target, const GValue *value, double x, double y,
			   gpointer data)
{
  View *view= (View *) data;
  if ( G_VALUE_HOLDS (value, GDK_TYPE_FILE_LIST) )
    {
      GSList *l, *files = gdk_file_list_get_files (g_value_get_boxed (value));
      int i = 0, n = g_slist_length (files);
      gchar **uris = g_new0 (gchar *, n+1);
      for ( l = files ; l != NULL ; l = l->next ) uris[i++] = g_file_get_uri (G_FILE (l->data));
      g_slist_free (files);
      nsptv_drop_lines(view,uris,TRUE,NULL);
      g_strfreev(uris);
      return TRUE;
    }
  else if ( G_VALUE_HOLDS (value, G_TYPE_STRING) )
    {
      /* text from help or from a file manager which gives paths as text */
      gchar *str = g_strdup (g_value_get_string (value));
      gchar **lines;
      if ( str == NULL ) return FALSE;
      lines = g_strsplit_set(str,"\r\n",-1);
      g_strchomp(str);
      nsptv_drop_lines(view,lines,FALSE,str);
      g_strfreev(lines);
      g_free (str);
      return TRUE;
    }
  return FALSE;
}

static void nsptv_set_drop_target(View *view)
{
  GType types[] = { GDK_TYPE_FILE_LIST, G_TYPE_STRING };
  GtkDropTarget *target = gtk_drop_target_new (G_TYPE_INVALID, GDK_ACTION_COPY | GDK_ACTION_MOVE);
  gtk_drop_target_set_gtypes (target, types, G_N_ELEMENTS (types));
  /* before the drop target of the text view */
  gtk_event_controller_set_propagation_phase (GTK_EVENT_CONTROLLER (target), GTK_PHASE_CAPTURE);
  g_signal_connect (target, "drop", G_CALLBACK (nsptv_drop), view);
  gtk_widget_add_controller (view->text_view, GTK_EVENT_CONTROLLER (target));
}

#else

/* accept lists of files (text/uri-list) before the text targets of
 * the text view: the first matching target of the list is used.
 */

static void nsptv_set_drop_targets(GtkWidget *widget)
{
  GtkTargetList *old = gtk_drag_dest_get_target_list (widget);
  GtkTargetList *uris = gtk_target_list_new (NULL, 0), *list;
  GtkTargetEntry *table = NULL, *utable;
  gint n = 0, nu;
  gtk_target_list_add_uri_targets (uris, NSPTV_TARGET_INFO_URI);
  utable = gtk_target_table_new_from_list (uris, &nu);
  if ( old != NULL ) table = gtk_target_table_new_from_list (old, &n);
  list = gtk_target_list_new (table, n);
  /* add_table prepends */
  gtk_target_list_add_table (list, utable, nu);
  gtk_drag_dest_set_target_list (widget, list);
  if ( table != NULL ) gtk_target_table_free (table, n);
  gtk_target_table_free (utable, nu);
  gtk_target_list_unref (uris);
  gtk_target_list_unref (list);
}

/* change drag and drop behaviour because we want to
 * be able to drop anywhere in the terminal window
 * even in non editable zones. Because the evaluation
 * of pasted data will be then added at the end.
 */

static void
gtk_text_view_drag_end (GtkWidget        *widget,
                        GdkDragContext   *context,
			gpointer data)
{
  GtkTextIter start,end;
  View *view= (View *) data;
  GtkTextBuffer *buffer = view->buffer->buffer;
  /*
   * reset the non editable zone
   */
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  gtk_text_buffer_get_iter_at_mark (buffer, &end, view->buffer->mark);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);
}

static gboolean
gtk_text_view_drag_motion (GtkWidget        *widget,
                           GdkDragContext   *context,
                           gint              x,
                           gint              y,
                           guint             time,
			   gpointer data)
{
  View *view= (View *) data;
  GtkTextBuffer *buffer = view->buffer->buffer;
  GtkTextIter start, end;
  /* during the drag_motion we set all position to editable
   * to enable a drop anywhere
   */
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  gtk_text_buffer_get_iter_at_mark (buffer, &end, view->buffer->mark);
  gtk_text_buffer_remove_tag(buffer,   view->buffer->not_editable_tag,   &start, &end);
  /* TRUE return means don't propagate the drag motion to parent
   * widgets that may also be drop sites.
   */
  return FALSE;
}


static void
gtk_text_view_drag_data_received (GtkWidget        *widget,
                                  GdkDragContext   *context,
                                  gint              x,
                                  gint              y,
                                  GtkSelectionData *selection_data,
                                  guint             info,
                                  guint             time,
				  gpointer data)
{
  gboolean success = TRUE;
  GtkTextIter drop_point,start,end;
  View *view= (View *) data;
  GtkTextBuffer *buffer = view->buffer->buffer;
  /*
  GtkTextViewPrivate *priv =  text_view->priv;
  */
  g_signal_stop_emission_by_name (widget, "drag_data_received");
  /*
   * reset the non editable zone
   */
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  gtk_text_buffer_get_iter_at_mark (buffer, &end, view->buffer->mark);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);

  /* deals with the drop */

  gtk_text_buffer_begin_user_action (buffer);
  gtk_text_buffer_get_iter_at_mark (buffer,
                                    &drop_point,
				    gtk_text_buffer_get_insert (view->buffer->buffer));
  
  switch (info) {
  case GTK_TEXT_BUFFER_TARGET_INFO_BUFFER_CONTENTS:
    {
      GtkTextBuffer *src_buffer = NULL;
      GtkTextIter start, end;
      /* gboolean copy_tags = TRUE; */
      
      if (gtk_selection_data_get_length(selection_data) != sizeof (src_buffer))
        return;

      memcpy (&src_buffer, gtk_selection_data_get_data(selection_data), sizeof (src_buffer));

      if (src_buffer == NULL)
        return;

      g_return_if_fail (GTK_IS_TEXT_BUFFER (src_buffer));

      if (gtk_text_buffer_get_tag_table (src_buffer) !=
          gtk_text_buffer_get_tag_table (buffer))
        {
          /*  try to find a suitable rich text target instead  */
          GdkAtom *atoms;
          gint     n_atoms;
          GList   *list;
          GdkAtom  target = GDK_NONE;
	  /*           copy_tags = FALSE; */

          atoms = gtk_text_buffer_get_deserialize_formats (buffer, &n_atoms);

          for (list =gdk_drag_context_list_targets (context); list; list = g_list_next (list))
            {
              gint i;

              for (i = 0; i < n_atoms; i++)
                if (GUINT_TO_POINTER (atoms[i]) == list->data)
                  {
                    target = atoms[i];
                    break;
                  }
            }

          g_free (atoms);

          if (target != GDK_NONE)
            {
              gtk_drag_get_data (widget, context, target, time);
	      gtk_text_buffer_end_user_action (buffer);
              return;
            }
        }

      if (gtk_text_buffer_get_selection_bounds (src_buffer, &start, &end))
        {
	  GtkTextIter iter;
	  gchar *str;
	  str = gtk_text_iter_get_visible_text (&start, &end);
	  gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &iter,
					    gtk_text_buffer_get_insert (view->buffer->buffer));
	  nsp_eval_pasted_from_clipboard(str,view,1,iter);
	  g_free (str);
        }
    }
    break;
  case GTK_TEXT_BUFFER_TARGET_INFO_RICH_TEXT:
    /*
      gboolean retval;
      GError *error = NULL;
      retval = gtk_text_buffer_deserialize (buffer, buffer,
      selection_data->target,
      &drop_point,
      (guint8 *) selection_data->data,
      selection_data->length,
      &error);
      if (!retval)
      {
      g_warning ("error pasting: %s\n", error->message);
      g_clear_error (&error);
      }
    */
    break;
 case NSPTV_TARGET_INFO_URI:
   {
     gchar **uris = gtk_selection_data_get_uris (selection_data);
     if ( uris != NULL )
       {
	 nsptv_drop_lines(view,uris,TRUE,NULL);
	 g_strfreev(uris);
       }
     break;
   }
 case GTK_TEXT_BUFFER_TARGET_INFO_TEXT:
   {
     /* text from help or from a file manager which gives paths as text */
     gchar *str = (gchar *) gtk_selection_data_get_text (selection_data);
     if ( str != NULL )
       {
	 gchar **lines = g_strsplit_set(str,"\r\n",-1);
	 g_strchomp(str);
	 nsptv_drop_lines(view,lines,FALSE,str);
	 g_strfreev(lines);
	 g_free (str);
       }
     break;
   }
  }
  gtk_drag_finish (context, success,
		   success && gdk_drag_context_get_actions (context) == GDK_ACTION_MOVE,
		   time);
  gtk_text_buffer_end_user_action (buffer);
}

#endif

/**
 * configure_event:
 * @widget:
 * @event:
 * @data:
 *
 *
 *
 * Returns:
 **/

static int tv_rows = 24;
static int tv_cols  = 80;

/* number of rows and columns of a w x h area of the console */

static void nsptv_screen_size(View *view, int w, int h)
{
  PangoLayout *layout;
  int width,height;
  layout = gtk_widget_create_pango_layout (view->text_view,"abcdefgh");
  pango_layout_get_pixel_size (layout, &width, &height);
  g_object_unref(layout);
  if ( width <= 0 || height <= 0 || w <= 0 || h <= 0 ) return;
  tv_cols = 8* w/width;
  tv_rows = h/height;
}

#if GTK_CHECK_VERSION(4,0,0)

/* gtk4: no configure event, the size of the text view is used when needed */

static View *nsptv_screen_view = NULL;

void  nsp_text_view_screen_size(int *rows,int *cols)
{
  View *view = nsptv_screen_view;
  if ( view != NULL && view->text_view != NULL )
    nsptv_screen_size(view, gtk_widget_get_width (view->text_view),
		      gtk_widget_get_height (view->text_view));
  *rows = tv_rows;
  *cols = tv_cols;
}

#else

static gint nsptv_configure_callback(GtkWidget *widget, GdkEventConfigure *event, gpointer xdata)
{
  View *view= xdata;
  if ( view->text_view == NULL ) return FALSE;
  /*
  gtk_text_view_get_visible_rect( GTK_TEXT_VIEW(view->text_view),
				  &rect);
  gtk_text_view_buffer_to_window_coords(GTK_TEXT_VIEW(view->text_view),
					GTK_TEXT_WINDOW_WIDGET,
					rect.width, rect.height,
					&width, &height);
  Sciprintf("windows %d %d\n", width,height);
  */
  nsptv_screen_size(view, event->width, event->height);
  return FALSE;
}

void  nsp_text_view_screen_size(int *rows,int *cols)
{
  *rows = tv_rows;
  *cols = tv_cols;
}

#endif

static View *nsptv_create_view (Buffer *buffer)
{
  int i;
  View *view;
  GtkWidget *sw;
  GtkWidget *vbox;
  GtkWidget *menu;

  view = g_new0 (View, 1);

  view->view_history= malloc (sizeof(view_history));
  if ( view->view_history != NULL)
    {
      HISTORY_STATE *state = history_get_history_state();
      view_history *data =  view->view_history;
      data->history_cur =  data->history_tail =data->history = NULL;
      data->history_size = 0;
      for ( i = 0 ; i < state->length ; i++)
	{
	  nsptv_append_history(state->entries[i]->line,data, FALSE);
	}
    }

  view->buffer = buffer;
  nsptv_buffer_ref (buffer);

  view->window = nsp_window_new ();
  gtk_window_set_title(GTK_WINDOW(view->window),"Nsp");
    
  g_object_set_data (G_OBJECT (view->window), "view", view);

#if GTK_CHECK_VERSION(4,0,0)
  g_signal_connect (view->window, "close-request",
		    G_CALLBACK (nsptv_delete_callback), NULL);
  nsptv_screen_view = view;
#else
  g_signal_connect (view->window, "delete_event",
		    G_CALLBACK (nsptv_delete_callback), NULL);

  g_signal_connect( view->window, "configure_event",
		    G_CALLBACK(nsptv_configure_callback), view);
#endif

  /*
  view->accel_group = gtk_accel_group_new ();
  gtk_window_add_accel_group (GTK_WINDOW (view->window), view->accel_group);
   XXXX accel group to share with menu
  */

      vbox =gtk_box_new (GTK_ORIENTATION_VERTICAL, 0);

  nsp_container_add (view->window, vbox);
  menu = create_main_menu(view->window);
  nsp_box_pack_start(GTK_BOX(vbox),menu,FALSE,FALSE,0);

  sw = nsp_scrolled_window_new ();
  gtk_scrolled_window_set_policy (GTK_SCROLLED_WINDOW (sw),
				  GTK_POLICY_AUTOMATIC,
				  GTK_POLICY_AUTOMATIC);

  view->text_view = gtk_text_view_new_with_buffer (buffer->buffer);
  gtk_text_view_set_wrap_mode (GTK_TEXT_VIEW (view->text_view),
                               GTK_WRAP_CHAR); /* GTK_WRAP_WORD */

  gtk_text_view_set_monospace (GTK_TEXT_VIEW (view->text_view), TRUE);
  nsptv_font_init(view);
  nsp_container_set_border_width (view->text_view, 5);

#if GTK_CHECK_VERSION(4,0,0)
  {
    /* keys before the text view (capture phase), middle button paste */
    GtkEventController *key = gtk_event_controller_key_new ();
    GtkGesture *middle = gtk_gesture_click_new ();
    gtk_event_controller_set_propagation_phase (key, GTK_PHASE_CAPTURE);
    g_signal_connect (key, "key-pressed", G_CALLBACK (nsptv_key_pressed_callback), view);
    gtk_widget_add_controller (view->text_view, key);
    gtk_gesture_single_set_button (GTK_GESTURE_SINGLE (middle), 2);
    gtk_event_controller_set_propagation_phase (GTK_EVENT_CONTROLLER (middle), GTK_PHASE_CAPTURE);
    g_signal_connect (middle, "pressed", G_CALLBACK (nsptv_middle_pressed), view);
    gtk_widget_add_controller (view->text_view, GTK_EVENT_CONTROLLER (middle));
  }
  nsptv_set_drop_target(view);
#else
  g_signal_connect (view->text_view,
                    "key_press_event",
                    G_CALLBACK (nsptv_key_press_callback),
                    view);

  g_signal_connect(view->text_view,
		   "button_press_event",
		   G_CALLBACK (nsptv_button_press_callback),
		   view);

  g_signal_connect(view->text_view,"drag_data_received",G_CALLBACK (gtk_text_view_drag_data_received),view);
  nsptv_set_drop_targets(view->text_view);
  /* the text view resets its targets when the buffer ones change */
  g_signal_connect_swapped(view->buffer->buffer,"notify::paste-target-list",
			   G_CALLBACK (nsptv_set_drop_targets),view->text_view);

  g_signal_connect(view->text_view,"drag_end",G_CALLBACK (gtk_text_view_drag_end),view);
  g_signal_connect(view->text_view,"drag_motion",G_CALLBACK (gtk_text_view_drag_motion),view);
#endif

  g_signal_connect (view->text_view,
                    "copy_clipboard",
                    G_CALLBACK (copy_clipboard_callback),
                    view);

  g_signal_connect (view->text_view,
			  "paste_clipboard",
			  G_CALLBACK (paste_clipboard_callback),
			  view);


  g_signal_connect (view->buffer->buffer,
		    "mark_set",
		    G_CALLBACK (nsptv_cursor_set_callback),
		    view->text_view);

  nsp_box_pack_start (GTK_BOX (vbox), sw, TRUE, TRUE, 0);
  nsp_container_add (sw, view->text_view);

  gtk_widget_set_size_request (GTK_WIDGET (view->window),600,400);
  /*   gtk_window_set_default_size (GTK_WINDOW (view->window), 600, 400); */

  gtk_widget_grab_focus (view->text_view);

  nsp_widget_show_all (view->window);

  nsptv_insert_logo (view);

  /* used to store string to pass to nsp interpreter*/
  view->nsp_expr=NULL;
  /* initialize the queues */
  view->read_queue= NULL;
  view->write_queue= NULL;
  

  return view;
}

/* print to the textview
 *
 */

static int  nsp_print_to_textview(const char *fmt, va_list ap)
{
  View *view= nsptv_get_view("nsp_print_to_textview");
  return nsp_print_to_textview_internal(view,fmt,ap);
}

static int  nsp_print_to_textview_internal(View *view,const char *fmt, va_list ap)
{
  gchar *str = g_strdup_vprintf(fmt,ap);
  int n = strlen(str);
  /* output written on stdout/stderr (C code, shell commands) before */
  nsptv_stdout_drain(view);
  nsptv_insert_text(view,str);
  g_free(str);
  return n;
}

/* insert text at the end of the textview, color escape codes
 * "\033[3%dm" ... "\033[0m" are converted to tags.
 */

static void nsptv_insert_text(View *view,const char *text)
{
  const int ncolor=5;
  static int xtag = FALSE;
  static GtkTextTag *color_tags[5], *tag = NULL;
  GtkTextIter start, end;
  gchar *valid = g_utf8_make_valid(text,-1);
  char *lbuf = valid ;
  if ( xtag == FALSE )
    {
      int i;/* {8,{9,{7,{6,{7,{2,8}}}}}} */
      const char *cnames[]={"blue","green","red","purple","lightblue"};
      for ( i = 0 ; i < ncolor ; i++)
	color_tags[i] = gtk_text_buffer_create_tag (view->buffer->buffer, NULL,
						    "foreground", cnames[i] , NULL);
      xtag = TRUE;
    }
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  while (1)
    {
      if ( *lbuf == '\0') break;
      if ( *lbuf == '\033')
	{
	  /* ignore colors code : "\033[%dm(%d,%d)\033[0m",col,i+1,j+1); */
	  if ( lbuf[1] == '\0' || lbuf[2] == '\0' || lbuf[3] == '\0'
	       || ( lbuf[3] != 'm' && lbuf[4] == '\0')) break;
	  lbuf = lbuf + 3;
	  if (*lbuf != 'm')
	    {
	      char color = *lbuf;
	      switch (color)
		{
		case '4': tag = color_tags[0];break;
		case '2': tag = color_tags[1];break;
		case '1': tag = color_tags[2];break;
		case '5': tag = color_tags[3];break;
		case '6': tag = color_tags[4];break;
		}
	      lbuf++;
	    }
	  else
	    {
	      tag = NULL;
	    }
	  lbuf++;
	}
      else
	{
	  char *loc = lbuf;
	  int count = 0;
	  while ( *loc != '\0' && *loc != '\033') loc++;
	  count = loc -lbuf ;
	  if ( tag != NULL)
	    gtk_text_buffer_insert_with_tags(view->buffer->buffer, &end,lbuf,count,tag,NULL);
	  else
	    gtk_text_buffer_insert (view->buffer->buffer, &end,lbuf,count);
	  lbuf += count;
	}
    }
  g_free(valid);

  if ( view->buffer->mark == NULL)
    view->buffer->mark = gtk_text_buffer_create_mark (view->buffer->buffer, NULL, &end, TRUE);
  else
    gtk_text_buffer_move_mark (view->buffer->buffer, view->buffer->mark, &end);
  gtk_text_buffer_get_bounds (view->buffer->buffer, &start, &end);
  gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
				view->buffer->mark,
				0, TRUE, 0.0, 1.0);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);
}

/* should be used in the threaded version
 *
 */


/* It is safe to call this function from
 * non gtk thread.
 */


/*
 * Output written directly on stdout/stderr (printf in C or Fortran
 * code, solvers, shell commands started by system(), gtk warnings)
 * is redirected to the textview: file descriptors 1 and 2 are
 * redirected to a pipe which is emptied by a reader thread in a
 * buffer (the thread never uses gtk, and writers are never blocked
 * by a full pipe while the main thread is busy). The buffer is
 * inserted in the textview by the main thread before each nsp output
 * and before each prompt (to keep the order) and by an idle function
 * for output produced while nsp is waiting.
 * Set the environment variable NSP_NO_STDOUT_REDIRECT to disable it.
 */

#ifndef _WIN32

static int nsptv_out_fd = -1;          /* read end of the pipe */
static GString *nsptv_out_buf = NULL;  /* data read and not yet inserted */
static GMutex nsptv_out_lock;
static gint nsptv_out_idle = 0;        /* TRUE when an idle is scheduled */

/* read what is available in the pipe (non blocking), lock held */

static void nsptv_stdout_read_locked(void)
{
  char buf[4096];
  ssize_t n;
  while ((n = read(nsptv_out_fd,buf,sizeof(buf))) > 0)
    g_string_append_len(nsptv_out_buf,buf,n);
}

static gboolean nsptv_stdout_idle(gpointer data)
{
  View *view = nsptv_get_view("nsptv_stdout_idle");
  g_atomic_int_set(&nsptv_out_idle,0);
  if ( view != NULL) nsptv_stdout_drain(view);
  return FALSE;
}

static gpointer nsptv_stdout_reader(gpointer data)
{
  struct pollfd pfd = { nsptv_out_fd, POLLIN, 0};
  while (1)
    {
      if ( poll(&pfd,1,-1) < 0 )
	{
	  if ( errno == EINTR ) continue;
	  break;
	}
      if ( !(pfd.revents & POLLIN) ) break; /* POLLHUP, POLLERR */
      g_mutex_lock(&nsptv_out_lock);
      nsptv_stdout_read_locked();
      g_mutex_unlock(&nsptv_out_lock);
      if ( g_atomic_int_compare_and_exchange(&nsptv_out_idle,0,1) )
	g_idle_add(nsptv_stdout_idle,NULL);
    }
  return NULL;
}

static void nsptv_stdout_redirect(void)
{
  int fds[2];
  if ( nsptv_out_fd >= 0 || g_getenv("NSP_NO_STDOUT_REDIRECT") != NULL) return;
  fflush(stdout);
  fflush(stderr);
  if ( pipe(fds) != 0 ) return;
  if ( dup2(fds[1],1) < 0 || dup2(fds[1],2) < 0 )
    {
      close(fds[0]);
      close(fds[1]);
      return;
    }
  close(fds[1]);
  /* the read end is not inherited by commands started by nsp */
  fcntl(fds[0],F_SETFD,FD_CLOEXEC);
  fcntl(fds[0],F_SETFL,O_NONBLOCK);
  /* stdout is no more a terminal: keep it line buffered */
  setvbuf(stdout,NULL,_IOLBF,0);
  nsptv_out_buf = g_string_new(NULL);
  nsptv_out_fd = fds[0];
  g_thread_unref(g_thread_new("nsp-stdout",nsptv_stdout_reader,NULL));
}

/* remove ANSI escape sequences (ESC [ parameters final-byte) */

static void nsptv_strip_ansi(gchar *str)
{
  gchar *r = str, *w = str;
  while ( *r != '\0' )
    {
      if ( r[0] == '\033' && r[1] == '[' )
	{
	  r += 2;
	  while ( *r != '\0' && !( *r >= 0x40 && *r <= 0x7e)) r++;
	  if ( *r != '\0') r++;
	}
      else
	*w++ = *r++;
    }
  *w = '\0';
}

/* insert in the textview what was written on stdout/stderr
 * (main thread).
 */

static void nsptv_stdout_drain(View *view)
{
  const gchar *end;
  gchar *text;
  gsize len;
  if ( nsptv_out_fd < 0 ) return;
  fflush(stdout);
  fflush(stderr);
  g_mutex_lock(&nsptv_out_lock);
  nsptv_stdout_read_locked();
  /* keep an incomplete utf8 sequence at the end for the next call */
  len = nsptv_out_buf->len;
  if ( ! g_utf8_validate(nsptv_out_buf->str,len,&end)
       && len - (end - nsptv_out_buf->str) < 4
       && g_utf8_get_char_validated(end,len - (end - nsptv_out_buf->str)) == (gunichar) -2 )
    len = end - nsptv_out_buf->str;
  if ( len == 0 )
    {
      g_mutex_unlock(&nsptv_out_lock);
      return;
    }
  text = g_strndup(nsptv_out_buf->str,len);
  g_string_erase(nsptv_out_buf,0,len);
  g_mutex_unlock(&nsptv_out_lock);
  nsptv_strip_ansi(text);
  if ( text[0] != '\0') nsptv_insert_text(view,text);
  g_free(text);
}

#else

static void nsptv_stdout_redirect(void) {}
static void nsptv_stdout_drain(View *view) {}

#endif

/*
 * Font of the textview console.
 * - family: given by the environment variable NSP_CONSOLE_FONT
 *   (a pango font description, e.g. "Monospace 12", set by
 *   bin/nsp -font), default "Monospace";
 * - size: the size saved in the user configuration file
 *   (g_get_user_config_dir()/nsp/console.ini, group console,
 *   key font-size) when it exists, else the size of NSP_CONSOLE_FONT,
 *   else the size of the gtk interface font.
 * Ctrl+plus/Ctrl+minus (or the View menu) change the size (which is
 * saved) and Ctrl+0 (Ctrl+agrave on azerty keyboards) goes back to the
 * default size (the saved size is removed).
 */

/**
 * nsp_terminal_theme_colors:
 * @fg: a #GdkRGBA
 * @bg: a #GdkRGBA
 *
 * gets the colors given by the gtk theme to gnome-terminal screens
 * (css selector "terminal-window .terminal-screen"), which is what
 * gnome-terminal uses when its profile uses the theme colors (e.g.
 * Yaru gives a #300A24 aubergine background and a white foreground).
 * Used by the textview console and by the editor (zterm has its own
 * copy in vteapp-gtk3-vte-2.91.c).
 *
 * Returns: %TRUE when the theme provides such colors.
 **/

#if GTK_CHECK_VERSION(4,0,0)
/* gtk4 has no widget paths and no way to read a background color from
 * the style, and gtk4 themes (e.g. Yaru) do not style terminal-window:
 * the rule is read in the gtk3 css of the theme with the same name
 * (gtk-3.0/gtk.css or gtk-dark.css, @import of files or of resources
 * of the theme gtk.gresource are followed).
 */

static gchar *nsptv_theme_css_read(const gchar *dir, GResource *res, const gchar *url, int depth);

/* appends the contents of @css to @str, imported files being expanded */

static void nsptv_theme_css_expand(GString *str, const gchar *dir, GResource *res,
				   const gchar *css, int depth)
{
  const gchar *p = css, *imp;
  while ( (imp = strstr(p,"@import")) != NULL )
    {
      const gchar *start = strchr(imp,'"'), *end = NULL, *semi = strchr(imp,';');
      g_string_append_len(str,p,imp - p);
      if ( start != NULL ) end = strchr(start+1,'"');
      if ( end != NULL && semi != NULL && end < semi && depth < 4 )
	{
	  gchar *url = g_strndup(start+1,end - start - 1);
	  gchar *sub = nsptv_theme_css_read(dir,res,url,depth+1);
	  if ( sub != NULL ) g_string_append(str,sub);
	  g_free(sub);
	  g_free(url);
	}
      if ( semi == NULL ) return;
      p = semi + 1;
    }
  g_string_append(str,p);
}

static gchar *nsptv_theme_css_read(const gchar *dir, GResource *res, const gchar *url, int depth)
{
  gchar *contents = NULL;
  GString *str;
  if ( g_str_has_prefix(url,"resource://") )
    {
      GBytes *bytes;
      if ( res == NULL ) return NULL;
      bytes = g_resource_lookup_data(res,url + strlen("resource://"),0,NULL);
      if ( bytes == NULL ) return NULL;
      contents = g_strndup(g_bytes_get_data(bytes,NULL),g_bytes_get_size(bytes));
      g_bytes_unref(bytes);
    }
  else
    {
      gchar *file = g_path_is_absolute(url) ? g_strdup(url) : g_build_filename(dir,url,NULL);
      g_file_get_contents(file,&contents,NULL,NULL);
      g_free(file);
    }
  if ( contents == NULL ) return NULL;
  str = g_string_new(NULL);
  nsptv_theme_css_expand(str,dir,res,contents,depth);
  g_free(contents);
  return g_string_free(str,FALSE);
}

/* gtk3 css of theme @name (NULL when not found) */

static gchar *nsptv_theme_gtk3_css(const gchar *name, gboolean dark)
{
  const gchar * const *sys = g_get_system_data_dirs();
  GPtrArray *dirs = g_ptr_array_new_with_free_func(g_free);
  gchar *css = NULL;
  guint i;
  g_ptr_array_add(dirs,g_build_filename(g_get_user_data_dir(),"themes",name,"gtk-3.0",NULL));
  g_ptr_array_add(dirs,g_build_filename(g_get_home_dir(),".themes",name,"gtk-3.0",NULL));
  for ( ; *sys != NULL ; sys++)
    g_ptr_array_add(dirs,g_build_filename(*sys,"themes",name,"gtk-3.0",NULL));
  for ( i = 0 ; i < dirs->len && css == NULL ; i++)
    {
      const gchar *dir = g_ptr_array_index(dirs,i);
      gchar *gres = g_build_filename(dir,"gtk.gresource",NULL);
      GResource *res = g_resource_load(gres,NULL);
      if ( dark ) css = nsptv_theme_css_read(dir,res,"gtk-dark.css",0);
      if ( css == NULL ) css = nsptv_theme_css_read(dir,res,"gtk.css",0);
      if ( res != NULL ) g_resource_unref(res);
      g_free(gres);
    }
  g_ptr_array_free(dirs,TRUE);
  return css;
}

/* colors of the first rule with selector @selector in @css */

static int nsptv_css_rule_colors(const gchar *css, const gchar *selector, GdkRGBA *fg, GdkRGBA *bg)
{
  const gchar *p = css, *rule;
  while ( (rule = strstr(p,selector)) != NULL )
    {
      const gchar *q = rule + strlen(selector), *open, *close;
      while ( *q == ' ' || *q == '\n' || *q == '\t') q++;
      p = q;
      if ( *q != '{' ) continue;
      open = q;
      if ( (close = strchr(open,'}')) != NULL )
	{
	  gchar *body = g_strndup(open+1,close - open - 1), **props = g_strsplit(body,";",-1), **pr;
	  int has_fg = FALSE, has_bg = FALSE;
	  for ( pr = props ; *pr != NULL ; pr++)
	    {
	      gchar **kv = g_strsplit(*pr,":",2);
	      if ( kv[0] != NULL && kv[1] != NULL )
		{
		  g_strstrip(kv[0]); g_strstrip(kv[1]);
		  if ( strcmp(kv[0],"background-color") == 0 ) has_bg = gdk_rgba_parse(bg,kv[1]);
		  else if ( strcmp(kv[0],"color") == 0 ) has_fg = gdk_rgba_parse(fg,kv[1]);
		}
	      g_strfreev(kv);
	    }
	  g_strfreev(props);
	  g_free(body);
	  return has_fg && has_bg && bg->alpha != 0.0;
	}
      return FALSE;
    }
  return FALSE;
}

int nsp_terminal_theme_colors(GdkRGBA *fg, GdkRGBA *bg)
{
  static int done = FALSE, ok = FALSE;
  static GdkRGBA sfg, sbg;
  if ( ! done )
    {
      gchar *name = NULL, *css;
      gboolean dark = FALSE;
      done = TRUE;
      g_object_get(gtk_settings_get_default(),"gtk-theme-name",&name,
		   "gtk-application-prefer-dark-theme",&dark,NULL);
      if ( name != NULL && (css = nsptv_theme_gtk3_css(name,dark)) != NULL )
	{
	  ok = nsptv_css_rule_colors(css,"terminal-window .terminal-screen",&sfg,&sbg);
	  sbg.alpha = 1.0;
	  g_free(css);
	}
      g_free(name);
    }
  if ( ok ) { *fg = sfg; *bg = sbg; }
  return ok;
}
#else
int nsp_terminal_theme_colors(GdkRGBA *fg, GdkRGBA *bg)
{
  GtkWidgetPath *path;
  GtkStyleContext *ctx;
  gint pos;
  GdkRGBA *bg_color = NULL;

  path = gtk_widget_path_new ();
  pos = gtk_widget_path_append_type (path, GTK_TYPE_WINDOW);
  gtk_widget_path_iter_set_object_name (path, pos, "terminal-window");
  gtk_widget_path_iter_add_class (path, pos, "background");
  pos = gtk_widget_path_append_type (path, GTK_TYPE_WIDGET);
  gtk_widget_path_iter_set_object_name (path, pos, "vte-terminal");
  gtk_widget_path_iter_add_class (path, pos, "terminal-screen");

  ctx = gtk_style_context_new ();
  gtk_style_context_set_screen (ctx, gdk_screen_get_default ());
  gtk_style_context_set_path (ctx, path);
  gtk_style_context_set_state (ctx, GTK_STATE_FLAG_NORMAL);
  gtk_style_context_get_color (ctx, GTK_STATE_FLAG_NORMAL, fg);
  gtk_style_context_get (ctx, GTK_STATE_FLAG_NORMAL, "background-color", &bg_color, NULL);
  g_object_unref (ctx);
  gtk_widget_path_unref (path);

  if (bg_color == NULL) return FALSE;
  *bg = *bg_color;
  gdk_rgba_free (bg_color);
  /* a transparent background means the theme says nothing */
  if (bg->alpha == 0.0) return FALSE;
  bg->alpha = 1.0;
  return TRUE;
}
#endif

/* css colors of the console: the gnome-terminal theme colors when
 * the theme gives them (as zterm), else NULL (theme colors).
 */

static gchar *nsptv_color_fg = NULL, *nsptv_color_bg = NULL;

static GtkCssProvider *nsptv_font_provider = NULL;
static gchar *nsptv_font_family = NULL;
static double nsptv_font_default_size = 11;
static double nsptv_font_size = 11;

static gchar *nsptv_font_config_file(void)
{
  return g_build_filename(g_get_user_config_dir(),"nsp","console.ini",NULL);
}

/* saves size (or removes the saved size when size <= 0) */

static void nsptv_font_save_size(double size)
{
  gchar *file = nsptv_font_config_file(), *dir, *data;
  GKeyFile *kf = g_key_file_new();
  g_key_file_load_from_file(kf,file,G_KEY_FILE_KEEP_COMMENTS,NULL);
  if ( size > 0 )
    g_key_file_set_double(kf,"console","font-size",size);
  else
    g_key_file_remove_key(kf,"console","font-size",NULL);
  dir = g_path_get_dirname(file);
  g_mkdir_with_parents(dir,0700);
  data = g_key_file_to_data(kf,NULL,NULL);
  g_file_set_contents(file,data,-1,NULL);
  g_free(data);
  g_free(dir);
  g_key_file_free(kf);
  g_free(file);
}

static double nsptv_font_saved_size(void)
{
  gchar *file = nsptv_font_config_file();
  GKeyFile *kf = g_key_file_new();
  double size = 0;
  GError *error = NULL;
  if ( g_key_file_load_from_file(kf,file,G_KEY_FILE_NONE,NULL) )
    {
      size = g_key_file_get_double(kf,"console","font-size",&error);
      if ( error != NULL ) { g_error_free(error); size = 0;}
    }
  g_key_file_free(kf);
  g_free(file);
  return size;
}

static void nsptv_font_apply(void)
{
  gchar *css, size[G_ASCII_DTOSTR_BUF_SIZE];
  if ( nsptv_font_provider == NULL ) return;
  /* locale independent decimal point */
  g_ascii_formatd(size,sizeof(size),"%.1f",nsptv_font_size);
#if GTK_CHECK_VERSION(4,0,0)
  /* the provider is shared by the display: the console text view has
   * the css class nsp-console */
#define NSPTV_CSS "textview.nsp-console"
#else
#define NSPTV_CSS "textview"
#endif
  if ( nsptv_color_bg != NULL )
    css = g_strdup_printf(NSPTV_CSS " { font-family: \"%s\"; font-size: %spt; }\n"
			  NSPTV_CSS ", " NSPTV_CSS " text { background-color: %s; color: %s; }",
			  nsptv_font_family,size,nsptv_color_bg,nsptv_color_fg);
  else
    css = g_strdup_printf(NSPTV_CSS " { font-family: \"%s\"; font-size: %spt; }",
			  nsptv_font_family,size);
#if GTK_CHECK_VERSION(4,0,0)
  gtk_css_provider_load_from_data(nsptv_font_provider,css,-1);
#else
  gtk_css_provider_load_from_data(nsptv_font_provider,css,-1,NULL);
#endif
  g_free(css);
}

static void nsptv_font_init(View *view)
{
  const char *env = g_getenv("NSP_CONSOLE_FONT");
  PangoFontDescription *desc;
  gchar *gtk_font = NULL;
  double saved;
  /* default size: size of the gtk interface font */
  g_object_get(gtk_settings_get_default(),"gtk-font-name",&gtk_font,NULL);
  if ( gtk_font != NULL )
    {
      desc = pango_font_description_from_string(gtk_font);
      if ( pango_font_description_get_size(desc) > 0 )
	nsptv_font_default_size = (double) pango_font_description_get_size(desc)/PANGO_SCALE;
      pango_font_description_free(desc);
      g_free(gtk_font);
    }
  nsptv_font_family = g_strdup("Monospace");
  if ( env != NULL && env[0] != '\0' )
    {
      desc = pango_font_description_from_string(env);
      if ( pango_font_description_get_family(desc) != NULL )
	{
	  g_free(nsptv_font_family);
	  nsptv_font_family = g_strdup(pango_font_description_get_family(desc));
	}
      if ( pango_font_description_get_size(desc) > 0 )
	nsptv_font_default_size = (double) pango_font_description_get_size(desc)/PANGO_SCALE;
      pango_font_description_free(desc);
    }
  saved = nsptv_font_saved_size();
  nsptv_font_size = ( saved > 0 ) ? saved : nsptv_font_default_size;
  {
    /* terminal colors (aubergine with Yaru) only with a dark theme, i.e. a
     * light text color for the view, as the editor does: light themes
     * (Yaru also has an aubergine terminal) keep a light background. */
    GdkRGBA fg, bg, tfg;
#if GTK_CHECK_VERSION(4,0,0)
    gtk_widget_get_color(view->text_view,&tfg);
#else
    gtk_style_context_get_color(gtk_widget_get_style_context(view->text_view),
				GTK_STATE_FLAG_NORMAL,&tfg);
#endif
    if ( 0.299*tfg.red + 0.587*tfg.green + 0.114*tfg.blue >= 0.5
	 && nsp_terminal_theme_colors(&fg,&bg) )
      {
	nsptv_color_fg = gdk_rgba_to_string(&fg);
	nsptv_color_bg = gdk_rgba_to_string(&bg);
      }
  }
  nsptv_font_provider = gtk_css_provider_new();
#if GTK_CHECK_VERSION(4,0,0)
  gtk_widget_add_css_class(view->text_view,"nsp-console");
  gtk_style_context_add_provider_for_display(gtk_widget_get_display(view->text_view),
					     GTK_STYLE_PROVIDER(nsptv_font_provider),
					     GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
#else
  gtk_style_context_add_provider(gtk_widget_get_style_context(view->text_view),
				 GTK_STYLE_PROVIDER(nsptv_font_provider),
				 GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
#endif
  nsptv_font_apply();
}

/**
 * nsp_console_zoom:
 * @how: 1 to increase the font size, -1 to decrease it, 0 to go back
 *   to the default size.
 *
 * changes the font size of the textview console (keyboard shortcuts
 * and View menu).
 **/

void nsp_console_zoom(int how)
{
  if ( nsptv_font_provider == NULL ) return;
  if ( how > 0 )
    {
      nsptv_font_size = MIN(nsptv_font_size + 1, 72);
      nsptv_font_save_size(nsptv_font_size);
    }
  else if ( how < 0 )
    {
      nsptv_font_size = MAX(nsptv_font_size - 1, 6);
      nsptv_font_save_size(nsptv_font_size);
    }
  else
    {
      nsptv_font_size = nsptv_font_default_size;
      nsptv_font_save_size(0);
    }
  nsptv_font_apply();
}

/* Ctrl+plus, Ctrl+minus, Ctrl+0 (the character produced by the key
 * is used: on azerty keyboards Ctrl+= increases, Ctrl+- (key 6)
 * decreases and Ctrl+agrave (key 0 without shift) resets).
 */

static gboolean nsptv_font_key(guint keyval, GdkModifierType state)
{
  if ( !(state & GDK_CONTROL_MASK) || nsptv_font_provider == NULL ) return FALSE;
  switch ( keyval )
    {
    case GDK_KEY(plus): case GDK_KEY(equal): case GDK_KEY(KP_Add):
      nsp_console_zoom(1);
      break;
    case GDK_KEY(minus): case GDK_KEY(KP_Subtract):
      nsp_console_zoom(-1);
      break;
    case GDK_KEY(0): case GDK_KEY(KP_0): case GDK_KEY(agrave):
      nsp_console_zoom(0);
      break;
    default:
      return FALSE;
    }
  return TRUE;
}

/* write the prompt prompt in textview */

static void nsp_insert_prompt(View *view,const char *prompt)
{
  GtkTextBuffer *buffer;
  GtkTextIter start, end;
  /* output of the last command written on stdout/stderr */
  nsptv_stdout_drain(view);
  buffer = view->buffer->buffer;
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  /* scroll to be sure that the prompt will be visible */
  if (  view->buffer->mark != NULL)
    gtk_text_view_scroll_to_mark (GTK_TEXT_VIEW (view->text_view),
				  view->buffer->mark,
				  0, TRUE, 0.0, 1.0);
  gtk_text_buffer_insert (buffer, &end,prompt,-1);
  if ( view->buffer->mark == NULL)
    view->buffer->mark = gtk_text_buffer_create_mark (buffer, NULL, &end, TRUE);
  else
    gtk_text_buffer_move_mark (buffer, view->buffer->mark, &end);
  gtk_text_buffer_get_bounds (buffer, &start, &end);
  gtk_text_buffer_apply_tag (view->buffer->buffer,
			     view->buffer->not_editable_tag,
			     &start, &end);
}

/* utility function for nsp_insert_prompt  */


/* It is safe to call this function from
 * non gtk thread.
 */


static View *views[2]={NULL,NULL};

View *nsp_create_main_text_view_(void)
{
  View *view;
  Buffer *buffer = nsptv_create_buffer ();
  view = nsptv_create_view (buffer);
  nsptv_buffer_unref (buffer);
  SetScilabIO(nsp_print_to_textview);
  nsp_set_getchar_fun(Xorgetchar_textview);
  nsp_set_readline_fun(readline_textview);
  nsptv_stdout_redirect();
  return view;
}

void nsp_create_main_text_view(void)
{
  views[0] = nsp_create_main_text_view_();
}

View *nsptv_get_view(const char *str)
{
  return views[0];
}

/* insert a graphic file in the textview
 *
 *
 */

int nsp_insert_pixbuf_from_file(char *filename)
{
  GtkTextIter start,end;
  GdkPixbuf*pixbuf;
  View *view= nsptv_get_view("nsp_insert_pixbuf_from_file");
  if ( view != NULL)
    {
      pixbuf =  gdk_pixbuf_new_from_file(filename,NULL);
      if ( pixbuf == NULL ) return 0;
      gtk_text_buffer_get_end_iter(view->buffer->buffer,&start);
      gtk_text_buffer_get_end_iter(view->buffer->buffer,&end);
      nsptv_buffer_insert_pixbuf (view->buffer->buffer, &end, pixbuf);
      gtk_text_buffer_insert (view->buffer->buffer, &end, "\n",-1);
      if ( view->buffer->mark != NULL)
	gtk_text_buffer_get_iter_at_mark (view->buffer->buffer, &start,view->buffer->mark);
      else
	gtk_text_buffer_get_end_iter(view->buffer->buffer,&start);

      gtk_text_buffer_apply_tag (view->buffer->buffer,
				 view->buffer->center_tag,
				 &start, &end);
      g_object_unref (pixbuf);
    }
  return 0;
}

static void readline_textview(Tokenizer *T,char *prompt, char *buffer, int *buf_size, int *len_line, int *eof)
{
  static int use_prompt=1;
  static int tty =0, init_flag = TRUE, enter=0;
  char * line=NULL ;
  if(init_flag) {
    /* the next line is useful for cut and paste
     * ehrlich juin 2001
     */
    setvbuf(stdin, NULL, _IONBF, 0);
    /* fd=fileno(stdin); */
    tty = isatty(fileno(stdin));
    init_flag = FALSE;
#if defined(__MINGW32__) || defined(__APPLE__)
    tty=1;
#endif
  }

  set_is_reading(TRUE);

  if( !tty)
    {
      static int first = 0;
      /* if not an interactive terminal use fgets
       * should be changed for gtk events FIXME
       */
      if ( nsp_from_texmacs() == TRUE )
	{
	  if ( first == 0 )
	    {
	      fputs("\002verbatim:",stdout);
	      first++;
	    }
	  /* FIXME: prompt should take care of pause */
	  fputs("\002channel:prompt\005-nsp->\005",stdout);
	  fflush (stdout);
	}
      else
	{
	  fputs("-nsp->",stdout);
	  fflush (stdout);
	}
      *eof = (fgets(buffer, *buf_size, stdin) == NULL);
      *len_line = strlen(buffer);
      /* remove newline character if there */
      if(*len_line >= 2)
	{
	  if ( buffer[*len_line - 2] == '\r' && buffer[*len_line - 1] == '\n' )
	    *len_line -= 2;
	  else if ( buffer[*len_line - 1] == '\n') (*len_line)--;
	}
      else if( *len_line >= 1)
	{
	  if ( buffer[*len_line - 1] == '\n') (*len_line)--;
	}
      if ( nsp_from_texmacs() == TRUE )  fputs("\002verbatim: ",stdout);
      return;
    }
  /* reentrant counter */
  enter++;

  if ( sigsetjmp(my_env,1))
    {
      /* return from longjmp: we get here if there's a menu command
       * to be executed by nsp
       */
      if ( dequeue_nsp_command(buffer,*buf_size) == FAIL)
	{
	  *eof = -1;
	  use_prompt=0;
	  *len_line=0;
	  goto end;
	}
      else
	{
	  *eof = FALSE;
	  use_prompt=0;
	  *len_line = strlen(buffer);
	  goto end;
	}
    }
  else
    {
      signal (SIGINT, controlC_handler_void);
      line = readline_textview_internal((use_prompt) ? prompt : "" );
      use_prompt=1;
      signal (SIGINT, controlC_handler);
    }

  if ( line == NULL)
    {
      *len_line= 1;
      /* strncpy(buffer,"\n",1); */
      buffer[0]='\n';
      *eof = FALSE;
    }
  else
    {
      *len_line= strlen(line);
      strncpy(buffer,line,*buf_size);
      /* Do not free line on reentrant calls  */
      if ( enter == 1 )
	{
	  free(line);
	  line = NULL;
	}
      *eof = FALSE;
    }
  if(get_echo_mode()==0)  set_echo_mode(TRUE);
  set_is_reading(FALSE);
 end:
  enter--;
  return;
}

/**
 * nsp_textview_destroy:
 * @void:
 *
 * this is to be called in  sci_clear_and_exit;
 *
 **/

void nsp_textview_destroy_internal(void)
{
  View *view= nsptv_get_view("nsp_textview_destroy_internal");
  /* printf("inside nsp_textview_destroy_internal\n"); */
  nsptv_clear_history(view);
  nsptv_buffer_unref (view->buffer);
  nsp_widget_destroy (view->window);
  g_free (view);
  view = NULL;
}


/* It is safe to call this function from non gtk thread.
 */
void nsp_textview_destroy(void)
{
  View *view= nsptv_get_view("nsp_textview_destroy");
  if ( nsp_get_in_text_view() == FALSE ) return;
  if ( view == NULL ) return;
  /* printf("inside nsp_textview_destroy\n"); */
  nsp_textview_destroy_internal();
}

/**
 * nsp_textview_gtk_main:
 * @void:
 *
 * Enters a main loop with texview. We quit the
 * main loop when a nsp_comman is found in the command queue.
 *
 **/

static GMainLoop *nsp_textview_loop=NULL;

static gboolean timeout_command (void *v);

static void  nsp_textview_gtk_main(void)
{
  guint timer;
  if (nsp_textview_loop==NULL) {
    nsp_textview_loop = g_main_loop_new (NULL, TRUE);
  }
  timer= g_timeout_add(100,  (GSourceFunc) timeout_command ,nsp_textview_loop);
  g_main_loop_run (nsp_textview_loop);
  g_source_remove(timer);
}

static void  nsp_textview_gtk_main_quit(void)
{
  /* this one is called by a callback */
  g_main_loop_quit(nsp_textview_loop);
}

static gboolean  timeout_command (void *v)
{
  if ( checkqueue_nsp_command() == TRUE)
    {
      g_main_loop_quit ((GMainLoop *) v);
    }
  return TRUE;
}

