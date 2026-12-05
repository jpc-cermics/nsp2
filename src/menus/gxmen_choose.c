/* Nsp
 * Copyright (C) 1998-2019 Jean-Philippe Chancelier Enpc/Cermics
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
 * menu choose
 *--------------------------------------------------------------------------*/

#include "nsp/menus.h"
#include <nsp/gtkcompat.h>
#include "nsp/gtksci.h"

static GtkWidget * nsp_choose_create_tree_view(char **Items,int nItems);
static void row_activated (GtkTreeView *view, GtkTreePath *path, GtkTreeViewColumn *col, GtkWidget *dialog);

menu_answer nsp_choose(NspSMatrix *Items,NspSMatrix *Title,NspSMatrix *button,int *nrep)
{
  char *button_def[]={"gtk-cancel",NULL}, **but_names; 
  int choice=0 ;
  menu_answer rep;
  nsp_string descr =nsp_smatrix_elts_concat(Title,"\n",1,"\n",1);
  but_names = (button == NULL) ?  button_def : button->S  ; 
  rep = nsp_choose_(descr,Items->S,Items->mn,but_names,1,&choice);
  *nrep= ( rep == menu_ok ) ? (1+ choice) : 0;
  nsp_string_destroy(&descr);
  return rep;
}

menu_answer nsp_choose_(const char *title,char **Items,int nItems,char **but_names, 
			int n_but,int *choice)
{
  int result,rep, i,maxl;
  GtkWidget *window;
  GtkWidget *vbox;
  GtkWidget *scrolled_win;
  GtkWidget *list;

  start_sci_gtk(); /* be sure that gtk is started */

  if ( n_but != 0 )
    {
      window = gtk_dialog_new_with_buttons ("Nsp choose",NULL, 0, NULL,NULL);
      gtk_dialog_add_button(GTK_DIALOG(window),but_names[0],GTK_RESPONSE_CANCEL);
    }
  else
    {
      window = gtk_dialog_new_with_buttons ("Nsp choose",
					    NULL, 0,
					    "_CANCEL", GTK_RESPONSE_CANCEL,
					    NULL);
    }

  vbox = gtk_dialog_get_content_area( GTK_DIALOG(window));
  
  nsp_dialogs_insert_title(title,vbox);
  
  /* initialize */
  
  maxl = (nItems != 0) ? strlen(Items[0]) : 10;
  for (i = 0; i < nItems ; i++) maxl = Max(maxl,strlen(Items[i]));
  
  if ( maxl > 50 || nItems > 30) 
    {
      /* here we need a scrolled window */ 
      scrolled_win = nsp_scrolled_window_new ();
      nsp_container_set_border_width (scrolled_win, 1);
      /* gtk_widget_set_usize (scrolled_win,200,300); */
      gtk_widget_set_size_request (scrolled_win,200,300); 
      nsp_box_pack_start (GTK_BOX (vbox), scrolled_win, TRUE, TRUE, 0);
      gtk_scrolled_window_set_policy (GTK_SCROLLED_WINDOW (scrolled_win),
				      GTK_POLICY_AUTOMATIC,
				      GTK_POLICY_AUTOMATIC);
      list = nsp_choose_create_tree_view(Items,nItems);
      /* gtk_scrolled_window_add_with_viewport(GTK_SCROLLED_WINDOW (scrolled_win), list);*/
      nsp_container_add (scrolled_win,list);
    }
  else 
    { 
      /* no need to add a viewport */
      GtkWidget *frame = gtk_frame_new(NULL);
      GtkWidget *fvbox  = gtk_box_new(GTK_ORIENTATION_VERTICAL,0); 
      nsp_box_pack_start (GTK_BOX (vbox),frame, TRUE, TRUE, 0);
      nsp_container_set_border_width (frame,2);
      gtk_widget_show(frame);
      nsp_container_set_border_width (fvbox,2);
      nsp_container_add (frame,fvbox);
      gtk_widget_show(fvbox);
      list = nsp_choose_create_tree_view(Items,nItems);
      nsp_container_add (fvbox,list);
      gtk_widget_show(list);
    }
  *choice = -1;
  /* choice is set up in row_activated (a single click on a row)
   * through the "choose" field of G_OBJECT(window)
   */
  g_object_set_data(G_OBJECT(window),"choose",choice);
  gtk_tree_view_set_activate_on_single_click (GTK_TREE_VIEW (list), TRUE);
  g_signal_connect (list, "row-activated", G_CALLBACK (row_activated),window);
  
  nsp_widget_show_all (window);
  result = nsp_gtk_dialog_run (GTK_DIALOG(window));
  switch (result)
    {
    case GTK_RESPONSE_ACCEPT:
      rep = (  *choice >= 0) ? menu_ok : menu_cancel;
      break;
    default:
      rep =  menu_cancel;
      break;
    }
  nsp_widget_destroy(window);
  return rep  ;
}

static GtkTreeModel*create_list_model (char **Items,int nItems)
{
  GtkListStore *store;
  GtkTreeIter iter;
  gint i=0;
  store= gtk_list_store_new (1,G_TYPE_STRING);
  for ( i = 0 ; i < nItems ; i++)
    {
      gtk_list_store_append (store, &iter);
      gtk_list_store_set (store, &iter, 0,Items[i],-1);
    }
  return GTK_TREE_MODEL (store);
}

static void row_activated (GtkTreeView *view, GtkTreePath *path, GtkTreeViewColumn *col, GtkWidget *dialog)
{
  int *data  = g_object_get_data(G_OBJECT(dialog),"choose");
  gint *indi = gtk_tree_path_get_indices(path);
  *data = *indi;
  gtk_dialog_response(GTK_DIALOG(dialog), GTK_RESPONSE_ACCEPT);
}

static GtkWidget * nsp_choose_create_tree_view(char **Items,int nItems)
{
  GtkWidget *tv;
  GtkTreeModel *model;
  GtkTreeViewColumn *col;
  GtkCellRenderer *rend;

  /* list model */
  model = create_list_model (Items,nItems);
  tv = gtk_tree_view_new_with_model (model);
  /* pour ne pas voir les headers */
  gtk_tree_view_set_headers_visible (GTK_TREE_VIEW (tv),FALSE);
  rend = gtk_cell_renderer_text_new ();
  col = gtk_tree_view_column_new_with_attributes ("Column 1", rend, "text", 0,  NULL);
  gtk_tree_view_append_column (GTK_TREE_VIEW (tv), col);
  return tv;
}












