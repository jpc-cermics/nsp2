#ifndef NSP_INC_GTK4COMPAT
#define NSP_INC_GTK4COMPAT

/* gtk3 methods and functions for the nsp scripts (src/gtk4/gtk4compat.c) */

/* constants of gtk3 enums which do not exist in gtk4 */
#define GTK_WINDOW_TOPLEVEL 0
#define GTK_WINDOW_POPUP 1

extern void nsp_gtk_box_pack_start(GtkBox *box, GtkWidget *child, gboolean expand,
				   gboolean fill, guint padding);
extern void nsp_gtk_box_pack_end(GtkBox *box, GtkWidget *child, gboolean expand,
				 gboolean fill, guint padding);
extern void nsp_gtk_container_add(GtkWidget *w, GtkWidget *child);
extern void nsp_gtk_container_remove(GtkWidget *w, GtkWidget *child);
extern void nsp_gtk_widget_destroy(GtkWidget *w);
extern void nsp_gtk_widget_show_all(GtkWidget *w);
extern void nsp_gtk_widget_show(GtkWidget *w);
extern void nsp_gtk_container_set_border_width(GtkWidget *w, guint border_width);
extern guint nsp_gtk_container_get_border_width(GtkWidget *w);
extern void nsp_gtk_window_add(GtkWidget *w, GtkWidget *child);
extern void nsp_gtk_widget_noop_int(GtkWidget *w, int v);
extern void nsp_gtk_widget_noop(GtkWidget *w);
extern void nsp_gtk_widget_noop_obj(GtkWidget *w, GObject *o);
extern void nsp_gtk_widget_set_shadow_type(GtkWidget *w, int shadow);
extern void nsp_gtk_main(void);
extern void nsp_gtk_main_quit(void);
extern int nsp_gtk_main_level(void);
extern gboolean nsp_gtk_events_pending(void);
extern gboolean nsp_gtk_main_iteration(void);
extern int nsp_gtk_dialog_run_compat(GtkDialog *dialog);
extern int nsp_gtk4_compat_add_constants(void *table);
extern int nsp_gtk4_compat_add_gdk_constants(void *table);
extern void nsp_gtk_paned_pack1(GtkPaned *paned, GtkWidget *child, gboolean resize, gboolean shrink);
extern void nsp_gtk_paned_pack2(GtkPaned *paned, GtkWidget *child, gboolean resize, gboolean shrink);
extern GtkWidget *nsp_gtk_button_box_new(GtkOrientation orientation);
extern void nsp_gtk_overlay_set_overlay_pass_through(GtkOverlay *overlay, GtkWidget *widget, gboolean pass);
extern void nsp_gtk_child_set_box(GtkWidget *w, GtkWidget *child, int expand, int fill, int padding);
extern GList *nsp_gtk_widget_get_children(GtkWidget *w);
extern void nsp_gtk_header_bar_set_title(GtkHeaderBar *bar, const char *title);
extern void nsp_gtk_header_bar_set_subtitle(GtkHeaderBar *bar, const char *subtitle);
extern GtkBuilder *nsp_gtk_builder_new(void);
extern GtkWidget *nsp_gtk_widget_get_toplevel(GtkWidget *w);

/* gtk3 stock identifiers used as button labels (gtk-ok -> _OK) */
extern const char *nsp_gtk4_stock_label(const char *text);
#define gtk_dialog_add_button(dialog,text,response) \
  gtk_dialog_add_button(dialog,nsp_gtk4_stock_label(text),response)
extern void nsp_gtk_widget_reparent(GtkWidget *w, GtkWidget *new_parent);

/* renamed methods and gtk3 methods without effect (gtk-compat.defs) */
#define nsp_gtk_paned_add1 gtk_paned_set_start_child
#define nsp_gtk_paned_add2 gtk_paned_set_end_child
#define nsp_gtk_widget_set_screen(w,s) nsp_gtk_widget_noop_obj(GTK_WIDGET(w),(GObject *) s)
#define nsp_gtk_widget_set_can_default(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_widget_grab_default(w) nsp_gtk_widget_noop(GTK_WIDGET(w))
#define nsp_gtk_widget_set_tooltip_window(w,s) nsp_gtk_widget_noop_obj(GTK_WIDGET(w),(GObject *) s)
#define nsp_gtk_widget_set_local_only(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_widget_add_events(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_widget_set_events(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_application_set_app_menu(a,m) nsp_gtk_widget_noop_obj(NULL,(GObject *) m)
#define nsp_gtk_label_set_line_wrap gtk_label_set_wrap
#define nsp_gtk_header_bar_set_has_subtitle(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_label_set_pattern(w,p) nsp_gtk_widget_noop(GTK_WIDGET(w))
#define nsp_gtk_file_chooser_set_extra_widget(f,w) nsp_gtk_widget_noop_obj(NULL,(GObject *) w)
#define nsp_gtk_combo_box_set_wrap_width(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_combo_box_set_row_span_column(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_combo_box_set_column_span_column(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_combo_box_set_add_tearoffs(w,v) nsp_gtk_widget_noop_int(GTK_WIDGET(w),v)
#define nsp_gtk_widget_get_screen(w) gtk_widget_get_display(GTK_WIDGET(w))
#define nsp_gtk_css_section_get_start_line(s) gtk_css_section_get_start_location(s)->lines
#define nsp_gtk_css_section_get_start_position(s) gtk_css_section_get_start_location(s)->line_bytes
#define nsp_gtk_css_section_get_end_line(s) gtk_css_section_get_end_location(s)->lines
#define nsp_gtk_css_section_get_end_position(s) gtk_css_section_get_end_location(s)->line_bytes
#define nsp_gtk_header_bar_set_show_close_button gtk_header_bar_set_show_title_buttons

/* names of the nsp functions (gtk-compat.defs): not in gtk4 */
#ifndef NSP_GTK4COMPAT_C
#define gtk_main nsp_gtk_main
#define gtk_main_quit nsp_gtk_main_quit
#define gtk_main_level nsp_gtk_main_level
#define gtk_events_pending nsp_gtk_events_pending
#define gtk_main_iteration nsp_gtk_main_iteration
#define gtk_button_box_new nsp_gtk_button_box_new
#define gtk_icon_theme_get_default() gtk_icon_theme_get_for_display(gdk_display_get_default())
#define gdk_screen_get_default gdk_display_get_default
#define gtk_style_context_add_provider_for_screen gtk_style_context_add_provider_for_display
#define gtk_style_context_remove_provider_for_screen gtk_style_context_remove_provider_for_display
#define gtk_style_context_reset_widgets(d) nsp_gtk_widget_noop_obj(NULL,(GObject *) d)
#define gtk_icon_theme_get_for_screen gtk_icon_theme_get_for_display
#endif

#endif
