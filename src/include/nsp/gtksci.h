#ifndef NSP_INC_GTKSCI
#define NSP_INC_GTKSCI

/* about.c */ 
extern void create_nsp_about (void); 
extern struct _GdkPixbuf *nsp_gtksci_pixbuf(const char *name);
extern void nsp_console_zoom(int how);
struct _GdkRGBA;
extern int nsp_terminal_theme_colors(struct _GdkRGBA *fg, struct _GdkRGBA *bg);
/* nested loops (loops.c), used instead of gtk_main, gtk_dialog_run ... */
struct _GtkDialog;
extern void nsp_gtk_loop_run(void);
extern void nsp_gtk_loop_quit(void);
extern int nsp_gtk_loop_level(void);
extern void nsp_gtk_flush_events(void);
extern int nsp_gtk_dialog_run(struct _GtkDialog *dialog);
/* click.c */
extern int scig_click_handler_none (int win, int x, int y, int ibut,int imask, int motion, int release); 
extern int scig_click_handler_sci (int win, int x, int y, int ibut,int imask, int motion, int release); 
typedef int (*Scig_click_handler) (int,int,int,int,int,int,int);
extern Scig_click_handler set_scig_click_handler (Scig_click_handler f); 
extern void reset_scig_click_handler (void); 

/* helpbrowser.c*/ 
extern int nsp_help_browser(char *mandir, char *locale, char *help_file);
extern int nsp_help_apropos(const char *str); 

/* io.c*/ 
extern void Scisncr (char *str); 
extern int sciprint2 (int iv, char *fmt, ...); 
extern void nsp_in_gtk_window (void); 
extern int nsp_is_gtk_window (void); 
extern void nsp_activate_gtk_events_check (void); 
extern int nsp_check_events_activated (void); 
extern void write_scilab (char *s); 
extern void nsp_check_gtk_events (void); 
extern void sci_winch_signal (int n); 
typedef int (Get_char) (void);
typedef int (*pGet_char) (void);
extern pGet_char Xorgetchar;

/* x_main.c */ 
void nsp_gtk_init(int argc, char **argv,int no_window,int use_textview);
extern void start_sci_gtk (void); 
extern void sci_clear_and_exit (int n); 
extern void sci_usr1_signal (int n); 
extern void sci_sig_tstp (int n); 
extern int kill_process_group (int pid, int sig); 
extern void getcolordef (int *screenc); 
extern void setcolordef (int screenc); 

/* reader_rl */
extern int using_readline (void); 
extern int get_one_char (char *prompt); 
extern void SciGtkReadLine (char *prompt, char *buffer, int *buf_size, int *len_line, int *eof); 
extern int nsp_read_history (void); 
extern int nsp_write_history (void); 
extern void nsp_clear_history(void);

/* menus.c */ 
extern void create_plugged_main_menu (void); 
extern void MenuFixCurrentWin (int ivalue); 
extern void *graphic_initial_menu (int winid); 
extern void scig_print (int winid); 

#endif 

