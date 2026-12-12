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
 * Graphic library
 * jpc@cermics.enpc.fr
 *
 *--------------------------------------------------------------------------*/



/* FIXME */
extern char * nsp_string_to_utf8( char *str);
static void nsp_event_pause(int number) ;

/**
 * setpopupname:
 * @Xgc: a #BCG
 * @string: name to be given to popup window.
 *
 * sets the graphic window popupname to @string.
 * The graphic window is obtained from its @Xgc.
 *
 **/

static void setpopupname(BCG *Xgc,char *string)
{
  char *string_utf8=  nsp_string_to_utf8(string);
  gtk_window_set_title(GTK_WINDOW(Xgc->private->window),string_utf8);
  if ( string_utf8 != string ) g_free(string_utf8);
}


extern GTK_locator_info nsp_event_info;

/* set of static variable(s)/function(s) used here
 * to do not run some gtk functions when calling
 * gtk_main at gtk_main_loop_level 0
 *
 * alan/jpc, 19/09/2012
 */

static GMainLoop *nsp_loop=NULL;

/**
 * nsp_gtk_main:
 * @void:
 *
 * enters a gtk_main_loop. This is prefered to
 * entering a gtk_main since entering top level gtk_main
 * can be time costly.
 **/

static void nsp_gtk_main(void)
{
  if (nsp_loop==NULL) {
    nsp_loop = g_main_loop_new (NULL, TRUE);
  }
  g_main_loop_run (nsp_loop);
}

/**
 * nsp_gtk_main_quit:
 * @void:
 *
 * used instead of gtk_main_quit
 **/

static void nsp_gtk_main_quit(void)
{
  g_main_loop_quit (nsp_loop);
}

/* Mouse and keyboard input of graphic windows through event controllers
 * (GtkGestureMultiPress, GtkEventControllerMotion, GtkEventControllerKey of
 * GTK 3.24, which have GTK4 counterparts) instead of the event signals.
 * The modifier state is the one of the event being dispatched.
 */

#if GTK_CHECK_VERSION(4,0,0)
#define GtkGestureMultiPress GtkGestureClick
#define GDK_MOD1_MASK GDK_ALT_MASK
#define nsp_current_state(c) gtk_event_controller_get_current_event_state (GTK_EVENT_CONTROLLER (c))
#else
#define nsp_current_state(c) nsp_current_state_gtk3()
static GdkModifierType nsp_current_state_gtk3(void)
{
  GdkModifierType state = 0;
  gtk_get_current_event_state (&state);
  return state;
}
#endif

/* position of the pointer in the drawing area @drawing */

static void nsp_drawing_pointer_position(GtkWidget *drawing, GdkDevice *device, int *x, int *y)
{
#if GTK_CHECK_VERSION(4,0,0)
  double sx=0,sy=0;
  GtkNative *native = gtk_widget_get_native (drawing);
  graphene_point_t p, q;
  *x = *y = 0;
  if ( native == NULL ) return;
  gdk_surface_get_device_position (gtk_native_get_surface (native), device, &sx, &sy, NULL);
  /* surface coordinates to drawing area coordinates */
  {
    double nx, ny;
    gtk_native_get_surface_transform (native, &nx, &ny);
    p.x = sx - nx; p.y = sy - ny;
  }
  if ( gtk_widget_compute_point (GTK_WIDGET (native), drawing, &p, &q) )
    {
      *x = q.x; *y = q.y;
    }
#else
  GdkModifierType pstate;
  gdk_window_get_device_position(gtk_widget_get_window(drawing), device, x, y, &pstate);
#endif
}

/* a button press: id is the button number - 1, +3 for a double click
 * +6 for a triple click, +1000 with control, +2000 with shift, +3000
 * with both.
 */

static void nsp_locator_press(BCG *gc, double x, double y, int id, guint state)
{
  if ( state & GDK_SHIFT_MASK )
    {
      if ( state & GDK_CONTROL_MASK )
	id +=3000;
      else
	id +=2000;
    }
  else if ( state & GDK_CONTROL_MASK ) id +=1000;

  if ( nsp_event_info.sci_click_activated == FALSE )
    {
      nsp_gwin_event ev={ gc->CurWindow,x,y,id,state,0,0};
      nsp_enqueue(&gc->queue,&ev);
    }
  else
    {
      nsp_event_info.ok = 1;
      nsp_event_info.win=  gc->CurWindow;
      nsp_event_info.x = x;
      nsp_event_info.y = y;
      nsp_event_info.button = id;
      nsp_event_info.mask = state ;
      nsp_gtk_main_quit();
    }
}

/* A double (resp. triple) press received while a xgetmouse/xclick is waiting
 * is kept here and given to the next xgetmouse/xclick, after it has cleared
 * its queue: with the former GDK_2BUTTON_PRESS it was a separate event which
 * came after the simple press had been handled. It is forgotten after one
 * second.
 */

static struct {
  int valid;
  BCG *gc;
  int win, id;
  double x, y;
  guint state;
  gint64 time;
} nsp_pending_press = { FALSE };

/**
 * locator_button_press:
 * @gesture: a #GtkGestureMultiPress
 * @n_press: number of the press in a multiple click
 * @x:
 * @y:
 * @gc:
 *
 * handler for the "pressed" signal: as with the former button-press-event
 * a double (resp. triple) click gives a simple press followed by
 * a double (resp. triple) press.
 **/

static void locator_button_press(GtkGestureMultiPress *gesture, gint n_press,
				 gdouble x, gdouble y, BCG *gc)
{
  int id = gtk_gesture_single_get_current_button (GTK_GESTURE_SINGLE (gesture)) -1;
  int n = (n_press - 1) % 3;
  guint state = nsp_current_state(gesture);
  /* the event is not propagated to the parents (drag source) */
  gtk_gesture_set_state (GTK_GESTURE (gesture), GTK_EVENT_SEQUENCE_CLAIMED);
  nsp_locator_press(gc, x, y, id, state);
  if ( n > 0 )
    {
      if ( nsp_event_info.sci_click_activated == FALSE )
	{
	  nsp_locator_press(gc, x, y, id + 3*n, state);
	}
      else
	{
	  nsp_pending_press.valid = TRUE;
	  nsp_pending_press.gc = gc; nsp_pending_press.win = gc->CurWindow;
	  nsp_pending_press.x = x; nsp_pending_press.y = y;
	  nsp_pending_press.id = id + 3*n; nsp_pending_press.state = state;
	  nsp_pending_press.time = g_get_monotonic_time ();
	}
    }
}

/**
 * locator_button_release:
 * @gesture: a #GtkGestureMultiPress
 * @n_press:
 * @x:
 * @y:
 * @gc:
 *
 * handler for the "released" signal.
 **/

static void locator_button_release(GtkGestureMultiPress *gesture, gint n_press,
				   gdouble x, gdouble y, BCG *gc)
{
  int button = gtk_gesture_single_get_current_button (GTK_GESTURE_SINGLE (gesture));
  guint state = nsp_current_state(gesture);
  if ( nsp_event_info.sci_click_activated == FALSE )
    {
      /* here we are not in an xclick or xgetmouse
       * thus we have to store events in queue.
       */
      nsp_gwin_event ev={ gc->CurWindow,x,y,button-6 ,state,0,1};
      nsp_enqueue(&gc->queue,&ev);
    }
  else
    {
      if ( nsp_event_info.getrelease == TRUE )
	{
	  nsp_event_info.ok =1 ;
	  nsp_event_info.win=  gc->CurWindow;
	  nsp_event_info.x = x;  nsp_event_info.y = y;
	  nsp_event_info.button = button -6;
	  nsp_event_info.mask = state;
	  nsp_gtk_main_quit();
	}
    }
}

/**
 * locator_button_motion:
 * @controller: a #GtkEventControllerMotion
 * @x:
 * @y:
 * @gc:
 *
 * handler for the "motion" signal.
 **/

static void locator_button_motion(GtkEventControllerMotion *controller,
				  gdouble x, gdouble y, BCG *gc)
{
  guint state = nsp_current_state(controller);
  if ( nsp_event_info.sci_click_activated == FALSE )
    {
      /* here we are not in an xclick or xgetmouse
       * thus we have to store events in queue.
       */
      nsp_gwin_event ev={ gc->CurWindow,x, y,-1 ,state,1,0},evlast;
      if ( nsp_queue_empty(&gc->queue)== FALSE )
	{
	  /* to not keep multi motion events */
	  evlast = nsp_peekqueue(&gc->queue);
	  if (evlast.motion == TRUE )
	    {
	      evlast = nsp_dequeue(&gc->queue);
	    }
	}
      nsp_enqueue(&gc->queue,&ev);
    }
  else
    {
      /* here we are inside a xclick or xgetmouse */
      if ( nsp_event_info.getmotion == TRUE )
	{
	  nsp_event_info.ok =1 ;
	  nsp_event_info.win=  gc->CurWindow;
	  nsp_event_info.x = x;  nsp_event_info.y = y;
	  nsp_event_info.button = -1;
	  nsp_event_info.mask = state;
	  nsp_gtk_main_quit();
	}
    }
}

/**
 * key_press_event_new:
 * @controller: a #GtkEventControllerKey
 * @keyval:
 * @keycode:
 * @state:
 * @gc:
 *
 * handler for the "key-pressed" signal (capture phase on the window).
 *
 * Returns: %FALSE (other handlers are also to be activated)
 **/

static gboolean key_press_event_new (GtkEventControllerKey *controller, guint keyval,
				     guint keycode, GdkModifierType state, BCG *gc)
{
  gint x,y;
  static GdkDevice *device= NULL;
  if ( device == NULL )
    {
      GdkDisplay *display=gdk_display_get_default ();
      device = gdk_seat_get_pointer(gdk_display_get_default_seat(display));
    }
  if (nsp_event_info.getkey == TRUE && (keyval >= 0x20) && (keyval <= 0xFF))
    {
      /* since Alt-keys and Ctrl-keys are stored in menus I want to ignore them here */
      if ( (state & GDK_CONTROL_MASK) || (state & GDK_MOD1_MASK ))
	return FALSE;
      nsp_drawing_pointer_position(gc->private->drawing, device, &x, &y);
      if ( nsp_event_info.sci_click_activated == FALSE )
	{
	  /* here we are not in an xclick or xgetmouse
	   * thus we have to store events in queue.
	   */
	  nsp_gwin_event ev={ gc->CurWindow,x, y,keyval ,state,0,1};
	  nsp_enqueue(&gc->queue,&ev);
	}
      else
	{
	  nsp_event_info.x=x ; nsp_event_info.y=y;
	  nsp_event_info.ok =1 ;  nsp_event_info.win=  gc->CurWindow;
	  nsp_event_info.button = keyval;
	  nsp_event_info.mask = state;
	  nsp_gtk_main_quit();
	}
    }
  return FALSE; /* also want other handlers to be activated */
}

/* creates the input controllers of a graphic window, they are kept
 * as data of the widgets (GTK3 widgets do not own their controllers).
 */

static void nsp_graphic_controllers_new(BCG *dd)
{
  GtkGesture *press;
  GtkEventController *motion, *key;

#if GTK_CHECK_VERSION(4,0,0)
  /* gtk4: the widgets own their controllers, plain data pointers are kept */
  press = gtk_gesture_click_new ();
  gtk_widget_add_controller (dd->private->drawing, GTK_EVENT_CONTROLLER (press));
  motion = gtk_event_controller_motion_new ();
  gtk_widget_add_controller (dd->private->drawing, motion);
  key = gtk_event_controller_key_new ();
  gtk_widget_add_controller (dd->private->window, key);
  g_object_set_data (G_OBJECT (dd->private->drawing), "nsp-press", press);
  g_object_set_data (G_OBJECT (dd->private->drawing), "nsp-motion", motion);
  g_object_set_data (G_OBJECT (dd->private->window), "nsp-key", key);
#else
  press = gtk_gesture_multi_press_new (dd->private->drawing);
  motion = gtk_event_controller_motion_new (dd->private->drawing);
  key = gtk_event_controller_key_new (dd->private->window);
  g_object_set_data_full (G_OBJECT (dd->private->drawing), "nsp-press", press, g_object_unref);
  g_object_set_data_full (G_OBJECT (dd->private->drawing), "nsp-motion", motion, g_object_unref);
  g_object_set_data_full (G_OBJECT (dd->private->window), "nsp-key", key, g_object_unref);
#endif
  gtk_gesture_single_set_button (GTK_GESTURE_SINGLE (press), 0); /* all buttons */
  gtk_event_controller_set_propagation_phase (GTK_EVENT_CONTROLLER (press), GTK_PHASE_BUBBLE);
  g_signal_connect (press, "pressed", G_CALLBACK (locator_button_press), dd);
  g_signal_connect (press, "released", G_CALLBACK (locator_button_release), dd);
  g_signal_connect (motion, "motion", G_CALLBACK (locator_button_motion), dd);
  gtk_event_controller_set_propagation_phase (key, GTK_PHASE_CAPTURE);
  g_signal_connect (key, "key-pressed", G_CALLBACK (key_press_event_new), dd);
}

static int nsp_graphic_controllers_disconnect(BCG *dd)
{
  int n=0;
  GObject *press = g_object_get_data (G_OBJECT (dd->private->drawing), "nsp-press");
  GObject *motion = g_object_get_data (G_OBJECT (dd->private->drawing), "nsp-motion");
  GObject *key = g_object_get_data (G_OBJECT (dd->private->window), "nsp-key");
  if ( press != NULL ) n+= g_signal_handlers_disconnect_by_data (press, dd);
  if ( motion != NULL ) n+= g_signal_handlers_disconnect_by_data (motion, dd);
  if ( key != NULL ) n+= g_signal_handlers_disconnect_by_data (key, dd);
  return n;
}

#if 0
/* test a drag initiated in graphic window */
static void test_drag_begin(GtkWidget *widget, GdkEvent *event)
{
  static GtkTargetEntry xtarget_table[] = {
    { "STRING",     1, 0  },
    { "text/plain", 1, 0  }
  };
  static guint xn_targets = sizeof(xtarget_table) / sizeof(xtarget_table[0]);
  GtkTargetList *tl= gtk_target_list_new(xtarget_table,xn_targets);
  gtk_drag_begin (widget,tl,GDK_ACTION_COPY, 0 , event);
}
#endif

/**
 * timeout_menu_check:
 * @gc: a #BCG
 *
 * a time out to check for menu activation
 * Note that info.win is not correct this is to be done XXX
 *
 * Returns: %TRUE
 **/

/* #define DEBUG_T */
#ifdef  DEBUG_T
static int ktmc=0;
#endif

static gint timeout_menu_check (BCG *gc)
{
#ifdef  DEBUG_T
  ktmc++;
  Sciprintf("timeout_menu_check with ktmc %d\n",ktmc);
  if (ktmc==100 ||  dequeue_nsp_command(nsp_event_info.str,nsp_event_info.lstr) == OK)
#else
    if (  dequeue_nsp_command(nsp_event_info.str,nsp_event_info.lstr) == OK)
#endif
      {
	nsp_event_info.ok = 1 ; nsp_event_info.x = 0 ; nsp_event_info.y =0 ; nsp_event_info.button =  -2;
	nsp_event_info.mask = 0;
	nsp_event_info.win = (gc == NULL) ? 0 : gc->CurWindow;
	nsp_gtk_main_quit();
#ifdef  DEBUG_T
	Sciprintf("quit the menu_check with a message\n");
#endif
      }
  return TRUE;
}

#ifdef WITH_TK
/* be sur that tk events are taken into account */

extern void nsp_flush_tkevents(void);

static gint timeout_tk (void *v)
{
  nsp_flush_tkevents();
  return TRUE;
}

#endif

/* synchronously wait for an event : the three following function are
 * to be merged to just one function
 */

void xclick_any(BCG *Xgc,char *str, int *ibutton,int *imask, int *x1,int *yy1, int *iwin,
		int iflag,int getmotion,int getrelease,int getkey,int lstr)
{
  nsp_event_wait(Xgc,ibutton,imask,x1,yy1,iwin,iflag,getmotion,getrelease,getkey,str,lstr);
}

void xclick(BCG * Xgc,char *str, int *ibutton,int *imask, int *x1,int *yy1,int iflag,int motion,
	    int release,int key, int istr)
{
  int win = ( Xgc == (BCG *) 0 || Xgc->private->drawing == NULL ) ? 0 : Xgc->CurWindow;
  nsp_event_wait(Xgc,ibutton,imask,x1, yy1,&win,iflag,motion,release,key,str,istr);
}

void xgetmouse(BCG *Xgc,char *str, int *ibutton,int *imask, int *x1, int *yy1, int usequeue,
	       int motion,int release,int key)
{
  int win = ( Xgc == (BCG *) 0 || Xgc->private->drawing == NULL ) ? 0 : Xgc->CurWindow;
  nsp_event_wait(Xgc,ibutton,imask,x1, yy1,&win,usequeue,motion,release,key,(char *) 0,0);
}


static void nsp_change_cursor(BCG *Xgc, int win,int wincount, int flag )
{
  GdkCursor *cursor;
  if ( win == -1 )
    {
      int i;
      for (i=0; i < wincount ; i++ )
	{
	  BCG *bcg =  window_list_search(i);
	  if ( bcg  != NULL)
	    {
	      cursor =  ( flag == 0 ) ? bcg->private->ccursor : bcg->private->gcursor;
	      nsp_drawing_set_cursor(bcg,cursor);
	    }
	}
    }
  else
    {
      if ( Xgc != (BCG *) 0 && Xgc->private != NULL &&  Xgc->private->drawing != NULL ) {
	cursor =  ( flag == 0 ) ? Xgc->private->ccursor : Xgc->private->gcursor;
	nsp_drawing_set_cursor(Xgc,cursor);
      }
    }
}

/*
 * wait for events: mouse motion and mouse press and release
 *                  and dynamic menu activation through a timeout
 *
 * if iflag = 0 : clear previous mouse click else if iflag = 1 : don't
 * if getmotion = 1 : add  mouse move to checked events.
 * if getrelease=1 :  add  mouse release to checked events.
 * if dyn_men = 1 ;   add  dynamic menus activation to checked events
 *                    dyn_menu is activated if str != NULL (returns the menu code in str )
 * if getkey = 1;     add key-pressed to checked events.
 *
 * return value : 0,1,2 if button pressed
 *                -5,-4,-3: if button release
 *                -100 : error or window destroyed
 *                -2   : menu activated
 * FIXME:  must add support for Ctrl-C ?
 */

static void nsp_event_wait(BCG *Xgc,int *ibutton,int *imask, int *x1, int *yy1,int *iwin,
			   int iflag, int getmotion,
			   int getrelease,int getkey, char *str, int lstr)
{
#ifdef WITH_TK
  guint timer_tk;
#endif
  GTK_locator_info rec_info ;
  int found_menu = FALSE;
  int win=*iwin,wincount=0,/* win1,*/ change_cursor;

  if ( Xgc == (BCG *) 0 || Xgc->private->drawing == NULL )
    {
      /* graphic window does not exists
       */
      *ibutton = -100; *imask=0;
      goto end;
    }

  if ( win == -1 )
    {
      /* we will check all the graphic windows */
      wincount = window_list_get_max_id()+1;
    }
  else
    {
      /* just work on current win */
      win = Xgc->CurWindow;
    }
  /*win1= win;*/ /* CheckClickQueue change its first argument if -1 */

  /* decode iflag */
  change_cursor = iflag & (1<<2);
  iflag = iflag & 1;

  if ( iflag == TRUE )
    {
      /* check for already stored event */
      int ok = FALSE;
      nsp_gwin_event ev ={0};
      while (1)
	{
	  if ( window_list_check_queue((win == -1 ) ? NULL: Xgc,&ev) == OK) ok=TRUE;
	  if ( ok == FALSE ) break;
	  *iwin = ev.win; *x1 = ev.x ; *yy1 = ev.y ;
	  *ibutton= ev.ibutton, *imask= ev.mask;
	  if ( getmotion  == FALSE && ev.motion  == TRUE ) ok = FALSE;
	  if ( getrelease == FALSE && ev.release == TRUE ) ok = FALSE;
	  if ( ok == FALSE ) break;
	  nsp_gtk_flush_events();
	  goto end;
	}
    }
  else
    {
      /* clear the queue */
      window_list_clear_queue((win == -1 ) ? NULL: Xgc);
    }

  if ( nsp_pending_press.valid )
    {
      /* a double press which was received while we were not waiting */
      nsp_pending_press.valid = FALSE;
      if ( g_get_monotonic_time () - nsp_pending_press.time < 1000000
	   && window_list_search_new(nsp_pending_press.win) == nsp_pending_press.gc
	   && ( win == -1 || nsp_pending_press.win == win ) )
	{
	  *iwin = nsp_pending_press.win; *x1 = nsp_pending_press.x; *yy1 = nsp_pending_press.y;
	  *ibutton = nsp_pending_press.id; *imask = nsp_pending_press.state;
	  goto end;
	}
    }

  if ( change_cursor ) nsp_change_cursor(Xgc,win,wincount,1);

  /* save info in local variable  */
  rec_info = nsp_event_info;
  /* set info */
  nsp_event_info.ok = 0 ;
  nsp_event_info.getrelease = getrelease ;
  nsp_event_info.getmotion   = getmotion ;
  nsp_event_info.getmen     = (lstr == 0) ? FALSE : TRUE;
  nsp_event_info.getkey     = getkey;
  nsp_event_info.sci_click_activated = TRUE ;

  if ( nsp_event_info.getmen == TRUE )
    {
      /*  Check soft menu activation during xclick */
#ifdef  DEBUG_T
      ktmc=0;
#endif
      nsp_event_info.timer = g_timeout_add(100, (GSourceFunc) timeout_menu_check, Xgc);
      nsp_event_info.str   = str;
      nsp_event_info.lstr  = lstr; /* on entry it gives the size of str buffer */
    }

  /* A menu command which is already waiting is taken now: when mouse motion
   * events are asked for (xclick(getmotion=%t) in scicos) xclick is called
   * again after each motion event and the 100 ms timer above is destroyed
   * before it can fire, so a command could wait as long as the mouse moves.
   */
  if ( nsp_event_info.getmen == TRUE && dequeue_nsp_command(str,lstr) == OK )
    {
      nsp_event_info.ok = 1 ; nsp_event_info.x = 0 ; nsp_event_info.y = 0;
      nsp_event_info.button = -2; nsp_event_info.mask = 0;
      nsp_event_info.win = Xgc->CurWindow;
      found_menu = TRUE;
    }

#ifdef WITH_TK
  timer_tk=  g_timeout_add(100,  (GSourceFunc) timeout_tk , NULL);
#endif
#ifdef  DEBUG_T
  Sciprintf("enter the while \n");
#endif
  while ( found_menu == FALSE )
    {
      /* enter the gtk_main */
      nsp_gtk_main();
#ifdef  DEBUG_T
      Sciprintf("quit the main \n");
#endif
      /* be sure that gtk_main_quit was activated by proper event */
      if ( nsp_event_info.ok == 1 )
	{
	  if ( win == -1 || nsp_event_info.win == win  )
	    {
#ifdef  DEBUG_T
	      Sciprintf("quit the while loop\n");
#endif
	      break;
	    }
	}
    }

#ifdef WITH_TK
  g_source_remove(timer_tk);
#endif

  *x1 = nsp_event_info.x;
  *yy1 = nsp_event_info.y;
  *ibutton = nsp_event_info.button;
  *imask = nsp_event_info.mask;
  *iwin = nsp_event_info.win;

  /* Sciprintf("xfound %d %d %d\n",nsp_event_info.x,nsp_event_info.y,nsp_event_info.button);   */
  /* remove timer if it was set by us */
  if ( nsp_event_info.getmen == TRUE )  g_source_remove (nsp_event_info.timer);

  /* take care of recursive calls i.e restore info  */
  nsp_event_info = rec_info ;

  if ( change_cursor ) nsp_change_cursor(Xgc,win,wincount,0);

 end:
  return;

}


/* generates a pause, in micro-seconds */

#if defined(__STDC__) || defined(_IBMR2)
#include <unistd.h>  /* for usleep */
#endif

#ifdef HAVE_USLEEP
#define USLEEP(x) usleep(x)
#else
#ifdef HAVE_SLEEP
#define USLEEP(x) sleep(x/1000000)
#else
#define USLEEP(x) x
#endif
#endif

extern int nsp_check_events_activated(void);

static void xpause(int sec_time,int events)
{
  unsigned useconds = (unsigned) sec_time;
  if ( events == TRUE && nsp_check_events_activated() == TRUE )
    {
      /* nsp_event_pause need milliseconds */
      nsp_event_pause(useconds/1000) ;
    }
  else
    {
      USLEEP(useconds);
    }
}

/* set a flag for enabling or diabling
 * window destruction from delete or destroy ?
 */

static void xset_win_protect( BCG *gc, int val) { gc->private->protect=val;}

/* ici normalement on peut pas arreter la destruction */

static void sci_destroy_window (GtkWidget *widget,  BCG *gc)
{
  if ( gc->private->protect == TRUE )
    {
      xinfo(gc,"Cannot destroy window while acquiring zoom rectangle ");
    }
  if ( nsp_event_info.sci_click_activated == TRUE )
    {
      nsp_event_info.ok =1 ;  nsp_event_info.win=  gc->CurWindow; nsp_event_info.x = 0 ;  nsp_event_info.y = 0;
      nsp_event_info.button = -100;
      delete_window(gc,gc->CurWindow);
      nsp_gtk_main_quit();
    }
  else
    {
      delete_window(gc,gc->CurWindow);
    }
}

/* ici avec la valeur renvoyée on peut décider de detruire ou pas */

#if GTK_CHECK_VERSION(4,0,0)
/* "close-request": the window is destroyed by delete_window, TRUE is
 * returned to stop the default handler.
 */
static gboolean sci_delete_window (GtkWindow *widget, BCG *gc)
#else
static gboolean sci_delete_window (GtkWidget *widget, GdkEventKey *event,  BCG *gc)
#endif
{
  if ( gc->private->protect == TRUE )
    {
      xinfo(gc,"Cannot destroy window while acquiring zoom rectangle ");
      return TRUE;
    }
  if ( nsp_event_info.sci_click_activated == TRUE )
    {
      nsp_event_info.ok =1 ;  nsp_event_info.win=  gc->CurWindow; nsp_event_info.x = 0 ;  nsp_event_info.y = 0;
      nsp_event_info.button = -100;
      delete_window(gc,gc->CurWindow);
      nsp_gtk_main_quit();
    }
  else
    delete_window(gc,gc->CurWindow);
#if GTK_CHECK_VERSION(4,0,0)
  return TRUE;
#else
  return FALSE;
#endif
}

/*
 * writes a message in the info widget associated to the current scilab window
 */

#define MAXPRINTF 512

static void xinfo(BCG *Xgc,char *format,...)
{
  /* Extended call for C calling */
  /* Arg args[1];*/
  va_list ap;
  char buf[MAXPRINTF];
  va_start(ap,format);
  (void ) vsprintf(buf, format, ap );
  va_end(ap);
  if ( Xgc != (BCG *) 0 && Xgc->private->CinfoW != NULL)
    {
      gtk_statusbar_pop ((GtkStatusbar *) Xgc->private->CinfoW, 1);
      gtk_statusbar_push ((GtkStatusbar *) Xgc->private->CinfoW, 1,buf);
      gtk_widget_set_visible (Xgc->private->CinfoW, TRUE);
    }
}

/* delete the graphic window given a graphic
 * context or the window id @intnum.
 *
 */

static void delete_window(BCG *dd,int intnum)
{
  NspFigure *F;
  BCG *winxgc= dd;
  int top_count;
  if ( dd == NULL)
    {
      if ((winxgc = window_list_search(intnum)) == NULL) return;
    }

  /* delete the associated figure */
  F =  dd->figure;
  if ( F != NULL)
    {
      NspFigure *cF;
      /* Note that because of ref_count the figure may not
       * be destroyed, thus we need to clear Figure Xgc
       */
      F->obj->Xgc = NULL;
      cF = nsp_get_current_figure();
      if ( cF != NULL && cF->obj ==  F->obj )
	nsp_unset_current_figure();
      nsp_figure_destroy(F);
    }

  /* I delete the pixmap and the widget */
  if ( winxgc->CurPixmapStatus == 1 )
    {
      /* switch to non extra pixmap mode */
      cairo_surface_destroy(winxgc->private->extra_pixmap);
      winxgc->private->extra_pixmap = NULL;
      winxgc->private->drawable = NULL;
      winxgc->CurPixmapStatus = 0;
    }
  if ( winxgc->private->extra_pixmap != NULL)
    {
      /* we can have a non null extra_pixmap */
      cairo_surface_destroy(winxgc->private->extra_pixmap);
    }
  /* deconnect handlers */
  scig_deconnect_handlers(winxgc);
  /* backing store private->pixmap */
  if (winxgc->private->pixmap != NULL)
    {
      cairo_surface_destroy(winxgc->private->pixmap);
    }
  /* destroy top level window if it is not shared by other graphics  */
  top_count = window_list_search_toplevel(winxgc->private->window);
  if ( top_count <= 1)
    {
      if ( winxgc->private->window != NULL)
	{
	  nsp_widget_destroy(winxgc->private->window);
	}
    }
  else
    {
      GtkWidget *father;
      gtk_widget_set_visible (GTK_WIDGET(winxgc->private->drawing), FALSE);
      gtk_widget_set_visible (GTK_WIDGET(winxgc->private->scrolled), FALSE);
      gtk_widget_set_visible (GTK_WIDGET(winxgc->private->CinfoW), FALSE);
      gtk_widget_set_visible (GTK_WIDGET(winxgc->private->vbox), FALSE);
      father = gtk_widget_get_parent(GTK_WIDGET(winxgc->private->vbox));
      nsp_container_remove (father,GTK_WIDGET(winxgc->private->vbox));
    }
  /* free gui private area */
  if ( winxgc->private->q_colors != NULL)
    {
      if (g_queue_is_empty (winxgc->private->q_colors))
	{
	  /* When q_colors is empty then colors can be freed they
	   * correspond to colors initialy allocated and not to
	   * colors from a colormap
	   */
	  if ( winxgc->private->a_colors != NULL)
	    {
	      nsp_matrix_destroy(winxgc->private->a_colors);
	      winxgc->private->a_colors= NULL;
	    }
	}
      else
	{
	  /* Sciprintf("The q_colors is not empty \n"); */
	}
      g_queue_free( winxgc->private->q_colors);
    }
  else
    {
      if ( winxgc->private->a_colors != NULL)
	nsp_matrix_destroy(winxgc->private->a_colors);
      winxgc->private->a_colors= NULL;
    }
  /* free data associated to menus */
  menu_entry_delete(winxgc->private->menu_entries);
  if (winxgc->private->gcursor != NULL)
    {
      g_object_unref (G_OBJECT(winxgc->private->gcursor));
      winxgc->private->gcursor= NULL;
    }
  if (winxgc->private->ccursor != NULL)
    {
      g_object_unref (G_OBJECT(winxgc->private->ccursor));
      winxgc->private->ccursor= NULL;
    }
  if (winxgc->private->extra_cursor != NULL)
    {
      g_object_unref (G_OBJECT(winxgc->private->extra_cursor));
      winxgc->private->extra_cursor= NULL;
    }
  /*
  if (winxgc->private->stdgc != NULL)g_object_unref(winxgc->private->stdgc);
  if (winxgc->private->wgc != NULL)g_object_unref(winxgc->private->wgc);
  */
  nsp_fonts_finalize(winxgc);
  FREE(winxgc->private);
  /* remove current window from window list */
  window_list_remove(intnum);
}


static void scig_deconnect_handlers(BCG *winxgc)
{
  int n=0;
  if ( winxgc->private->window == NULL ) return;

#if GTK_CHECK_VERSION(4,0,0)
  n+=g_signal_handlers_disconnect_by_func(winxgc->private->drawing,
					  G_CALLBACK( resize_event), (gpointer) winxgc);
#else
  n+=g_signal_handlers_disconnect_by_func(winxgc->private->drawing,
					  G_CALLBACK( configure_event), (gpointer) winxgc);
#endif
  n+=g_signal_handlers_disconnect_by_func((winxgc->private->window),
					  G_CALLBACK(  sci_destroy_window ), (gpointer) winxgc);
  n+=g_signal_handlers_disconnect_by_func((winxgc->private->window),
					  G_CALLBACK(sci_delete_window), (gpointer) winxgc);
  n+=nsp_graphic_controllers_disconnect(winxgc);
  n+=g_signal_handlers_disconnect_by_func((winxgc->private->drawing),
					  G_CALLBACK( realize_event), (gpointer) winxgc);
}




/**
 * nsp_event_pause:
 * @number:
 *
 * make a pause of @number milliseconds and if flag is true
 * gtk_events are activated during the pause.
 *
 **/

static gint timeout_pause (void *data)
{
  nsp_gtk_main_quit();
  return TRUE;
}

extern void controlC_handler (int sig);
static void controlC_handler_pause(int sig)
{
  timeout_pause (NULL);
}

static void nsp_event_pause(int number)
{
  guint tid;
  signal(SIGINT,controlC_handler_pause);
  tid=g_timeout_add(number,(GSourceFunc) timeout_pause, NULL);
  nsp_gtk_main();
  g_source_remove(tid);
  signal(SIGINT,controlC_handler);
}

/* a scicos palette block (a tree model row with 4 columns: icon, name
 * and two ids) dropped at position (x1,y1) of the drawing area @widget.
 * Returns %TRUE if the drop is accepted.
 */

static int nsp_drop_tree_row(GtkWidget *widget, GtkTreeModel *tree_model, GtkTreePath *path,
			     int x1, int y1)
{
  GtkTreeIter iter;
  BCG *Xgc;
  static char buf[512];
  const gchar *bname;
  gchar name[256];
  int ids[2],winnum;
  double pt[2];
  GType mtype;
  GValue value = { 0, };
  int col=1;
  if ( gtk_tree_model_get_n_columns(tree_model) != 4 ) return FALSE;
  if ( ! gtk_tree_model_get_iter(tree_model, &iter, path)) return FALSE;
  /* column one is the block name */
  gtk_tree_model_get_value(tree_model,&iter ,col, &value);
  mtype = G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(&value));
  if ( mtype != G_TYPE_STRING )
    {
      g_value_unset(&value);
      return FALSE;
    }
  bname = g_value_get_string(&value);
  strncpy(name,bname,255); name[255]='\0';
  g_value_unset(&value);
  for (col = 2 ; col < 4; col++)
    {
      gtk_tree_model_get_value(tree_model,&iter ,col, &value);
      mtype = G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(&value));
      if ( mtype != G_TYPE_DOUBLE )
	{
	  g_value_unset(&value);
	  return FALSE;
	}
      ids[col-2] = g_value_get_double(&value);
      g_value_unset(&value);
    }
  winnum = window_list_search_from_drawing(widget);
  if ( winnum == -1 ) return FALSE;
  Xgc = window_list_search(winnum);
  if ( nsp_new_graphics() == TRUE)
    nsp_get_point_axes(Xgc,x1,y1,pt);
  else
    scale_i2f(Xgc->scales,pt,pt+1,&x1,&y1,1);
  sprintf(buf,"PlaceDropped_info([%5.3f,%5.3f],%d,%d,%d,'%s')\n",
	  pt[0],pt[1],ids[0],ids[1],winnum,name);
  enqueue_nsp_command(buf);
  return TRUE;
}

#if GTK_CHECK_VERSION(4,0,0)

static gboolean target_drop (GtkDropTarget *target, const GValue *value,
			     double x, double y, gpointer data)
{
  GtkTreeModel *tree_model;
  GtkTreePath *path;
  GtkWidget *widget = gtk_event_controller_get_widget (GTK_EVENT_CONTROLLER (target));
  int ok = FALSE;
  if ( gtk_tree_get_row_drag_data (value, &tree_model, &path) )
    {
      ok = nsp_drop_tree_row (widget, tree_model, path, (int) x, (int) y);
      gtk_tree_path_free (path);
    }
  return ok;
}

#else

static void
target_drag_data_received  (GtkWidget          *widget,
			    GdkDragContext     *context,
			    gint                x,
			    gint                y,
			    GtkSelectionData   *data,
			    guint               info,
			    guint               time)
{
  GdkAtom data_target = gtk_selection_data_get_target(data);
  if (gtk_drag_get_source_widget (context) == widget)
    {
      /* we stop if the drag was initiated by us */
      g_signal_stop_emission_by_name (widget, "drag-data-received");
      return;
    }
  if (data_target == gdk_atom_intern ("GTK_TREE_MODEL_ROW",FALSE ))
    {
      /* used when draging an icon from a scicos palette
       * the associated model row is transmited through drag and drop
       */
      GtkTreeModel     *tree_model;
      GtkTreePath      *path;
      if ( gtk_tree_get_row_drag_data (data,&tree_model,&path))
	{
	  int x1,y1,ok;
	  nsp_drawing_pointer_position(widget, gdk_drag_context_get_device (context), &x1, &y1);
	  ok = nsp_drop_tree_row (widget, tree_model, path, x1, y1);
	  gtk_tree_path_free (path);
	  gtk_drag_finish (context, ok, FALSE, time);
	  return;
	}
    }
  gtk_drag_finish (context, FALSE, FALSE, time);
}

#endif

#if 0
static gboolean
target_drag_drop(GtkWidget *widget, GdkDragContext *context,
		      gint x, gint y, guint time)
{
  Sciprintf("drop received\n");
  if (gtk_drag_get_source_widget(context) != NULL) {
    /* we only accept drops from the same instance of the application,
     * as the drag data is a pointer in our address space */
    return TRUE;
  }
  gtk_drag_finish (context, FALSE, FALSE, time);
  return FALSE;
}
#endif

#if 0
static void
target_drag_data_get  (GtkWidget        *widget,
		       GdkDragContext   *context,
		       GtkSelectionData *selection_data,
		       guint             info,
		       guint             time,
		       void              *args)
{
  Sciprintf("xx drag_data_get\n");
  /*
  if ((data->length >= 0) && (data->format == 8))
    {
      g_print ("Received \"%s\" in trashcan\n", (gchar *)data->data);
      gtk_drag_finish (context, TRUE, FALSE, time);
      return;
    }
  gtk_drag_finish (context, FALSE, FALSE, time);
  */
}
#endif
