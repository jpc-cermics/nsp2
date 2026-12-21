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
 */

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "nsp/math.h"
#include "nsp/object.h"
#include "nsp/plist.h"
#include "nsp/sciio.h"
#include "nsp/stack.h"
#include "nsp/smatrix.h"

/**
 * DefScivprintf:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * Default function used for printing. This function
 * should not be used directly but through Scivprintf
 *
 * Returns: an integer
 **/

static int  DefScivprintf(const char *fmt, va_list ap)
{
  return  vprintf(fmt, ap );
}

/*
 * Output state of an interpreter: each nsp interpreter (see thread_eval)
 * has its own output function, string and file redirections, diary
 * and lasterror. The state is stored in the interpreter table (Stack.c)
 * and allocated on first use. Switching the current interpreter
 * (nsp_interp_set_id) thus switches the whole output state.
 */

#define SIO_BUFSIZE 2048

typedef struct _nsp_interp_io nsp_interp_io;

struct _nsp_interp_io {
  IOVFun vprintf;             /* function used by Sciprintf */
  int count;                  /* redirection to a string matrix */
  char buf[SIO_BUFSIZE+1];
  NspSMatrix *print_string;
  FILE *print_file;           /* redirection to a file */
  FILE *diary_file;           /* diary */
  int diary_echo_out;         /* normal out when diary is on ? */
  int diary_echo_exprs;       /* echo the nsp code  ? */
  NspSMatrix *lasterror;      /* last error messages */
  int echo_input_line;
  int cap_count;              /* output capture (see thread_eval) */
  char cap_buf[SIO_BUFSIZE+1];
  NspSMatrix *capture;
};

static nsp_interp_io nsp_interp_io_fallback = { DefScivprintf, 0, "", NULL, NULL, NULL, TRUE, FALSE, NULL, FALSE, 0, "", NULL};

static nsp_interp_io *nsp_io_get(void)
{
  void **slot = nsp_interp_io_slot();
  if ( *slot == NULL )
    {
      nsp_interp_io *io;
      if ((io = calloc(1,sizeof(nsp_interp_io))) == NULL) return &nsp_interp_io_fallback;
      io->vprintf = DefScivprintf;
      io->diary_echo_out = TRUE;
      *slot = io;
    }
  return *slot;
}

/**
 * nsp_interp_io_free:
 * @data: output state of an interpreter
 *
 * releases the output state of an interpreter. The diary
 * and print files are not closed.
 **/

void nsp_interp_io_free(void *data)
{
  nsp_interp_io *io = data;
  if ( io == NULL || io == &nsp_interp_io_fallback ) return;
  if ( io->print_string != NULL ) nsp_smatrix_destroy(io->print_string);
  if ( io->lasterror != NULL ) nsp_smatrix_destroy(io->lasterror);
  if ( io->capture != NULL ) nsp_smatrix_destroy(io->capture);
  free(io);
}

/*
 * Scivprintf:
 *
 * a variable set to the default function used for
 * printing. This variable can be changed using SetScilabIO().
 */

/* thread local: secondary interpreter threads redirect their output */

/**
 * Sciprintf:
 * @fmt: The  format  string
 * @...: format arguments
 *
 * This function is similar to function printf(format,args,....) and
 * should be used for nsp output. Sciprintf() redirect output to
 * the function Scivprintf(). Scivprintf is by default set to
 * DefScivprintf() but using the function SetScilabIO() this default value can
 * be changed.
 */

int Sciprintf (const char *fmt, ...)
{
  int n;
  va_list ap;
  va_start(ap,fmt);
  n= nsp_io_get()->vprintf(fmt, ap );
  va_end(ap);
  return n;
}

/**
 * Sciprintf1:
 * @indent: integer giving level of indentation
 * @fmt: The  format  string
 * @...: format arguments
 *
 * Similar to function Sciprintf, with an extra
 * parameter giving a level of indentation.
 *
 */

int  Sciprintf1 (int indent,const char *fmt,...)
{
  int i,n;
  va_list ap;
  va_start(ap,fmt);
  for (i=0 ; i < indent ; i++) Sciprintf(" ");
  n=  nsp_io_get()->vprintf( fmt, ap );
  va_end(ap);
  return n+indent;
}

/**
 * Sciprintf2:
 * @indent: integer giving level of indentation
 * @str: string to be used for printing a white space
 * @fmt: The  format  string
 * @...: format arguments
 *
 * Similar to function Sciprintf, with an extra
 * parameter giving a level of indentation and a 
 * parameter giving the string used for printing a white space
 *
 */

int  Sciprintf2 (int indent,const char *str,const char *fmt,...)
{
  int i,n;
  va_list ap;
  va_start(ap,fmt);
  for (i=0 ; i < indent ; i++) Sciprintf("%s",str);
  n=  nsp_io_get()->vprintf( fmt, ap );
  va_end(ap);
  return n+indent;
}

/**
 * do_printf_stdout:
 * @ignore:
 * @fmt:
 * @:
 *
 * used in do_printf for stream stdout when
 * we are using a texview widget as terminal.
 * In a standard xterm this is not necessary.
 *
 * Returns:
 **/

int do_printf_stdout(const FILE *ignore,const char *fmt, ...)
{
  int n;
  va_list ap;
  va_start(ap,fmt);
  n= nsp_io_get()->vprintf(fmt, ap );
  va_end(ap);
  return n;
}


/**
 * scidebug:
 * @indent: integer giving level of indentation
 * @fmt: The  format  string
 * @...: format arguments
 *
 * used for printing debug messages during parsing.
 *
 */

int scidebug(int indent,char *fmt,...)
{
  int j,n;
  va_list ap;
  va_start(ap,fmt);
  Sciprintf("\n%d",indent);
  for ( j=0; j < indent; j++) Sciprintf("|");
  n= nsp_io_get()->vprintf( fmt, ap );
  va_end(ap);
  return n;
}


/**
 * SetScilabIO:
 * @F: a function used for printing.
 *
 * This function is used to change the default function used
 * for printing. When called with NULL argument default value is restored.
 *
 * Returns: previously used function.
 **/

IOVFun SetScilabIO(IOVFun F)
{
  IOVFun g = nsp_io_get()->vprintf;
  if ( F == NULL)
    nsp_io_get()->vprintf = DefScivprintf;
  else
    nsp_io_get()->vprintf = F;
  return g;
}

/**
 * DefScifprintf:
 * @f: a file descriptor
 * @fmt: The  format  string
 * @...: format arguments
 *
 * similar to function fprintf(file,format,args,....)
 * for nsp output.
 */

static int  DefScifprintf (FILE *f,const char *fmt,...)
{
  int n;
  va_list ap;
  va_start(ap,fmt);
  n = vfprintf(f, fmt, ap );
  va_end(ap);
  return n;
}

/**
 * SetScifprintf:
 * @F: a function used for printing in a file.
 *
 * This function is used to change the current function used
 * for printing in a file.
 *
 * Returns: previously used function
 **/

IOFun2 Scifprintf = DefScifprintf;

IOFun2 SetScifprintf(IOFun2 F)
{
  IOFun2 g = Scifprintf;
  if ( F == NULL)
    Scifprintf = DefScifprintf;
  else
    Scifprintf = F;
  return g;
}

/*
 * redirection of nsp print routine in order to
 * print in a row string matrix
 * the string matrix is created if nsp_print_string
 * is NULL;
 * XXX: buf could be dynamically enlarged
 *
 */


/**
 * Sciprint2string:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * This function can be given as argument to  SetScilabIO()
 * in order to redirect printing to a NspSMatrix  nsp_print_string.
 *
 *
 * Returns: an integer.
 **/


static int nsp_print_to_smatrix(int *count, char *buf, NspSMatrix **S,const char *fmt, va_list ap)
{
  char *line;
  int n,i;
  n= vsnprintf(buf+*count,Max(0,SIO_BUFSIZE-*count), fmt, ap );
  if ((line = strchr(buf+*count,'\n')) != NULL)
    {
      *line = '\0';
      if ( *S == NULL)
	*S = nsp_smatrix_create_with_length(NVOID,0,0,-1);
      if ( *S != NULL)  nsp_row_smatrix_append_string(*S,buf);
      for ( i = 0 ; i < n -( line-(buf+*count))-1 ; i++) buf[i]= *(line+1+i);
      *count=  n -( line-(buf+*count))-1;
      buf[*count]='\0';
    }
  else
    {
      *count+=n;
      *count=Min(*count,SIO_BUFSIZE);
    }
  return n;
}

int  Sciprint2string(const char *fmt, va_list ap)
{
  nsp_interp_io *io = nsp_io_get();
  return nsp_print_to_smatrix(&io->count,io->buf,&io->print_string,fmt,ap);
}

/**
 * nsp_print_capture:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * This function can be given as argument to SetScilabIO()
 * in order to capture the output of an interpreter in a string matrix.
 * Contrary to Sciprint2string() which is used temporarily by
 * many functions, the capture is not affected by nested
 * uses of Sciprint2string(). See nsp_print_capture_reset().
 *
 * Returns: an integer.
 **/

int nsp_print_capture(const char *fmt, va_list ap)
{
  nsp_interp_io *io = nsp_io_get();
  return nsp_print_to_smatrix(&io->cap_count,io->cap_buf,&io->capture,fmt,ap);
}

/**
 * nsp_print_capture_reset:
 *
 * returns the string matrix containing the captured output
 * (including a last incomplete line) and resets the capture.
 *
 * Returns: a #NspSMatrix or %NULL
 **/

NspSMatrix *nsp_print_capture_reset(void)
{
  nsp_interp_io *io = nsp_io_get();
  NspSMatrix *res;
  if ( io->cap_count != 0 )
    {
      if ( io->capture == NULL)
	io->capture = nsp_smatrix_create_with_length(NVOID,0,0,-1);
      if ( io->capture != NULL) nsp_row_smatrix_append_string(io->capture,io->cap_buf);
    }
  io->cap_count = 0;
  io->cap_buf[0] = '\0';
  res = io->capture;
  io->capture = NULL;
  return res;
}

/**
 * Sciprint2string_reset:
 *
 * returns the string matrix containing the output redirection.
 * And reset the variable nsp_print_string to NULL.
 *
 * Returns: the value of nsp_print_string
 **/

NspObject *Sciprint2string_reset(void)
{
  NspSMatrix *res;
  nsp_interp_io *io = nsp_io_get();
  if ( io->count != 0 ) Sciprintf("\n");
  res = io->print_string;
  io->print_string = NULL;
  return (NspObject *) res;
}

/**
 * Sciprint_file:
 * @f: a FILE
 *
 * sets the file that will be used as output file by
 * Sciprint2file() function.
 *
 * Returns: previous value of nsp_print_file
 **/


FILE * Sciprint_file(FILE *f)
{
  FILE * ret = nsp_io_get()->print_file;
  nsp_io_get()->print_file = f;
  return ret;
}

/**
 * Sciprint2file:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * This function can be given as argument to  SetScilabIO()
 * in order to redirect printing to nsp_print_file.
 *
 *
 * Returns: an integer.
 **/

int Sciprint2file(const char *fmt, va_list ap)
{
  return (nsp_io_get()->print_file != NULL) ? vfprintf(nsp_io_get()->print_file, fmt, ap ) : 0;
}

/*
 * a diary redirection
 *
 */


FILE * Sciprint_set_diary(FILE *f,int diary_echo_out, int diary_echo_exprs )
{
  FILE *f1 =   nsp_io_get()->diary_file;
  nsp_io_get()->diary_file = f;
  nsp_io_get()->diary_echo_out = diary_echo_out;
  nsp_io_get()->diary_echo_exprs = diary_echo_exprs;
  return f1;
}

/**
 * Sciprint_diary:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * This function can be given as argument to  SetScilabIO()
 * in order to add a diary redirection for nsp output.
 *
 *
 * Returns: an integer.
 **/

int Sciprint_diary(const char *fmt, va_list ap)
{
  int n=0;
  /* to standard output */
  if ( nsp_io_get()->diary_echo_out ) n=DefScivprintf(fmt,ap);
  /* to diary file */
  if ( nsp_io_get()->diary_file)  vfprintf(nsp_io_get()->diary_file, fmt, ap );
  return n;
}

/**
 * Sciprint_diary_only:
 * @fmt: a string
 * @ap: variable list of arguments
 *
 * This function is used in the parser to echo parsed 
 * expressions. 
 *
 *
 * Returns: an integer.
 **/

int Sciprint_diary_only (const char *fmt,...)
{
  int n=0;
  va_list ap;
  if ( nsp_io_get()->diary_echo_exprs == TRUE &&  nsp_io_get()->diary_file != NULL && ! user_pref.latex  )
    {
      va_start(ap,fmt);
      n=vfprintf(nsp_io_get()->diary_file, fmt, ap );
      va_end(ap);
    }
  return n;
}

/**
 * nsp_diary_print_plist:
 * @L: a #PList 
 * 
 * used to print in the diary file the current expression 
 * before evaluation. 
 * 
 **/

void nsp_diary_print_plist(PList L)
{
  int indent=0, color=TRUE, space = FALSE,columns=90;
  int target = ( user_pref.latex ) ? 3 : 4;
  if ( nsp_io_get()->diary_echo_exprs && user_pref.latex &&  nsp_io_get()->diary_file != NULL)
    {
      Sciprintf("%s\n","\\begin{Verbatim}[commandchars=\\\\\\{\\}]");
      Sciprintf("%s","-nsp->");
      nsp_plist_pretty_print(L,indent,color,target,space, columns);
      Sciprintf("%s\n","\\end{Verbatim}");
    }
}

/**
 * Sciprint_diary_on:
 *
 * check if a diary redirection is active.
 *
 * Returns: %TRUE or %FALSE.
 **/

int Sciprint_diary_on(void)
{
  return (nsp_io_get()->diary_file != NULL);
}

/*
 * Scierror :  Default value DefSciprintf
 *   similar to function printf(format,args,....)
 *   for Scilab error output
 *   SetScilabError : function which can be used to
 *               change scilab Scierror function
 */


int  def_nsp_error_vprintf(const char *fmt, va_list ap)
{
  const int size=256;
  char buf[size];
  int n;
  n=  vsnprintf(buf,size, fmt, ap );
  if ( n > -1 )
    {
      Stack *stack = nsp_get_stack();
      nsp_row_smatrix_append_string((NspSMatrix *) stack->val->error_msg,buf);
    }
  return 0;
}

IOVFun  nsp_error_vprintf = def_nsp_error_vprintf ;

/* to be used at init time
 */

int  nsp_error_vprintf_basic(const char *fmt, va_list ap)
{
  const int size=256;
  char buf[size];
  int n;
  n=  vsnprintf(buf,size, fmt, ap );
  if ( n > -1 )
    {
      printf("%s",buf);
    }
  return 0;
}

IOVFun nsp_set_error_io_basic()
{
  IOVFun g = nsp_error_vprintf;
  nsp_error_vprintf = nsp_error_vprintf_basic;
  return g;
}


/**
 * SetScilabErrorIO:
 * @F: a function used for error printing.
 *
 * This function is used to change the default function used
 * for error printing. When called with NULL argument default value is restored.
 *
 * Returns: previously used function.
 **/

IOVFun SetScilabErrorIO(IOVFun F)
{
  IOVFun g = nsp_error_vprintf;
  if ( F == NULL)
    nsp_error_vprintf = def_nsp_error_vprintf ;
  else
    nsp_error_vprintf = F;
  return g;
}

/**
 * Scierror:
 * @fmt: The  format  string
 * @...: format arguments
 *
 * This function is similar to function printf(format,args,....) and
 * should be used for nsp error output. Sciprintf() redirect output to
 * the function nsp_error_vprintf(). nsp_error_vprintf is by default set to
 * def_nsp_error_vprintf() but using the function SetScilabErrorIO() this default value can
 * be changed.
 */

int Scierror(const char *fmt,...)
{
  va_list ap;
  va_start(ap,fmt);
  nsp_error_vprintf(fmt,ap);
  va_end(ap);
  return 0;
}

/**
 * nsp_error_message_show:
 * @void:
 *
 * Print and then clear error message
 **/

void nsp_error_message_show(void)
{
  Stack *stack = nsp_get_stack();
  if ( ((NspSMatrix *) stack->val->error_msg)->mn != 0 )
    {
      int i;
      /* in texmacs mode (also used by the jupyter kernel) errors are sent 
       * on a separate channel.
       */
      if ( nsp_from_texmacs() == TRUE ) Sciprintf("\002channel:error\005");
      for ( i = 0 ; i < ((NspSMatrix *) stack->val->error_msg)->mn; i++)
	Sciprintf("%s",((NspSMatrix *) stack->val->error_msg)->S[i]);
      if ( nsp_from_texmacs() == TRUE ) Sciprintf("\005");
      nsp_smatrix_resize((NspSMatrix *) stack->val->error_msg,0,0);
    }
}

/**
 * nsp_error_message_clear:
 * @void:
 *
 * clear an error message if any.
 **/

void nsp_error_message_clear(void)
{
  Stack *stack = nsp_get_stack();
  if ( ((NspSMatrix *)stack->val->error_msg)->mn != 0 )
    {
      nsp_smatrix_resize((NspSMatrix *) stack->val->error_msg,0,0);
    }
}


/**
 * nsp_error_message_to_lasterror:
 * @void:
 *
 * copy recorded error messages to lasterror and clear
 * error message.
 *
 **/

void nsp_error_message_to_lasterror(void)
{
  Stack *stack = nsp_get_stack();
  int i;
  if ( nsp_io_get()->lasterror== NULLSMAT )
    {
      nsp_io_get()->lasterror =  nsp_smatrix_create(NVOID,0,0,NULL,0);
    }
  else
    {
      /* keep previous messages */
      /* nsp_smatrix_resize(lasterror,0,0); */
    }
  if ( nsp_io_get()->lasterror != NULLSMAT )
    for ( i = 0 ; i < ((NspSMatrix *)stack->val->error_msg)->mn; i++)
      nsp_row_smatrix_append_string(nsp_io_get()->lasterror,((NspSMatrix *)stack->val->error_msg)->S[i]);
  nsp_smatrix_resize((NspSMatrix *) stack->val->error_msg,0,0);
}


/**
 * nsp_lasterror_get:
 *
 * returns the value of lasterror
 *
 * Returns: a NspSMatrix.
 **/

NspSMatrix *nsp_lasterror_get(void)
{
  return nsp_io_get()->lasterror;
}

/**
 * nsp_lasterror_steal:
 *
 * returns the value of lasterror and resets lasterror to %NULL.
 * The caller becomes the owner of the returned matrix (which can be %NULL).
 *
 * Returns: a NspSMatrix or %NULL.
 **/

NspSMatrix *nsp_lasterror_steal(void)
{
  NspSMatrix *ret = nsp_io_get()->lasterror;
  nsp_io_get()->lasterror = NULLSMAT;
  return ret;
}

/**
 * nsp_lasterror_clear:
 *
 * reset lasterror to a 0x0 string matrix.
 *
 **/

void nsp_lasterror_clear(void)
{
  if ( nsp_io_get()->lasterror != NULLSMAT )
    nsp_smatrix_resize(nsp_io_get()->lasterror,0,0);
}

/*
 * functions to handle echo of typed scilab commands
 */

static int echo_mode = TRUE;
static int reading = FALSE;

void set_echo_mode(int mode)
{
  echo_mode = mode;
}

int get_echo_mode(void)
{
  return(echo_mode);
}

/*
 * functions to handle echo of typed scilab commands
 */

void set_is_reading(int mode)
{
  reading = mode;
}

int get_is_reading(void)
{
  return(reading);
}

/*
 * functions to handle echo of typed scilab commands
 *
 */


int nsp_set_echo_input_line(int val)
{
  int val1 =  nsp_io_get()->echo_input_line ;
  nsp_io_get()->echo_input_line = val;
  return val1;
}

int nsp_get_echo_input_line(void)
{
  return nsp_io_get()->echo_input_line;
}
