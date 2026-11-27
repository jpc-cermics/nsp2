dnl Process this file with autoconf to produce a configure script.
## Copyright Enpc

AC_REVISION($Revision$)dnl
AC_INIT([nsp],[1.5])
DATE=`date +%Y-%m-%d`
SCIDIR=`pwd`
AC_CONFIG_AUX_DIR(config)
AC_CONFIG_MACRO_DIR(config)
AC_CONFIG_HEADERS([src/include/nsp/config.h])
AH_BOTTOM([#include "nsp/package_undef.h"])
AM_INIT_AUTOMAKE

dnl Get system type
dnl use "config.guess" and "config.sub" from directory "config"
AC_CANONICAL_HOST

# default prefix
ac_default_prefix=/usr/local

#################################
## all the --with-* argument help
#################################

AC_ARG_ENABLE(wall,
    [  --disable-wall          do not use Wall compilation option (for gcc g77) ])

AC_ARG_ENABLE(debug,
    [  --disable-debug         do not use g compilation option (for gcc g77) ])

AC_ARG_ENABLE(optimize,
    [  --disable-optimize      do not optimize ])

AC_ARG_ENABLE(pg,
    [  --enable-pg             use -pg compilation option])

AC_ARG_ENABLE(fpic,
    [  --enable-fpic           use fpic compilation option])

AC_ARG_WITH(nsp-pvm,
    [  --with-nsp-pvm          prefer local pvm version to a preinstalled one ])

AC_ARG_WITH(tcltk,
    [  --with-tcltk            add tcl-tk detection ])

AC_ARG_WITH(fink,
    [  --with-fink             use /sw for searching packages (default=no) ])

AC_ARG_WITH(macports,
    [  --with-macports         use /opt/local for searching (default=no) ])

AC_ARG_WITH(brew,
    [  --with-brew             use /usr/local for searching (default=no) ])

AC_ARG_WITH(openmp,
    [  --with-openmp           use gcc openmp flags (default=no) ])

AC_ARG_WITH(addedf2c,
    [  --with-addedf2c         build a local f2c (src/f2c)])

AC_ARG_WITH(maxpluslib,
    [  --with-maxpluslib       add maxplus lib ])

AC_ARG_WITH(amoscephes,
    [  --with-amoscephes       add amoscephes lib ])

AC_ARG_WITH(gi,
    [  --with-gi               add  gobject-introspection lib (default=no) ])

AC_ARG_WITH(gtk3,
    [  --with-gtk3             prefer gtk3 to gtk2 (default value)])

AC_ARG_WITH(gtk2,
    [  --with-gtk2             prefer gtk2 to gtk3 ])

#########################################
## optional packages which can be omited
#########################################

AC_ARG_WITH(pvm,
    [  --without-pvm           do not compile with PVM library ])

AC_ARG_WITH(opengl,
    [  --without-opengl        do not compile with opengl support ])

AC_ARG_WITH(sndfile,
    [  --without-sndfile       do not compile with sndfile support ])

AC_ARG_WITH(portaudio,
    [  --without-portaudio     do not compile with portaudio support ])

AC_ARG_WITH(mongodb,
    [  --without-mongodb       do not compile with mongodb support ])

AC_ARG_WITH(gtkglext,
    [  --without-gtkglext      do not use Gtkglext widget for graphics ])

AC_ARG_WITH(fftw3,
    [  --without-fftw3         do not use fftw3 for fft but fftpack])

AC_ARG_WITH(clp,
    [  --without-clp           do not use clp linear programming solvers])

AC_ARG_WITH(gmp,
    [  --without-gmp           do not try to check for gmp])

AC_ARG_WITH(cairo,
    [  --without-cairo         do not compile with gtk/cairo as default driver ])

AC_ARG_WITH(graphviz,
    [  --without-graphviz      do not compile with graphviz package  ])

AC_ARG_WITH(glpk,
    [  --without-glpk          do not compile with glpk support ])

AC_ARG_WITH(suitesparse,
    [  --without-suitesparse  do not compile with suite-sparse support ])

AC_ARG_WITH(packages,
    [  --without-packages      do not compile with optional packages ])

AC_ARG_WITH(gtk,
    [  --without-gtk	       do not compile with graphics/gtk support ])

# deprecated

GRAPHICS_LIB_OLD=

# use gtk2 (the default is gtk3)

if test xx"$with_gtk2" = xx; then
   with_gtk3=yes
else
   with_gtk3=
fi

if test xx"$with_gtk3" = xx; then
   with_gtk3=no
else
   with_gtk3=yes
   AC_DEFINE(WITH_GTK3,[],[using gtk3])	
   with_gtkglext=no
fi

if test xx"$with_packages" = xx"no"; then
# do not use the optional packages 
    with_pvm=no
    with_sndfile=no
    with_portaudio=no
    with_mongodb=no
    with_gtkglext=no
    with_fftw3=no
    with_clp=no
    with_gmp=no
    with_graphviz=no
    with_glpk=no
    with_opengl=no
    with_suitesparse=no
    with_qhull=no
fi

###############################
## creating Path.incl if needed
###############################
#
# change scidir for mingw/cygwin

# AC_MSG_WARN([Value of host = $host ])

case "$host" in
  *-*-cygwin* |   *-*-mingw32*)
    SCIDIR=`echo $SCIDIR | sed -e 's+/cygdrive/\([[a-zA-Z]]*\)/+\1:/+g' `
    ;;
esac

if test -f Path.incl; then
  PATH_INCL=`cat Path.incl`
fi
if test "$PATH_INCL" != "SCIDIR=$SCIDIR"; then
  echo "creating Path.incl"
  cat << EOF > Path.incl
SCIDIR=$SCIDIR
EOF
fi

###############################
## get the version
###############################

NSP_VERSION=${PACKAGE_NAME}-${PACKAGE_VERSION}
NSP_HOST_TYPE=$host

########################
## removing and cleaning
########################

RM='rm -f'
FILES_TO_CLEAN='*.CKP *.ln *.BAK *.bak core errs ,* *~ *.a .emacs_* tags TAGS make.log MakeOut .*~ *.trace so_locations *.orig *.cos *.obj'

#####################################################
## macports or fink ?
#####################################################

if test xx"$with_fink" = xx; then
   with_fink=no
fi

if test xx"$with_macports" = xx; then
   with_macports=no
fi

if test xx"$with_brew" = xx; then
   with_brew=no
fi


case "$host" in
  *-*-darwin*)
    # activate brew if brew is not selected but found and ports is not selected 
    if test "$with_brew" = "no"; then
      # checks if anyway brew is accessible
      which -s brew
      if [[ $? = 0 ]] ; then
         # brew is found and not used. If macports is not used we force brew
         if test "$with_macports" = "no"; then
            AC_MSG_WARN([using brew path to search for packages since brew is found and macports is not selected])
            with_brew=yes
         fi
      fi
    fi
    
    # activate macports if macports is not selected but found and brew is not selected 
    if test "$with_macports" = "no"; then
      # checks if anyway ports is accessible
      which -s port
      if [[ $? = 0 ]] ; then
         # macports is found and not used. If brew is not used we force macports
         if test "$with_brew" = "no"; then
            AC_MSG_WARN([using macports path to search for packages since macports is found and brew is not selected])
            with_macports=yes
         fi
      fi
    fi
  ;;
esac

dnl this is done below after gtk detection
dnl GTK_OSX=""
dnl if test "$with_brew" = "yes"; then
dnl   AC_DEFINE(WITH_GTKOSX,[],[Gtk version with native OsX graphics])
dnl   GTK_OSX="yes"
dnl fi

#############################################
## Compilers and options according to machine
#############################################

# scilab script file in script directory: default is "scilab.g" for UNIX
#   for gcwin32 use "scilab-gcwin32.g"
NSP_SCRIPT=nsp.g
# Fortran program in src/sun: default is "fgetarg.f"
#   for HPUX use "fgetarg-hpux.f"
FGETARG=fgetarg
# For old Hp computer (9.x), used in "src/sun/Makefile.in"
#   for choosing the good file between link_std.c and link_SYSV.c
HPPA_OLD=
# Scilab main file: default is "mainsci.o" for UNIX
MAIN='mainsci.o'
# use cairo driver
PERICAIRO=
#
GUILIB=gtksci
# specific for gnome/gtk version
GZVT=
# a directory providing the xdr support
# used only for win32 target
#
LIBXDR_LOCAL=
LIBXDR=
LIBXDRA=
# objects files in src/menus: default is XOBJS for UNIX
#   for Win32 use WOBJS
MENUSOBJS=XOBJS
# use other malloc (in "src/sun" directory) for some 64 bits machines
MALLOC=
# USE_CDEC directives for Dec Alpha
FC_USE_CDEC=DEC
# want to build Scilab f2c too
if test "$with_addedf2c" = yes; then
  F2C_SUBDIR=f2c/src
else
  F2C_SUBDIR=
fi
# on windows target generating scripts for
# printing is useless
BLPR_SCRIPTS='$(BPROGRAMS)'
# on windows target when generating script
# cygdrive/xxx must be replaced by xxx:/
# for mingw32
SED_CYGDRIVE=
# subset of examples which are supposed to work
EXAMPLES_TESTS='$(SUBDIRS1) $(SUBDIRS2)'
# special stuff for cygwin in impdir
IMPPREF=S
IMPENV=
# strip executable (not to be done on darwin)
STRIP=strip
# src/system : use unix or win subdirectory
SYST_FILES=unix

dnl Checks for programs.

AC_LANG(C)
AC_PROG_CC
LT_PROG_RC
AC_PROG_CXX
AC_PROG_F77
AC_PROG_CPP
AC_PROG_INSTALL
AC_PROG_LN_S
AC_CHECK_TOOL(RANLIB, ranlib, :)
AC_CHECK_TOOL(AR, ar, :)

dnl Fortran libraries required for creating fortran
dnl shared libraries.  In particular this is needed
dnl for the lapack examples when using f2c.  This
dnl will set the FLIBS variable.

AC_F77_LIBRARY_LDFLAGS

# this is added for the cross-compilation
FLIBS_SH="${FLIBS}"

dnl echo CC=$CC
dnl echo F77=$F77
dnl echo CPP=$CPP
dnl echo CPPFLAGS=$CPPFLAGS
dnl echo CFLAGS=$CFLAGS
dnl echo FFLAGS=$FFLAGS
dnl echo CXX=$CXX
dnl echo CXXFLAGS=$CXXFLAGS
dnl echo LD=$LD      defined by
dnl echo LDFLAGS=$LDFLAGS
dnl echo GCC=$GCC
dnl echo G77=$GCC

############################################
# ieee flags (from gsl)
#############################################

save_cflags="$CFLAGS"
AC_CACHE_CHECK([for IEEE compiler flags], ac_cv_c_ieee_flags,
[
case "$host" in
    alpha*-*-*)
        if test X"$GCC" = Xyes ; then
            ieee_flags='-mieee -mfp-rounding-mode=d'
        else
            # This assumes Compaq's C compiler.
            ieee_flags='-ieee -fprm d'
        fi
        ;;
esac
if test X"$ieee_flags" != X ; then
  CFLAGS="$ieee_flags $CFLAGS"
  AC_COMPILE_IFELSE([AC_LANG_PROGRAM([[]], [[int foo;]])],[ac_cv_c_ieee_flags="$ieee_flags"],[ac_cv_c_ieee_flags="none"])
else
  ac_cv_c_ieee_flags="none"
fi])

if test "$ac_cv_c_ieee_flags" != "none" ; then
   CFLAGS="$ac_cv_c_ieee_flags $save_cflags"
else
   CFLAGS="$save_cflags"
fi


#####################################################
## openmp
#####################################################

if test xx"$with_openmp" = xx; then
   with_openmp=no
fi

if test $with_openmp = yes; then
   CFLAGS="-fopenmp $CFLAGS"
fi

############################################
# ieee lib check
#############################################

AC_CHECK_LIB(ieee,main,[LIEEELIB=-lieee],[LIEEELIB=])

#########################
## libtool
#########################

echo "configuration of libtool"
builtin(include,config/libtool.m4)
LT_INIT([])
echo "end of configuration of libtool"

# get the shared lib extension (need to force evaluation)
eval SHREXT_NAME=$shrext_cmds

#############################################
## Compilers and options according to machine
## compilers were detected above
#############################################

CC_OPTIONS="${CFLAGS}"
CC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
FC=$F77
FC_OPTIONS="${FFLAGS}"
FC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
LD_LDFLAGS="${LDFLAGS}"
CXX_OPTIONS="${CXXFLAGS}"

if test "$enable_pg" = yes; then
   CC_OPTIONS="${CFLAGS} -pg"
   FC_OPTIONS="${FFLAGS} -pg"
   CXX_OPTIONS="${CXXFLAGS} -pg"
   enable_optimize=no;
fi

# extra resource file used for win32
RC_FILE=
# used to add a target for building dumpexts executable used for win32
DUMPEXTS=
# used to add a target for building SCICOS lib file used for win32
SCICOS_GEN_LIB=

#echo PPPPPPPPPP $lt_lt_prog_compiler_pic $lt_prog_compiler_pic_works
#echo QQQQQQQQQQ $lt_lt_prog_compiler_pic_F77 $lt_prog_compiler_pic_F77_works
#echo QQQQQQQQQQ $lt_lt_prog_compiler_pic_CXX $lt_prog_compiler_pic_CXX_works

case "$host" in
  # Linux ELF: all standard distributions
  i*86-*-linux-gnu)
    CC_PICFLAGS="-fPIC"
    FC_PICFLAGS="-fPIC"
    FC_LDFLAGS="${FC_LDFLAGS} -ldl -rdynamic"
    MAKEFILE_TARGET=Makefile.linux
   ;;
  # Linux gnu: x86_64 distributions added by cdh 2004-09-29
  x86_64-*-linux-gnu)
    if test X"$CC" = X"$ICC" ; then
       CC_OPTIONS="${CC_OPTIONS} -Dlinux -DNARROWPROTO -mp"
       CC_PICFLAGS="-fPIC"
       # -cm remove comments displays, -w90  -w95 remove warnings abort f90 f95 non standard
       FC_OPTIONS="${FC_OPTIONS}  -cm -w90 -w95 -mp "
       CC_LDFLAGS="${CC_LDFLAGS} -Wl,-relax"
       FC_LDFLAGS="${FC_LDFLAGS} -ldl  -lPEPCF90 -Wl,-relax "
       LD=xild
       LD_LDFLAGS="${LDFLAGS} -lPEPCF90 -Wl,-relax "
    else
       # CC_PLAT_OPTIONS is optional, and is used to add CPU specific code generation tuning for
       # Athlon64 presumably
       # Opteron could benefit too but these are not optimized for the Opteron
       #CC_PLAT_OPTIONS='-march=athlon64 -mfpmath=sse -msse2 -m3dnow -m64 '
       CC_OPTIONS="${CC_OPTIONS} ${CC_PLAT_OPTIONS}"
	   CC_OPTIONS=`echo $CC_OPTIONS | sed -e 's/-ansi//g'`
       CC_PICFLAGS=-fPIC
       FC_PICFLAGS=-fPIC
       FC_OPTIONS="${FC_OPTIONS} $CC_PLAT_OPTIONS"
       FC_LDFLAGS="${FC_LDFLAGS} -ldl -rdynamic -Wl,-relax"
       CC_LDFLAGS="${CC_LDFLAGS} -ldl -rdynamic -Wl,-relax"
       LDFLAGS="${LDFLAGS} -Wl,-relax "
    fi
    LIBXDR_LOCAL="libxdr-n"
    LIBXDR=
    LIBXDRA=libs/xdr.a
    XDR=NSPXDR
    MAKEFILE_TARGET=Makefile.linux
   ;;
# Linux sparc
  sparc*-*-linux-gnu)
    CC_OPTIONS="${CC_OPTIONS} -Dlinux "
    FC_LDFLAGS="${FC_LDFLAGS} -ldl -rdynamic"
    MAKEFILE_TARGET=Makefile.linux
   ;;
# Alpha Linux
  alpha-*-linux-gnu)
    MALLOC=malloc.o
    CC_OPTIONS="${CC_OPTIONS} -mieee-with-inexact -Dlinux"
    CC_LDFLAGS="${CC_LDFLAGS} -ldl -rdynamic -mieee-with-inexact"
    CC_PICFLAGS=-fPIC
    FC_OPTIONS= "${FC_OPTIONS} -mieee-with-inexact"
    FC_LDFLAGS="${FC_LDFLAGS} -ldl -rdynamic -mieee-with-inexact"
    MAKEFILE_TARGET=Makefile.linux
   ;;
# Mklinux PowerPC (Macintosh)
  powerpc-*-linux-gnu)
    CC_OPTIONS="${CC_OPTIONS} -D_GNU_SOURCE -Dlinux"
    CC_PICFLAGS=-fPIC
    FC_LDFLAGS="${FC_LDFLAGS} -ldl -rdynamic"
    FC_PICFLAGS=-fPIC
    MAKEFILE_TARGET=Makefile.linux
   ;;
# CYGWIN32 for Windows 9X/NT/XP
  *-*-cygwin* )
    NSP_SCRIPT=nsp-gcwin32.g
    MENUSOBJS=WOBJS
    BLPR_SCRIPTS=
    SED_CYGDRIVE='$(CYGDRIVE)'
    IMPPREF=B
    IMPENV=env.o
    F2C_SUBDIR=f2c/src
    # just *-so tests
    EXAMPLES_TESTS='$(SUBDIRS1)'
    CC_OPTIONS="${CC_OPTIONS} -mieee-fp"
    FC_OPTIONS="${FC_OPTIONS} "
    LIBXDR="-lrpc -lrpclib"
    LD=gcc
    LD_LDFLAGS="${LDFLAGS} -mconsole --enable-stdcall-fixup"
    WINXFLAGS='-I../xdr'
    MAKEFILE_TARGET=Makefile.cygwin
    ;;
# mingw32 is detected
# this is the case when cross compiling
   *-*-mingw32*)
    MINGW32=yes
    NSP_SCRIPT=nsp-gcwin32.g
    LIBXDR_LOCAL="libxdr"
    LIBXDR=
    LIBXDRA=libs/xdr.a
    MENUSOBJS=WOBJS
    BLPR_SCRIPTS=
    SED_CYGDRIVE='$(CYGDRIVE)'
    IMPPREF=B
    IMPENV=env.o
    SYST_FILES=win
    # to be used if compilation of f2c is requested too.
    # seams not usefull now since we have gfortran in mingwin.
    #F2C_SUBDIR=f2c/src
    # just *-so tests
    EXAMPLES_TESTS='$(SUBDIRS1)'
    CC_OPTIONS="${CC_OPTIONS} -mieee-fp"
    FC_OPTIONS="${FC_OPTIONS}"
    LD=gcc
    LD_LDFLAGS="${LDFLAGS} -mconsole --enable-stdcall-fixup"
    WINXFLAGS='-I../xdr'
    # targer linux
    MAKEFILE_TARGET=Makefile.mingw32
    # resource file
    RC_FILE=nsp_ico.o
    DUMPEXTS='all :: ../../bin/dumpexts-nsp.exe'
    SCICOS_GEN_LIB='libscicos.lib'
    FLIBS_SH='-module -no-undefined  -L$(SCIDIR)/bin -lnsp'
    ;;
# FreeBSD  systems
  *-*-freebsd*)
     CC_OPTIONS="${CC_OPTIONS} -Dfreebsd"
     CC_LDFLAGS="${CC_LDFLAGS} -lm"
     CC_PICFLAGS='-fPIC'
     # script shell f77 have bugs, get ours
     FC_OPTIONS="${FC_OPTIONS} -Dfreebsd"
     FC_LDFLAGS="${FC_LDFLAGS} -lm -Wl,--export-dynamic"
     FC_PICFLAGS='-fPIC'
     LD=ld
     LD_LDFLAGS="${LDFLAGS} -lm"
     DLDLIB='${SCIDIR}/libs/libdld.a'
     DLD_SUBDIR=dld
     MAKEFILE_TARGET=Makefile.freebsd
    ;;
# NetBSD  systems
  *-*-netbsd*)
    # check for --export-dynamic
    ac_save_LDFLAGS="$LDFLAGS"
    LDFLAGS='-Wl,--export-dynamic'
    AC_MSG_CHECKING([if the linker accepts --export-dynamic])
    AC_LINK_IFELSE([AC_LANG_PROGRAM([[]], [[]])],[AC_MSG_RESULT(yes)
       LD_LDFLAGS="$LD_LDFLAGS  --export-dynamic"],[AC_MSG_RESULT(no)])
    LDFLAGS="$ac_save_LDFLAGS"
    CC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
    FC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
    # C compiler
    if test X"$CC" = Xcc; then
        CC_OPTIONS="${CC_OPTIONS}  -Dnetbsd"
	CC_LDFLAGS="${CC_LDFLAGS} -Wl,-R${X11BASE}/lib"
    fi
    CC_PICFLAGS='-fPIC'
    FC_LDFLAGS="${FC_LDFLAGS}  -Wl,-R${X11BASE}/lib"
    FC_PICFLAGS='-fPIC'
    LD=ld
    LDFLAGS="${LDFLAGS} -R${X11BASE}/lib"
    #
    # Compiler Debug Flags
    #
    MAKEFILE_TARGET=Makefile.netbsd
   ;;
# Openbsd  systems
  *-*-openbsd*)
    # check for --export-dynamic
    ac_save_LDFLAGS="$LDFLAGS"
    LDFLAGS='-Wl,--export-dynamic'
    AC_MSG_CHECKING([if the linker accepts --export-dynamic])
    AC_LINK_IFELSE([AC_LANG_PROGRAM([[]], [[]])],[AC_MSG_RESULT(yes)
       LD_LDFLAGS="$LD_LDFLAGS  --export-dynamic"],[AC_MSG_RESULT(no)])
    LDFLAGS="$ac_save_LDFLAGS"
    CC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
    FC_LDFLAGS="${LDFLAGS} ${LIEEELIB}"
    # C compiler
    if test X"$CC" = Xcc; then
        CC_OPTIONS="${CC_OPTIONS}  -Dopenbsd"
	CC_LDFLAGS="${CC_LDFLAGS} -Wl,-R${X11BASE}/lib"
    fi
    CC_PICFLAGS='-fPIC'
    FC_LDFLAGS="${FC_LDFLAGS}  -Wl,-R${X11BASE}/lib"
    FC_PICFLAGS='-fPIC'
    LD=ld
    LDFLAGS="${LDFLAGS} -R${X11BASE}/lib"
    #
    # Compiler Debug Flags
    #
    MAKEFILE_TARGET=Makefile.linux
   ;;
# Darwin/MacOSX
  *-*-darwin*)
     STRIP=echo
     LIBPATH_PREFIX=
     if test $with_fink = yes; then
       LIBPATH_PREFIX=/sw
       LIBS="-L${LIBPATH_PREFIX}/lib"
       CC_OPTIONS="${CC_OPTIONS} -I${LIBPATH_PREFIX}/include"
       CC_LDFLAGS="${CC_LDFLAGS} -L${LIBPATH_PREFIX}/lib -ldl"
       FC_LDFLAGS="${FC_LDFLAGS} -L${LIBPATH_PREFIX}/lib -ldl"
     fi 
     if test $with_macports = yes; then
       LIBPATH_PREFIX=/opt/local
       LIBS="-L${LIBPATH_PREFIX}/lib"
       CC_OPTIONS="${CC_OPTIONS} -I${LIBPATH_PREFIX}/include"
       CC_LDFLAGS="${CC_LDFLAGS} -L${LIBPATH_PREFIX}/lib -ldl"
       FC_LDFLAGS="${FC_LDFLAGS} -L${LIBPATH_PREFIX}/lib -ldl"
     fi
     if test $with_brew = yes; then
       LIBPATH_PREFIX=
       LIBS=
     fi
     CC_PICFLAGS='-fPIC'
     FC_PICFLAGS='-fPIC'
     # just *-so tests
     EXAMPLES_TESTS='$(SUBDIRS1)'
     # FLIBS generated by libtool config should not be used
     FLIBS=
     MAKEFILE_TARGET=Makefile.darwin
     # temporary to prevent warnings 
     gcc_version="`$CC -dumpversion`"
     gcc_major_version=$(echo $gcc_version | cut -d'.' -f1)
     if test x"$gcc_major_version" = x"6"; then 
     	CC_OPTIONS="${CC_OPTIONS} -Wno-misleading-indentation"
     fi
    ;;
  *)
    AC_MSG_ERROR([Unable to configure for host $host])
    ;;
esac

# detect if we are cross-compiling a win32 or win64 version
# i686-w64-mingw32 is for a 32 bits target
# x86_64-w64-mingw32 is for a 64 bits target
# NSPISS is inserted in the package name built for windows
# TARGET_MACHINE is the machine option transmited to msvc linker

LIBEXE=
NSP_ISS=
TARGET_MACHINE=
CROSS=no
CROSS_VERSION=
CROSS_POPULATE=
CROSS_COPIER=crosscopy.sh
SHAREDWIN32=shared-win32
# can we produce .lib 
LIB_TARGET=no

#  visual linker needed to produce lib files
# AC_CHECK_FILE refuses to run when cross-compiling (--host=...),
# we use AC_CHECK_FILE_ALWAYS (config/ocaml.m4) which always tests the file.
AC_CHECK_FILE_ALWAYS("/mingw64/bin/lib.exe",[msys2_x86_64_libexe_exists="yes"], [msys2_x86_64_libexe_exists="no"])
AC_CHECK_FILE_ALWAYS("/mingw64/bin/lib",[mingw64_libexe_exists="yes"], [mingw64_libexe_exists="no"])
AC_CHECK_FILE_ALWAYS("/mingw32/bin/lib.exe",[msys2_i686_libexe_exists="yes"], [msys2_i686_libexe_exists="no"])
AC_CHECK_FILE_ALWAYS("/mingw32/bin/lib",[mingw32_libexe_exists="yes"], [mingw32_libexe_exists="no"])

if test "$with_gtk3" == yes; then
  CROSS_COPIER=crosscopy-gtk3.sh
fi

case "$host" in
  x86_64-w64-mingw32 )
    # cross compilation target 64 bits
    AC_DEFINE(TARGET_W64,[],[Defined if target is 64bits windows])
    NSP_ISS=w64
    TARGET_MACHINE=x64
    CROSS_VERSION=`x86_64-w64-mingw32-gcc -dumpversion`
    CROSS=yes
    CROSS_POPULATE=cross-populate
    # visual linker needed to produce lib files 
    # from dlls 
    if test "$msys2_x86_64_libexe_exists" == "yes"; then
       # msys2 x86_64 
       LIBEXE=x86_64-w64-mingw32-lib.exe
       SHAREDWIN32=shared-win32-and-lib
       LIB_TARGET=yes
    fi
    if test "$mingw64_libexe_exists" == "yes"; then
       # mingw64 on linux 
       LIBEXE=/mingw64/bin/lib
       SHAREDWIN32=shared-win32-and-lib
       LIB_TARGET=yes
    fi
    ;;
  i686-pc-mingw32 )
    # cross compilation target 32 bits (old name)
    NSP_ISS=w32
    TARGET_MACHINE=ix86
    CROSS_VERSION=`i686-w64-mingw32-gcc -dumpversion`
    CROSS=yes
    CROSS_POPULATE=cross-populate
    ;;
  i686-w64-mingw32 )
    # cross compilation target 32 bits
    NSP_ISS=w32
    TARGET_MACHINE=ix86
    CROSS_VERSION=`i686-w64-mingw32-gcc -dumpversion`
    CROSS=yes
    CROSS_POPULATE=cross-populate
    # visual linker needed to produce lib files 
    # from dlls 
    if test "$msys2_i686_libexe_exists" == "yes"; then
       # msys2 i686
       LIBEXE=i686-w64-mingw32-lib.exe
       SHAREDWIN32=shared-win32-and-lib
       LIB_TARGET=yes
    fi
    if test "$mingw32_libexe_exists" == "yes"; then
       # mingw32 on linux 
       LIBEXE=/mingw32/bin/lib
       SHAREDWIN32=shared-win32-and-lib
       LIB_TARGET=yes
    fi
    ;;
esac

############################################
# add fpic 
############################################

FPIC=WITHOUT_FPIC
if test "$enable_fpic" = yes; then
   CC_OPTIONS="${CFLAGS} ${CC_PICFLAGS}"
   FC_OPTIONS="${FFLAGS} ${FC_PICFLAGS}"
   CXX_OPTIONS="${CXXFLAGS} ${CC_PICFLAGS}"
   FPIC=WITH_FPIC
fi

if test "$with_gtk3" == yes; then
  NSP_ISS_GTK=gtk3
  GTK_PKG='gtk+-3.0'
else
  NSP_ISS_GTK=gtk2
  GTK_PKG='gtk+-2.0'
fi

# to be improved

case "$CROSS_VERSION" in
       5.3.* )
         CROSS_VERSION="5.3-win32"
	 ;;	 
esac

############################################
# add -Wall
# remove optimize
# remove debug
#############################################

if test X"$enable_wall" != Xno; then
   ENABLE_DEBUG=" Wall "
   if test X"$GCC" = Xyes ; then
      CC_OPTIONS="${CC_OPTIONS} -Wall -Wno-deprecated-declarations"
   fi
   if test X"$G77" = Xyes ; then
      FC_OPTIONS="${FC_OPTIONS} -Wall"
   fi
else
   ENABLE_DEBUG=
fi

if test X"$enable_optimize" = Xno; then
   CC_OPTIONS=`echo $CC_OPTIONS | sed -e 's/-O[[0-9]]*//g'`
   FC_OPTIONS=`echo $FC_OPTIONS | sed -e 's/-O[[0-9]]*//g'`
   ENABLE_DEBUG="${ENABLE_DEBUG}, optimize off"
fi

if test X"$enable_debug" = Xno; then
   CC_OPTIONS=`echo $CC_OPTIONS | sed -e 's/-g//g'`
   FC_OPTIONS=`echo $FC_OPTIONS | sed -e 's/-g//g'`
   ENABLE_DEBUG="${ENABLE_DEBUG}, debug off"
fi

#########################################
# FC_OPTIONS1 and CC_OPTIONS are similar
# to FC_OPTIONS and CC_OPTIONS
# except that if the compiler is g77 and gcc
# optimizations options are removed
#########################################

FC_OPTIONS1=$FC_OPTIONS
if test "$G77" = yes; then
  FC_OPTIONS1=`echo $FC_OPTIONS | sed -e 's/-O[[0-9]]*//g'`
fi
CC_OPTIONS1=$CC_OPTIONS
if test "$GCC" = yes; then
  CC_OPTIONS1=`echo $CC_OPTIONS | sed -e "s/-O[[0-9]]*//g"`
fi

#########################################
# due overlapping arguments a few files must not be compiled
# with optimizer on some computers (SGI : unsfdcopy.f icopy.f)
#########################################

FC_OPTIONS2=$FC_OPTIONS
case "$host" in
# SGI MIPS
  mips-sgi-irix*)
    FC_OPTIONS2=`echo $FC_OPTIONS | sed -e 's/-O[[0-9]]*//g'`
    ;;
esac

# due to a gcc bug, a few C functions must not be inlined when compiled
# with optimizer: the "floor" function in "src/graphics/Format.c"

NOINLINE=
if test "$GCC" = yes; then
  NOINLINE='-D__NO_MATH_INLINES'
fi

# flag for possible compilations in configure

if test "$with_gtk3" == yes; then
  # CC_OPTIONS="${CC_OPTIONS} -DGTK_DISABLE_SINGLE_INCLUDES -DGTK_DISABLE_DEPRECATED  -DGDK_DISABLE_DEPRECATED -DGSEAL_ENABLE -DPANGO_DISABLE_DEPRECATED"
  CC_OPTIONS="${CC_OPTIONS} -DGTK_DISABLE_SINGLE_INCLUDES -DGSEAL_ENABLE"
fi

CFLAGS=$CC_OPTIONS
LDLAGS=$CC_LDFLAGS

############################
## Check compiler features
############################

AC_C_INLINE
case $ac_cv_c_inline in
  inline | yes) AC_DEFINE(HAVE_INLINE,[],[inline supported]) ;;
esac

#########################
## sizeof(int*)== sizeof(int)
#########################

builtin(include,config/ac_check_pointer.m4)
AC_CHECK_POINTER_SIZE_INT()
AC_CHECK_POINTER_SIZE_LONG()

#########################
## sizeof(long double)== sizeof(double)
#########################

#builtin(include,config/ac_check_ldouble.m4)
#AC_CHECK_LDOUBLE_SIZE()

#######################
## test for underscores
## note that trailing underscores is already checked
## elsewhere
#######################

AC_MSG_CHECKING([for leading and/or trailing underscores])
cat << EOF > pipof.f
       subroutine pipof
       end
EOF

dnl expand possible $SCIDIR in $FC (wizard command...)
eval "FC1=\"$FC\""
eval "$FC1 -c pipof.f > /dev/null 2>&1"

FC_LEADING_UNDERSCORE=no
FC_TRAILING_UNDERSCORE=no

output=`$NM pipof.o|grep _pipof 2>&1`
if test ! -z "$output"; then
  FC_LEADING_UNDERSCORE=yes
  FC_TRAILING_UNDERSCORE=no
fi

output=`$NM pipof.o|grep pipof_ 2>&1`
if test ! -z "$output"; then
  FC_LEADING_UNDERSCORE=no
  FC_TRAILING_UNDERSCORE=yes
fi

output=`$NM pipof.o|grep _pipof_ 2>&1`
if test ! -z "$output"; then
  FC_LEADING_UNDERSCORE=yes
  FC_TRAILING_UNDERSCORE=yes
fi

if test "$FC_LEADING_UNDERSCORE" = yes; then
  AC_DEFINE(WLU,[],[Defined if leading underscores are needed in dld])
fi
if test "$FC_TRAILING_UNDERSCORE" = yes; then
  AC_DEFINE(WTU,[],[trailing underscore in fortran symbols])
fi

$RM pipof.f pipof.o

AC_MSG_RESULT([$FC_LEADING_UNDERSCORE $FC_TRAILING_UNDERSCORE])

#####################
## test for sharpsign
#####################

AC_MSG_CHECKING([for use of sharpsign in CPP])
AC_COMPILE_IFELSE([AC_LANG_PROGRAM([[#define C2F(name) name##_]], [[C2F(toto)()]])],[AC_MSG_RESULT(yes)
  AC_DEFINE(USE_SHARP_SIGN,,sharp sign can b eused to in macros)],[AC_MSG_RESULT(no)])

if test "$USE_SHARP_SIGN" = no; then
   CNAME="#define CNAME(name1,name2) name1/**/name2"	
else
   CNAME="#define CNAME(name1,name2) name1##name2"
fi

if test "$FC_TRAILING_UNDERSCORE" = yes; then
  if test "$USE_SHARP_SIGN" = no; then
    C2F="#define C2F(name) name/**/_"
    F2C="#define F2C(name) name/**/_"
  else
    C2F="#define C2F(name) name##_"
    F2C="#define F2C(name) name##_"
  fi
else
    C2F="#define C2F(name) name"
    F2C="#define F2C(name) name"
fi

AC_SUBST(CNAME)
AC_SUBST(C2F)
AC_SUBST(F2C)

##############################################################
## test for functions in standard C library and C math library
##############################################################

AC_CHECK_LIB(m,main)
AC_CHECK_FUNCS(exp10)
AC_CHECK_FUNCS(getwd)
AC_CHECK_FUNCS(getcwd)
AC_CHECK_FUNCS(sleep)
AC_CHECK_FUNCS(strerror)
AC_CHECK_FUNCS(usleep)
AC_CHECK_FUNCS(mkstemp)
AC_CHECK_FUNCS(tgamma)
AC_CHECK_FUNCS(lgamma)
AC_CHECK_FUNCS(getrusage)
AC_CHECK_FUNCS(clock)
AC_CHECK_FUNCS(times)


AC_CHECK_FUNCS(finite isnan isinf)

########################
## test for header files
########################

AC_CHECK_HEADERS(values.h)
AC_CHECK_HEADERS(limits.h)
AC_CHECK_HEADERS(float.h)
AC_CHECK_HEADERS(sys/time.h)
AC_CHECK_HEADERS(sys/resource.h)

##################
## termcap library
##################

TERMCAPLIB=no
AC_CHECK_LIB(ncurses,main,
  [TERMCAPLIB=-lncurses])
if test "$TERMCAPLIB" = no; then
  AC_CHECK_LIB(curses,main,
  [TERMCAPLIB=-lcurses])
fi
if test "$TERMCAPLIB" = no; then
  AC_CHECK_LIB(termcap,main,
  [TERMCAPLIB=-ltermcap])
fi
if test "$TERMCAPLIB" = no; then
  AC_CHECK_LIB(termlib,main,
  [TERMCAPLIB=-ltermlib])
fi
if test "$TERMCAPLIB" != no; then
  AC_DEFINE(HAVE_TERMCAP,[],[termcap library available])
else
  TERMCAPLIB=
fi

##################
## blas and lapack and atlas
##################

BLAS_LOCAL=libblas
LAPACK_LOCAL=liblapack
USE_LOCAL_BLAS=yes
USE_LOCAL_LAPACK=yes

builtin(include,config/acx_blas.m4)
builtin(include,config/acx_lapack.m4)
ACX_BLAS([USE_LOCAL_BLAS=no])
ACX_LAPACK([USE_LOCAL_LAPACK=no])

if test "$USE_LOCAL_BLAS" = no; then
   AC_MSG_RESULT(using $BLAS_LIBS for blas)
   BLAS_LOCAL=
else
   BLAS_LIBS=libs/blas.a
   AC_MSG_WARN([using $BLAS_LIBS for blas: umfpack and cholmod check will fail ])
fi

if test "$USE_LOCAL_LAPACK" = no; then
   AC_MSG_RESULT(using $LAPACK_LIBS for lapack)
   LAPACK_LOCAL=
else
   LAPACK_LIBS=libs/lapack.a
fi

#################
## Check for zlib library.
#################

AC_ARG_WITH(zlib,
  [AS_HELP_STRING([--without-zlib], [won't use zlib])],
  with_zlib=$withval, with_zlib=yes)

zlib_lib=
if test "$with_zlib" = yes; then
  zlib_lib="z"
elif test "$with_zlib" != no; then
  zlib_lib="$with_zlib"
fi

ZLIB_LIBS=
if test -n "$zlib_lib"; then
  AC_CHECK_LIB($zlib_lib, gzclearerr, [
      AC_CHECK_HEADERS(zlib.h, [
        ZLIB_LIBS="-l$zlib_lib"
        LIBS="$ZLIB_LIBS $LIBS"
        AC_DEFINE(HAVE_ZLIB, [], [Define if ZLIB is available.])])])
fi


#################
## glpk
#################

builtin(include,config/glpk.m4)
CHECK_GLPK()


#################
## PVM
#################

PVMARCH=
PVMLIB=
PVMGLIB=
PVMNSPDIR=
PVMTARGET=pvm-bidon
PVMROOT=
# need a non empty default value for scilab script
# PVMRROTR is used in scripts/*
PVMROOTR='$SCI/pvm3'
PVMINST=

# files to be added for building the hoster with mingw
PVMHOSTERFILES=
# compile hoster ?
PVMHOSTER=

if test "$with_pvm" != no; then
 # check for a locally installed PVM
 AC_MSG_CHECKING([checking which pvm library to use])
 if test -x $PVM_ROOT/lib/pvmgetarch ; then
  if test  "$with_nsp_pvm" != yes; then
   AC_MSG_RESULT(local pvm in $PVM_ROOT)
   PVMROOT=$PVM_ROOT
   PVMROOTR=$PVM_ROOT
   PVMTARGET=pvm-bidon
  else
   AC_MSG_RESULT(nsp pvm3)
   PVMROOT="$SCIDIR/pvm3"
   PVMROOTR='$SCI/pvm3'
   PVMTARGET=scilex-lib
   PVMINST='$(PVMBINDISTFILES) $(PVMBINDISTFILES1)'
  fi
 else
  AC_MSG_RESULT(nsp pvm3)
  PVMROOT="$SCIDIR/pvm3"
  PVMROOTR='$SCI/pvm3'
  PVMTARGET=scilex-lib
  PVMINST='$(PVMBINDISTFILES) $(PVMBINDISTFILES1)'
 fi

 PVMINCLUDE=$PVMROOT/include

  case "$host" in
      *-*-mingw32*)
      PVMINCLUDE="$PVMROOT/include -I$PVMROOT/src"
    ;;
  esac

 AC_ARG_WITH(pvm-include,
    [  --with-pvm-include=DIR  PVM include files are in DIR ],
    [  PVMINCLUDE=$withval
    ])

 AC_CACHE_CHECK([for PVM architecture],ac_cv_PVM_arch,
 [
 ac_cv_PVM_arch=`$PVMROOT/lib/pvmgetarch`
 ])
 if test "$ac_cv_PVM_arch" = UNKNOWN; then
  AC_MSG_WARN([PVM unable to find architecture: I will not use PVM])
  PVMTARGET=pvm-bidon
  PVMINST='$(PVMBINDISTFILES)'
 else
  AC_DEFINE(WITH_PVM,[],[pvm library])
  PVMARCH="$ac_cv_PVM_arch"

  case "$host" in
      *-*-mingw32*)
        ac_cv_PVM_arch=MINGW
        PVMARCH="$ac_cv_PVM_arch"
	PVMHOSTERFILES="pvmwinrexec.o pvmwinrsh.o"
	PVMHOSTER=h
    ;;
  esac

  if test $PVMROOT == "$SCIDIR/pvm3"; then
    PVMLIBDIR='$(SCIDIR)/pvm3/lib/'$ac_cv_PVM_arch
  else
    PVMLIBDIR=$PVMROOT/lib/$ac_cv_PVM_arch
  fi
  AC_ARG_WITH(pvm-library,
  	[  --with-pvm-library=DIR  PVM library files are in DIR ],
    	[  PVMLIBDIR=$withval
	    ])
  PVMGLIB="$PVMLIBDIR/libgpvm3.a"
  PVMLIB="$PVMLIBDIR/libpvm3.a"

  PVMNSPDIR=libpvm
 fi

fi

#################
## GTK2
#################

PKG_PROG_PKG_CONFIG()
GTK_OSX=

if test xx"$with_gtk" = xx; then 
  if test "$with_gtk3" = no; then
    GTKDIR=gtk2
    ZZLEDT="reader"
    GTK_REQUIRED_VERSION=2.12.0
    GTK_PKGS_CFLAGS='gtk+-2.0'
    GTK_PKGS_LIBS='gtk+-2.0'
    
    PKG_CHECK_MODULES(GTK2,[$GTK_PKGS_CFLAGS >= $GTK_REQUIRED_VERSION])
    
    AC_MSG_CHECKING([gtk version ])
    GTK_VER=`$PKG_CONFIG --modversion $GTK_PKGS_CFLAGS`
    case $GTK_VER in
          2.2.* | 2.3.0 | 2.3.1| 2.3.2| 2.3.4 )
            GTKPLUGBUG=gtkmenu.o
    	;;
    esac
    AC_MSG_RESULT([$GTK_VER])
    # we have cheched above that gtk-config is in the
    # path, then we don't want to generate a full path
    # for gtk-config or to directly generate the
    # result of `gtk-config --cflags`.
    GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
    GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
    AC_DEFINE(WITH_GTK,[],[gtk library])
    GUILIB='gtksci'
    GZVT='gzvt2'
    # we need a patched version
    NSP_SCRIPT=nsp-gtk2.g
    MENUSOBJS=GOBJS
    PERICAIRO=
    # detect if a quartz version is used 
    PKG_CHECK_MODULES(gtk2quartz, gtk+-quartz-2.0 , have_gtk_quartz=yes, have_gtk_quartz=no)
    if test "$have_gtk_quartz" = "yes"; then
      AC_DEFINE(WITH_GTKOSX,[],[Gtk version with native OsX graphics])
      GTK_OSX="yes"
      GZVT=
    fi
  fi 
fi

#################
## GTK3
#################
HAVE_EPOXY=no
HAVE_OPENGL="no"
PERIGLEXT=

if test xx"$with_gtk" = xx; then 
  if test "$with_gtk3" = yes; then
    GTKDIR=gtk3
    ZZLEDT="reader"
    GTK_REQUIRED_VERSION=3.0.0
    GTK_PKGS_CFLAGS='gtk+-3.0'
    GTK_PKGS_LIBS='gtk+-3.0'
    
    PKG_CHECK_MODULES(GTK3,[$GTK_PKGS_CFLAGS >= $GTK_REQUIRED_VERSION])
    
    AC_MSG_CHECKING([gtk version ])
    GTK_VER=`$PKG_CONFIG --modversion $GTK_PKGS_CFLAGS`
    AC_MSG_RESULT([$GTK_VER])
    # we have cheched above that gtk-config is in the
    # path, then we don't want to generate a full path
    # for gtk-config or to directly generate the
    # result of `gtk-config --cflags`.
    GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
    GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
    AC_DEFINE(WITH_GTK,[],[gtk library])
    GUILIB='gtksci'
    GZVT='gzvt2'
    # we need a patched version
    NSP_SCRIPT=nsp-gtk3.g
    MENUSOBJS=GOBJS
    PERICAIRO=
    # detect if a quartz version is used 
    PKG_CHECK_MODULES(gtk3quartz, gtk+-quartz-3.0 , have_gtk_quartz=yes, have_gtk_quartz=no)
    if test "$have_gtk_quartz" = "yes"; then
      AC_DEFINE(WITH_GTKOSX,[],[Gtk version with native OsX graphics])
      GTK_OSX="yes"
      GZVT=
    fi
    # we need epoxy library for opengl and gtk3
    if test "$with_opengl" != no; then
      PKG_CHECK_MODULES(GTK3GL,[$GTK_PKGS_CFLAGS >= 3.16.0], HAVE_GTK3GL=yes, HAVE_GTK3GL=no)
      PKG_CHECK_MODULES(epoxy, epoxy, HAVE_EPOXY=yes, HAVE_EPOXY=no)
      if test "$HAVE_GTK3GL" = "yes"; then 
        if test "$HAVE_EPOXY" = "yes"; then
       	  AC_DEFINE(WITH_EPOXY,[],[epoxy library for opengl in gtk3])
          AC_DEFINE(WITH_OPENGL,[],[use opengl as possible graphic driver])
	  HAVE_OPENGL="yes"
	  GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS epoxy"
	  GTK_PKGS_LIBS="$GTK_PKGS_LIBS epoxy"
          GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
          GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
 	  PERIGLEXT="periGTK3GL.o graphene-matrix.o "
	else
         AC_MSG_WARN([you should install epoxy library to enable opengl support with gtk3])
        fi 
      fi
    fi
  fi	
fi

#################
## clp
#################

AC_CHECK_LIB(stdc++,main,[LIB_STDCPP=-lstdc++],[LIB_STDCPP=])
HAVE_CLP="no"

if test "x$LIB_STDCPP" != "x"; then
 if test "$with_clp" != no; then
   ## search for clp#
   if test "x$PKG_CONFIG" != x; then # try first to use pkg-config
      ## If clp.pc is found, set CLP_CFLAGS and CLP_LIBS
      PKG_CHECK_MODULES(clp, clp >= 1.14, HAVE_CLP="yes", HAVE_CLP="no")
      ## In case of success I just want clp be added in GTK_PKGS_CFLAGS
      if test "$HAVE_CLP" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS clp"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS clp"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 CLP_CFLAGS=""
	 CLP_LIBS=""
	 STDCPP_LIBS="-lstdc++"
      fi
   fi
 fi
fi

if test "$HAVE_CLP" = "yes"; then
  AC_DEFINE(WITH_CLP,[],[clp linear programming solvers])
fi

###########################
# check for WebKit version 2
# which exists for gtk3 only
###########################

HELP_OBJS=
WEBKIT_GEN=
WEBKIT2_REP=webkit2-gtk

if test xx"$with_gtk" == xx; then
  # only checks if gtk is selected 
  if test "$with_gtk3" == yes; then
     # new version for 4.1 to be finished
     # that is uncomment the two lines below 
     WEBKIT=webkit2gtk-4.1   
     PKG_CHECK_MODULES(webkit2, $WEBKIT , have_webkit2=yes, have_webkit2=no)
     if test "x${have_webkit2}" = "xyes" ; then
       GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS $WEBKIT"
       GTK_PKGS_LIBS="$GTK_PKGS_LIBS $WEBKIT"
       GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
       WEBKIT2_REP="webkit2-gtk"
       #WEBKIT2_REP="webkit2-1-gtk"
       WEBKIT_GEN="webkit2.o"
       HELP_OBJS="helpwebkit.o helpwebkit-2.o \$(WEBKIT2_OBJS) "
       #HELP_OBJS="helpwebkit.o helpwebkit-2-1.o \$(WEBKIT2_1_OBJS) "
       AC_DEFINE(HAVE_WEBKIT,[] , [Whether WebKit is available])
       PKG_CHECK_MODULES(webkit_zoom, $WEBKIT >= 1.0.1 , have_webkit_zoom=yes, have_webkit_zoom=no)
       if test "x${have_webkit_zoom}" = "xyes" ; then
       	AC_DEFINE(HAVE_WEBKIT_ZOOM,[] , [Whether WebKit has zoom API])
       fi
     else
       # what follows should also work for 4.1
       WEBKIT=webkit2gtk-4.0  
       PKG_CHECK_MODULES(webkit2, $WEBKIT , have_webkit2=yes, have_webkit2=no)
       if test "x${have_webkit2}" = "xyes" ; then
         GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS $WEBKIT"
         GTK_PKGS_LIBS="$GTK_PKGS_LIBS $WEBKIT"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       	 GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 WEBKIT2_REP="webkit2-gtk"
       	 WEBKIT_GEN="webkit2.o"
       	 HELP_OBJS="helpwebkit.o helpwebkit-2.o \$(WEBKIT2_OBJS) "
       	 AC_DEFINE(HAVE_WEBKIT,[] , [Whether WebKit is available])
       	 PKG_CHECK_MODULES(webkit_zoom, $WEBKIT >= 1.0.1 , have_webkit_zoom=yes, have_webkit_zoom=no)
       	 if test "x${have_webkit_zoom}" = "xyes" ; then
       	  AC_DEFINE(HAVE_WEBKIT_ZOOM,[] , [Whether WebKit has zoom API])
	 fi
       else	
         PKG_CHECK_MODULES(webkit2, $WEBKIT , have_webkit2=yes, have_webkit2=no)
         if test "x${have_webkit2}" = "xyes" ; then
           GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS $WEBKIT"
           GTK_PKGS_LIBS="$GTK_PKGS_LIBS $WEBKIT"
           GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
           GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
           WEBKIT_GEN="webkit2.o"
           HELP_OBJS="helpwebkit.o helpwebkit-2.o \$(WEBKIT2_OBJS) "
           AC_DEFINE(HAVE_WEBKIT,[] , [Whether WebKit is available])
           PKG_CHECK_MODULES(webkit_zoom, $WEBKIT >= 1.0.1 , have_webkit_zoom=yes, have_webkit_zoom=no)
           if test "x${have_webkit_zoom}" = "xyes" ; then
       	     AC_DEFINE(HAVE_WEBKIT_ZOOM,[] , [Whether WebKit has zoom API])
           fi
       	 fi
       fi
     fi
   fi
fi

###########################
# check for WebKit version 1
# which exists for gtk2 or gtk3
###########################

if test xx"$have_webkit2" != xx"yes"; then 
  HELP_OBJS=
  WEBKIT_GEN=

  if test xx"$with_gtk" == xx; then 
    # only checks if gtk is selected 
    if test "$with_gtk3" == no; then
       WEBKIT=webkit-1.0
    else
       WEBKIT=webkitgtk-3.0
    fi
  
    PKG_CHECK_MODULES(webkit, $WEBKIT , have_webkit=yes, have_webkit=no)
    if test "x${have_webkit}" = "xyes" ; then
       GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS $WEBKIT"
       GTK_PKGS_LIBS="$GTK_PKGS_LIBS $WEBKIT"
       GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
       WEBKIT_GEN="webkit.o"
       if test "$with_gtk3" == no; then
         HELP_OBJS="helpwebkit.o helpwebkit-1.o eggfindbar.o"
       else
         HELP_OBJS="helpwebkit.o helpwebkit-1.o eggfindbar.o"
       fi
       AC_DEFINE(HAVE_WEBKIT,[] , [Whether WebKit is available])
       PKG_CHECK_MODULES(webkit_zoom, $WEBKIT >= 1.0.1 , have_webkit_zoom=yes, have_webkit_zoom=no)
       if test "x${have_webkit_zoom}" = "xyes" ; then
       	AC_DEFINE(HAVE_WEBKIT_ZOOM,[] , [Whether WebKit has zoom API])
       fi
    fi
  fi
fi

###############################
# check for libgtkhtml-2.0
# if WebKit not found
###############################

GTKHTML=no

if test xx"$with_gtk" == xx; then 
  # only checks if gtk is selected 
  if test "x${have_webkit}" = "xno" ; then
     ac_save_LIBS="$LIBS"
     LIBS=`$PKG_CONFIG libgtkhtml-2.0 --cflags --libs`
     HELP_OBJS="helpvoid.o"
     AC_CHECK_LIB(gtkhtml-2,html_document_open_stream,[GTKHTML=yes])
     if test "$GTKHTML" = no; then
        AC_MSG_WARN([Could not find webkit or the libgtkhtml-2.0 package.],)
        AC_MSG_WARN([WARNING interactive help will not be build.],)
     else
       	GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS libgtkhtml-2.0"
       	GTK_PKGS_LIBS="$GTK_PKGS_LIBS libgtkhtml-2.0"
       	GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       	GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
       	HELP_OBJS="helpbrowser.o uri.o"
       	AC_DEFINE(WITH_GTKHTML,[],[gtkhtml])
     fi
     LIBS=$ac_save_LIBS
  fi
fi

#############################
# check for gtksourceview
#############################

if test "$with_gtk" == no ; then
  # do not use gtksourceview 
  have_gtksourceview=no
else
  # check only if gtk is active 
  if test "$with_gtk3" == yes; then
    # GTK3 
    PKG_CHECK_MODULES(gtksourceview, gtksourceview-3.0 , have_gtksourceview=yes, have_gtksourceview=no)
    if test "x${have_gtksourceview}" = "xyes" ; then
       GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gtksourceview-3.0"
       GTK_PKGS_LIBS="$GTK_PKGS_LIBS gtksourceview-3.0"
       GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
       GTKSOURCEVIEW_OBJS="gtksourceview.o"
       AC_DEFINE(HAVE_GTKSOURCEVIEW,[] , [Whether gtksourceview-3.0 is available])
       PKG_CHECK_MODULES(gtk_source_gutter_insert,  gtksourceview-3.0 >= 3.0.0 , have_gutter=yes, have_gutter=no)
       if test "x${have_gutter}" = "xyes" ; then
       	AC_DEFINE(HAVE_GTKSOURCEVIEW_GUTTER,[] , [Whether gtksourceview-3.0 has gutter API])
       fi
       PKG_CHECK_MODULES(gtk_source_buffer_get_context_classes_at_iter,  gtksourceview-3.0 >= 3.0.0 , have_context_class=yes, have_context_class=no)
       if test "x${have_context_class}" = "xyes" ; then
       	AC_DEFINE(HAVE_GTKSOURCEVIEW_CONTEXT_CLASS,[] , [Whether gtksourceview-3.0 has context_class API])
       fi
    fi
  else
    # GTK2
    PKG_CHECK_MODULES(gtksourceview, gtksourceview-2.0 , have_gtksourceview=yes, have_gtksourceview=no)
    if test "x${have_gtksourceview}" = "xyes" ; then
       GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gtksourceview-2.0"
       GTK_PKGS_LIBS="$GTK_PKGS_LIBS gtksourceview-2.0"
       GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
       GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
       GTKSOURCEVIEW_OBJS="gtksourceview.o"
       AC_DEFINE(HAVE_GTKSOURCEVIEW,[] , [Whether gtksourceview-2.0 is available])
       PKG_CHECK_MODULES(gtk_source_gutter_insert,  gtksourceview-2.0 >= 2.8.0 , have_gutter=yes, have_gutter=no)
       if test "x${have_gutter}" = "xyes" ; then
       	AC_DEFINE(HAVE_GTKSOURCEVIEW_GUTTER,[] , [Whether gtksourceview-2.0 has gutter API])
       fi
       PKG_CHECK_MODULES(gtk_source_buffer_get_context_classes_at_iter,  gtksourceview-2.0 >= 2.10.0 , have_context_class=yes, have_context_class=no)
       if test "x${have_context_class}" = "xyes" ; then
       	AC_DEFINE(HAVE_GTKSOURCEVIEW_CONTEXT_CLASS,[] , [Whether gtksourceview-2.0 has context_class API])
       fi
    fi
  fi
fi

##########################
# check for gthread-2.0
##########################

PKG_CHECK_MODULES(gthread, gthread-2.0 , have_gthread=yes, have_gthread=no)
if test "x${have_gthread}" = "xyes" ; then
  GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gthread-2.0"
  GTK_PKGS_LIBS="$GTK_PKGS_LIBS gthread-2.0"
  GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
  GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
  AC_DEFINE(HAVE_GTHREAD,[] , [Whether gthread-2.0 is available])
fi

####################################################
# check first for vte
# but not for mingw32 compilation or when using brew
# in these two last cases we won't use X windows
####################################################

check_vte=yes

case "$host" in
  *-*-darwin*)
    if test "$with_brew" = "yes"; then
      check_vte=no
    fi
  ;;
esac

if test "$MINGW32" = "yes" ; then
  check_vte=no
fi

if test "$check_vte" = "yes" ; then
  # for gtk2
  if test xx"$with_gtk3" = xx"no"; then	
     VTE_FILE=vteapp-gtk2.c
     VTE_PKG=vte
     PKG_CHECK_MODULES(vte, vte , have_vte_gtk2=yes, have_vte_gtk2=no)
     if test "$have_vte_gtk2" = "no"; then
       AC_MSG_ERROR([you should install library and devel for VTE gtk+-2.0 (Terminal emulator widget)])
     fi
     ac_save_LIBS="$LIBS"
     LIBS=`$PKG_CONFIG vte --cflags --libs`
     VTE=no
     AC_CHECK_LIB(vte,vte_terminal_new,[VTE=yes],[VTE=no])
     if test "$VTE" = no; then
     	AC_MSG_ERROR([vte_terminal_new not found in vte])
     fi
     LIBS=$ac_save_LIBS
  else
     # for gtk3
     VTE_FILE=vteapp-gtk3-vte-2.91.c
     VTE_FILE=vteapp-gtk3.c
     VTE_LIB=vte
     PKG_CHECK_MODULES(vte, vte-2.91 , have_vte_291_gtk3=yes, have_vte_291_gtk3=no)
     if test "$have_vte_291_gtk3" = "yes"; then
       VTE_PKG=vte-2.91
       VTE_FILE=vteapp-gtk3-vte-2.91.c
       VTE_LIB=vte-2.91
     else
       PKG_CHECK_MODULES(vte, vte-2.90 , have_vte_290_gtk3=yes, have_vte_290_gtk3=no)
       if test "$have_vte_290_gtk3" = "yes"; then
         VTE_PKG=vte-2.90
         VTE_FILE=vteapp-gtk3-vte-2.90.c
	 # XXXXX a vérifier est-ce 2.90
	 VTE_LIB=vte
       else
         AC_MSG_ERROR([you should install library and devel for VTE gtk+-3.0 (Terminal emulator widget)])
       fi
     fi
     ac_save_LIBS="$LIBS"
     LIBS=`$PKG_CONFIG $VTE_PKG --cflags --libs`
     VTE=no
     AC_CHECK_LIB($VTE_LIB,vte_terminal_new,[VTE=yes],[VTE=no])
     if test "$VTE" = no; then
     	AC_MSG_ERROR([vte_terminal_new not found in $VTE_PKG])
     fi
     LIBS=$ac_save_LIBS
  fi
else
   # no use to compile gzvt2 for windows or brew
   GZVT=
fi

##################################
# readline
##################################

if test "$with_brew" = "yes"; then
   # when using brew we need to use the readline brew version 
   CC_OPTIONS="${CC_OPTIONS} -I/usr/local/opt/readline/include"
   CC_LDFLAGS="${CC_LDFLAGS} -L/usr/local/opt/readline/lib"
   FC_LDFLAGS="${FC_LDFLAGS} -L/usr/local/opt/readline/lib"
   CFLAGS=$CC_OPTIONS
   LDLAGS=$CC_LDFLAGS
fi

ac_save_LIBS="$LIBS"
LIBS="$TERMCAPLIB  $LIBS"
AC_CHECK_LIB(readline, rl_callback_read_char,[READLINE=-lreadline])
LIBS=$ac_save_LIBS
TERMCAPLIB="$READLINE $TERMCAPLIB"
if test "no$READLINE" != no; then
   ZZLEDT="reader_rl"
   AC_DEFINE(WITH_READLINE,[],[readline library])
else
   AC_MSG_ERROR([Could not find/use the GNU readline library (or associated devel files)],)
fi

##################################
#detect cairo in gtk
##################################

if test "$with_cairo" != no; then
  ac_save_LIBS="$LIBS"
  if test "$with_gtk3" == yes; then
     LIBS=`$PKG_CONFIG gtk+-3.0  --cflags --libs`
  else
     LIBS=`$PKG_CONFIG gtk+-2.0  --cflags --libs`
  fi
		    
  AC_CHECK_LIB(cairo, cairo_pdf_surface_create, enable_cairo_pdf=yes, :)
  AC_CHECK_LIB(cairo, cairo_ps_surface_create, enable_cairo_ps=yes, :)
  AC_CHECK_LIB(cairo, cairo_svg_surface_create, enable_cairo_svg=yes, :)
  AC_CHECK_LIB(cairo, cairo_image_surface_create, enable_cairo_image=yes, :)
  LIBS=$ac_save_LIBS
  if test X"$enable_cairo_pdf" == Xyes; then
     AC_DEFINE(HAVE_cairo_pdf_surface,[],[cairo pdf supported])
  fi
  if test X"$enable_cairo_ps" == Xyes; then
     AC_DEFINE(HAVE_cairo_ps_surface,[],[cairo ps supported])
  fi
  if test X"$enable_cairo_svg" == Xyes; then
     AC_DEFINE(HAVE_cairo_svg_surface,[],[cairo svg supported])
  fi
  if test X"$enable_cairo_image" == Xyes; then
     AC_DEFINE(HAVE_cairo_image_surface,[],[cairo image supported])
     # switch to cairo driver
     PERICAIRO=periCairoNew.o
     AC_DEFINE(WITH_CAIRO,[],[cairo driver used ])
  fi
fi

##########################################
## GTKglext: opengl for Gtk version 2
##########################################

if test "$with_gtkglext" != no; then
    gtkglext_version="1.0.0"
    AC_MSG_CHECKING([if gtkglext exists ])
    if $PKG_CONFIG --exists gtkglext-1.0; then
       AC_MSG_RESULT([yes])
       AC_MSG_CHECKING([if gtkglext is version $gtkglext_version or later])
       if $PKG_CONFIG --atleast-version=$gtkglext_version gtkglext-1.0 ; then
          AC_MSG_RESULT([yes])
          GTKGLEXT_VER=`$PKG_CONFIG --modversion gtkglext-1.0`
          # we have cheched above that gtk-config is in the
          # path, then we don't want to generate a full path
          # for gtk-config or to directly generate the
          # result of `gtk-config --cflags`. Idem for gnome
          #GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gtkglext-1.0"
          #GTK_PKGS_LIBS="$GTK_PKGS_LIBS gtkglext-1.0"
          #GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
          #GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --libs\`"
          #WITH_GL="yes"
	  AC_MSG_CHECKING([if freetype2 exists])
	  if $PKG_CONFIG --exists freetype2; then
		 AC_MSG_RESULT([yes])
		 AC_MSG_CHECKING([if pangoft2 exists])
		 if $PKG_CONFIG --exists pangoft2; then
			AC_MSG_RESULT([yes])
			GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gtkglext-1.0 pangoft2 freetype2"
			GTK_PKGS_LIBS="$GTK_PKGS_LIBS gtkglext-1.0 pangoft2 "
			GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
			GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
			AC_DEFINE(WITH_OPENGL,[],[use opengl as possible graphic driver])
			HAVE_OPENGL="yes"
			PERIGLEXT="periGL.o"
			AC_DEFINE(WITH_GTKGLEXT,[],[gtkglext: opengl in gtk ])
		 else
			AC_MSG_WARN([pangoft2 is missing.])
			AC_MSG_WARN([WARNING OpenGL driver will not be build.])
		 fi
	  fi
       else
    	  AC_MSG_WARN([Could not find the gtkglext-1.0 package version $gtkglext_version or later .],)
    	  AC_MSG_WARN([WARNING OpenGL driver will not be build .],)
       fi
    else
       AC_MSG_WARN([Could not find the gtkglext-1.0  package.],)
       AC_MSG_WARN([WARNING OpenGL driver will not be build .],)
    fi
fi


# check if -LGLU is added in pkg-config gtkglext-1.0 --libs or explicitely add it

if test "$CROSS" != yes; then
if test "$with_gtkglext" != no; then
  AC_MSG_CHECKING([if pkg-config gtkglext-1.0 provides -LGLU])
  ac_save_LIBS="$LIBS"
  LIBS=`$PKG_CONFIG gtkglext-1.0 --cflags --libs`
  AC_LINK_IFELSE([AC_LANG_PROGRAM([[]], [[ gluLookAt();]])],[glu_in_gtkglext=yes],[glu_in_gtkglext=no])
  LIBS=$ac_save_LIBS

  if test X"$glu_in_gtkglext" == Xno; then
   AC_MSG_RESULT([no])
  else
   AC_MSG_RESULT([yes])
  fi

  GLU_LIBS=
  if test X"$glu_in_gtkglext" == Xno; then
  # need to search for GLU and add it explicitely
   AC_MSG_CHECKING([if GLU exists])
   ac_save_LIBS="$LIBS"
   LIBS="-lGLU"
   AC_CHECK_LIB(GLU, gluLookAt, libglu_ok=yes, :)
   LIBS=$ac_save_LIBS
   if test X"$libglu_ok" == Xyes; then
      AC_MSG_RESULT([yes])
      GLU_LIBS="-lGLU"
   else
      AC_MSG_ERROR([ library GLU is missing ])
   fi
  fi
fi
fi

#################
## tcl/tk detection
#################

builtin(include,config/tcl8.5.m4)
builtin(include,config/tcltkversion.m4)

TCLTK_NSPDIR=
TCLTK_INC_PATH=
TCLTK_LIBS=


if test "$with_tcltk" = "yes"; then
 AC_MSG_WARN([checking for tcl/tk.],)
 SC_PATH_TCLCONFIG()
 SC_LOAD_TCLCONFIG()

 SC_PATH_TKCONFIG()
 SC_LOAD_TKCONFIG()

 AC_CHECK_TCL_VERSION(8,4)
 AC_CHECK_TK_VERSION(8,4)

 WITH_TKSCI=0
 if test $TCL_VERSION_OK == 1;then
   if test $TK_VERSION_OK == 1 ; then
     WITH_TKSCI=1
   fi
 fi

 if test $WITH_TKSCI = 1; then
  AC_DEFINE(WITH_TK, [],[Defined if tcl/tk is interfaced])
  TCLTK_NSPDIR=nsp-tcltk
  if test xx"$TCL_INCLUDE_SPEC" == xx"$TK_INCLUDE_SPEC"; then
   TCLTK_INC_PATH="$TCL_INCLUDE_SPEC"
  else
   TCLTK_INC_PATH="$TCL_INCLUDE_SPEC $TK_INCLUDE_SPEC"
  fi
  TCLTK_LIBS="$TK_LIB_SPEC $TCL_LIB_SPEC"
  case "$host" in
   *-*-mingw32*)
	TCLTK_INC_PATH=""
	TCLTK_LIBS="-ltk8.5 -ltcl8.5"
    ;;
  esac
 else
  AC_MSG_ERROR([TCL/TK not found. Use --without-tk or specify the librairies and include paths manually])
 fi
fi

# echo Result TCLTK_NSPDIR $TCLTK_NSPDIR
# echo Result TCLTK_INC_PATH $TCLTK_INC_PATH
# echo Result TCLTK_LIBS $TCLTK_LIBS


#################
## maxplus
#################

MPLUSLIB=
MPLUSLIBDIR=

if test "$with_maxpluslib" = yes; then
   AC_DEFINE(WITH_MAXPLUSLIB,[],[use maxplus library])
   MPLUSLIB=libs/maxplus.a
   MPLUSLIBDIR=libmaxplus
fi

#################
## umfpack and cholmod
#################

UFSPARSE_LIB=

builtin(include,config/ac_find_file.m4)
builtin(include,config/ac_check_umfpack.m4)

AC_SUITESPARSE_PATH()
AC_CHECK_AMD()

if test "$with_suitesparse" != no; then	
  if test "xx${amd_libs}" != "xx" -a "x${amd_includedir}" != "xNO"; then
   AC_MSG_RESULT([using "$amd_libs" for amd libraries])
   AC_MSG_RESULT([using "-I${amd_includedir}" for amd includes])
  fi

  if test "xx${amd_libs}" != "xx" -a "x${amd_includedir}" != "xNO"; then
    AC_CHECK_UMFPACK()
    if test "xx$umfpack_libs" != "xx" -a "x${umfpack_includedir}" != "xNO"; then
     AC_DEFINE(WITH_UMFPACK,[],[umfpack library])
     AC_MSG_RESULT([using "$umfpack_libs" for umfpack libraries])
     UMFPACK_LIBS=$umfpack_libs
     UFSPARSE_LIB=libumfpack
     if test "x${umfpack_includedir}" != "x${amd_includedir}"; then
      AC_MSG_RESULT([using "-I${umfpack_includedir} -I${amd_includedir}" for umfpack includes])
      CC_OPTIONS="${CC_OPTIONS} -I${umfpack_includedir} -I${amd_includedir}"
     else
      AC_MSG_RESULT([using "-I${umfpack_includedir}" for umfpack includes])
      CC_OPTIONS="${CC_OPTIONS} -I${umfpack_includedir}"
     fi
    fi
  fi

  builtin(include,config/ac_check_cholmod.m4)
  AC_CHECK_COLAMD()
  if test "xx$colamd_libs" != "xx" -a "x${colamd_includedir}" != "xNO" ; then
     AC_MSG_RESULT([using "$colamd_libs" for colamd libraries])
     AC_MSG_RESULT([using "-I${colamd_includedir}" for colamd includes])
  fi
  
  if test "xx$colamd_libs" != "xx" -a "x${colamd_includedir}" != "xNO" ; then
    AC_CHECK_CHOLMOD()
    if test "xx$cholmod_libs" != "xx"  -a "x${cholmod_includedir}" != "xNO" ; then
     AC_DEFINE(WITH_CHOLMOD,[],[cholmod library])
     AC_MSG_RESULT([using "$cholmod_libs" for cholmod libraries])
     CHOLMOD_LIBS=$cholmod_libs
     if test "x${cholmod_includedir}" != "x${colamd_includedir}"; then
      AC_MSG_RESULT([using "-I${cholmod_includedir} -I${colamd_includedir}" for cholmod includes])
      CC_OPTIONS="${CC_OPTIONS} -I${cholmod_includedir} -I${colamd_includedir}"
     else
      AC_MSG_RESULT([using "-I${cholmod_includedir}" for cholmod includes])
      CC_OPTIONS="${CC_OPTIONS} -I${cholmod_includedir}"
     fi
    fi
  fi

  if test "xx$umfpack_libs" != "xx" ; then HAVE_UMFPACK="yes"; else HAVE_UMFPACK="no"; fi
  if test "xx$cholmod_libs" != "xx" ; then HAVE_CHOLMOD="yes"; else HAVE_CHOLMOD="no"; fi
  
  if test "xx$cholmod_libs" != "xx" ; then
    AC_CHECK_SPQR()
    if test "xx$spqr_libs" != "xx"  -a "x${spqr_includedir}" != "xNO" ; then
     AC_DEFINE(WITH_SPQR,[],[spqr library])
     AC_MSG_RESULT([using "$spqr_libs" for spqr libraries])
     SPQR_LIBS=$spqr_libs
     if test "x${spqr_includedir}" != "x${cholmod_includedir}"; then
      AC_MSG_RESULT([using "-I${spqr_includedir}" for spqr includes])
      CC_OPTIONS="${CC_OPTIONS} -I${spqr_includedir} "
     else
      AC_MSG_RESULT([using "-I${spqr_includedir}" for spqr includes])
      CC_OPTIONS="${CC_OPTIONS}"
     fi
    fi
  fi
  
  # try a link of both libraries and suitesparseconfig
  
  builtin(include,config/ac_check_suitesparse.m4)
  
  if test "xx$umfpack_libs" == "xx" ; then
    AC_CHECK_SUITESPARSE()
    if test "xx$umfpack_libs" != "xx" ; then
      HAVE_UMFPACK="yes"
      HAVE_CHOLMOD="yes"
      AC_DEFINE(WITH_UMFPACK,[],[umfpack library])
      AC_DEFINE(WITH_CHOLMOD,[],[cholmod library])
      AC_MSG_RESULT([using "$umfpack_libs" for umfpack libraries])
      AC_MSG_RESULT([using "$cholmod_libs" for cholmod libraries])
      UMFPACK_LIBS=$umfpack_libs
      UFSPARSE_LIB=libumfpack
      CHOLMOD_LIBS=$cholmod_libs
      if test "x${umfpack_includedir}" != "x${amd_includedir}"; then
       AC_MSG_RESULT([using "-I${umfpack_includedir} -I${amd_includedir}" for umfpack includes])
       CC_OPTIONS="${CC_OPTIONS} -I${umfpack_includedir} -I${amd_includedir}"
      else
       AC_MSG_RESULT([using "-I${umfpack_includedir}" for umfpack includes])
       CC_OPTIONS="${CC_OPTIONS} -I${umfpack_includedir}"
      fi
      AC_CHECK_SPQR()
      if test "xx$spqr_libs" != "xx"  -a "x${spqr_includedir}" != "xNO" ; then
        AC_DEFINE(WITH_SPQR,[],[spqr library])
        AC_MSG_RESULT([using "$spqr_libs" for spqr libraries])
        SPQR_LIBS=$spqr_libs
        if test "x${spqr_includedir}" != "x${cholmod_includedir}"; then
          AC_MSG_RESULT([using "-I${spqr_includedir}" for spqr includes])
          CC_OPTIONS="${CC_OPTIONS} -I${spqr_includedir} "
        else
          AC_MSG_RESULT([using "-I${spqr_includedir}" for spqr includes])
          CC_OPTIONS="${CC_OPTIONS}"
        fi
      fi
    else
      HAVE_UMFPACK="no";
      HAVE_CHOLMOD="no"
    fi
  fi

  if test "xx$spqr_libs" != "xx"    ; then HAVE_SPQR="yes"; else HAVE_SPQR="no"; fi

else
  HAVE_UMFPACK="no";
  HAVE_CHOLMOD="no"
fi


#################
## fftw
#################

if test "$with_fftw3" != no; then
   ## search for fftw3#
   if test "x$PKG_CONFIG" != x; then # try first to use pkg-config
      ## If fftw3.pc is found, set FFTW3_CFLAGS and FFTW3_LIBS
      PKG_CHECK_MODULES(FFTW3, fftw3 >= 3.0, HAVE_FFTW3="yes", HAVE_FFTW3="no")
      ## In case of success I just want fftw3 be added in GTK_PKGS_CFLAGS
      if test "$HAVE_FFTW3" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS fftw3"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS fftw3"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 FFTW3_CFLAGS=""
	 FFTW3_LIBS=""
      fi
   fi
   if test "$HAVE_FFTW3" = "no"; then # try to find fftw3 at usual places
     AC_CHECK_HEADERS(
        [fftw3.h],
        AC_CHECK_LIB(
           [fftw3],
           [fftw_plan_dft_1d],
           FFTW3_CFLAGS=
           FFTW3_LIBS="-lfftw3 -lm"
           [HAVE_FFTW3="yes"],
           [HAVE_FFTW3="no"]),
        [HAVE_FFTW3="no"])
   fi
else
   HAVE_FFTW3="no"
fi

if test "$HAVE_FFTW3" = "yes"; then
  AC_DEFINE(WITH_FFTW3,[],[fast fourrier transform])
  IN_FFTPACK=NOTHING
else
  IN_FFTPACK=FFTPACK
fi

#################
## libtirpc
#################

HAVE_TIRPC="no"

if test "x$PKG_CONFIG" != x; then # try first to use pkg-config
   ## libtirpc coud be a solution to obtain an xdr library
   ## but this is not necessary since we use an internal xdr library 
   #### PKG_CHECK_MODULES(TIRPC, libtirpc , HAVE_TIRPC="yes", HAVE_TIRPC="no")
   ## In case of success I just want libtirpc be added in GTK_PKGS_CFLAGS
   #### if test "$HAVE_TIRPC" = "yes"; then
   #### 	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS libtirpc"
   #### 	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS libtirpc"
   ####       GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
   ####       GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
   #### 	 XDR=LTIRPC
   #### fi
   HAVE_TIRPC="no"
fi

if test "$HAVE_TIRPC" = "yes"; then
  AC_DEFINE(HAVE_TIRPC,[],[tirpc library for xdr])
fi

#################
## gmp
#################

if test "$with_gmp" != no; then
   ## search for gmp since gmp.pc does not exists
   ## the next test is deactivated
   if test "x$PKG_CONFIG" == xDEACTIVATED ; then
      ## try first to use pkg-config
      ## If gmp.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since gmp.pc does not exists
      PKG_CHECK_MODULES(GMP, gmp >= 1.0, HAVE_GMP="yes", HAVE_GMP="no")
      ## In case of success I just want fftw3 be added in GTK_PKGS_CFLAGS
      if test "$HAVE_GMP" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS gmp"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS gmp"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 GMP_CFLAGS=""
	 GMP_LIBS=""
      fi
   fi
   HAVE_GMP=no
   if test "$HAVE_GMP" = "no"; then # try to find gmp at usual places
     AC_CHECK_HEADERS(
        [gmp.h],
        AC_CHECK_LIB(
           [gmp],
           [__gmpz_mul],
           GMP_CFLAGS=
           GMP_LIBS="-lgmp"
           [HAVE_GMP="yes"],
           [HAVE_GMP="no"]),
        [HAVE_GMP="no"])
   fi
else
   HAVE_GMP="no"
fi

if test "$HAVE_GMP" = "yes"; then
  AC_DEFINE(WITH_GMP,[],[gmp multiprecision library])
fi

#################
## libsndfile
#################

SNDFILE_LIB=

if test "$with_sndfile" != no; then
   ## search for sndfile
   if test "x$PKG_CONFIG" != x ; then
      ## try first to use pkg-config
      ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since sndfile.pc does not exists
      PKG_CHECK_MODULES(SNDFILE, sndfile >= 1.0, HAVE_SNDFILE="yes", HAVE_SNDFILE="no")
      ## In case of success I just want fftw3 be added in GTK_PKGS_CFLAGS
      if test "$HAVE_SNDFILE" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS sndfile"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS sndfile"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 SNDFILE_CFLAGS=""
	 SNDFILE_LIBS=""
      fi
   fi
   if test "$HAVE_SNDFILE" = "no"; then # try to find sndfile at usual places
     AC_CHECK_HEADERS(
        [sndfile.h],
        AC_CHECK_LIB(
           [sndfile],
           [sf_write_double],
           SNDFILE_CFLAGS=
           SNDFILE_LIBS="-lsndfile"
           [HAVE_SNDFILE="yes"],
           [HAVE_SNDFILE="no"]),
        [HAVE_SNDFILE="no"])
   fi
else
   HAVE_SNDFILE="no"
fi

if test "$HAVE_SNDFILE" = "yes"; then
  AC_DEFINE(WITH_SNDFILE,[],[soundfile library])
  SNDFILE_LIB=libsndfile
fi

#################
## libasound
#################

if test "$with_asound" != no; then
   ## search for sndfile
   if test "x$PKG_CONFIG" != x ; then
      ## try first to use pkg-config
      ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since sndfile.pc does not exists
      PKG_CHECK_MODULES(ASOUND, alsa >= 1.0, HAVE_ASOUND="yes", HAVE_ASOUND="no")
      ## In case of success I just want fftw3 be added in GTK_PKGS_CFLAGS
      if test "$HAVE_ASOUND" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS alsa"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS alsa"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 ASOUND_CFLAGS=""
	 ASOUND_LIBS=""
      fi
   fi
   if test "$HAVE_ASOUND" = "no"; then # try to find sndfile at usual places
     AC_CHECK_HEADERS(
        [sndfile.h],
        AC_CHECK_LIB(
           [asound],
           [alsa_open],
           ASOUND_CFLAGS=
	   ASOUND_LIBS="-lasound"
           [HAVE_ASOUND="yes"],
           [HAVE_ASOUND="no"]),
        [HAVE_ASOUND="no"])
   fi
else
   HAVE_ASOUND="no"
fi

if test "$HAVE_ASOUND" = "yes"; then
  AC_DEFINE(WITH_ASOUND,[],[asound support])
fi

#################
## portaudio
## only searched if sndfile is already present
#################

PORTAUDIO_LIB=
HAVE_PORTAUDIO=no

if test "$HAVE_SNDFILE" = "yes"; then
if test "$with_portaudio" != "no"; then
 if test "x$PKG_CONFIG" != x ; then
      ## try first to use pkg-config
      ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since sndfile.pc does not exists
      PKG_CHECK_MODULES(PORTAUDIO, portaudio-2.0 >= 19, HAVE_PORTAUDIO="yes", HAVE_PORTAUDIO="no")
      ## In case of success I just want portaudio be added in GTK_PKGS_CFLAGS
      if test "$HAVE_PORTAUDIO" = "yes"; then
      	 # we also need gthread-2.0 for our portaudio files.
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS portaudio-2.0 gthread-2.0"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS portaudio-2.0 gthread-2.0"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 PORTAUDIO_CFLAGS=""
	 PORTAUDIO_LIBS=""
      fi
 fi
 if test "$HAVE_PORTAUDIO" = "no"; then # try to find portaudio at usual places
     AC_CHECK_HEADERS(
        [portaudio.h],
        AC_CHECK_LIB(
           [portaudio],
           [Pa_Initialize],
           PORTAUDIO_CFLAGS=
           PORTAUDIO_LIBS="-lportaudio"
           [HAVE_PORTAUDIO="yes"],
           [HAVE_PORTAUDIO="no"]),
        [HAVE_PORTAUDIO="no"])
 fi
fi
fi

if test "$HAVE_PORTAUDIO" = "yes"; then
  AC_DEFINE(WITH_PORTAUDIO,[],[portaudio library])
  PORTAUDIO_LIB=libportaudio
fi

#########################
## graphviz
#########################

if test "$with_graphviz" != "no"; then
 if test "x$PKG_CONFIG" != x ; then
      ## try first to use pkg-config
      ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since sndfile.pc does not exists
      PKG_CHECK_MODULES(GRAPHVIZ, libgvc >= 2.36.0 , HAVE_GRAPHVIZ="yes", HAVE_GRAPHVIZ="no")
      ## In case of success I just want portaudio be added in GTK_PKGS_CFLAGS
      if test "$HAVE_GRAPHVIZ" = "yes"; then
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS libgvc"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS libgvc"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 GRAPHVIZ_CFLAGS=""
	 GRAPHVIZ_LIBS=""
      fi
 fi
else 
 HAVE_GRAPHVIZ="no"
fi

if test "$HAVE_GRAPHVIZ" = "yes"; then
  AC_DEFINE(WITH_GRAPHVIZ,[],[graphviz library])
  GRAPHVIZ_LIB=libgraphviz
fi

#################
## qhull
#################

HAVE_QHULL=no
QHULL_LIB=
QHULL_LIBS=

if test "$with_qhull" != "no"; then
   AC_CHECK_HEADERS([qhull/libqhull.h],[HAVE_QHULL_LIBHULL="yes"],[HAVE_QHULL_LIBHULL="no"])
   if test "$HAVE_QHULL_LIBHULL" = "yes"; then
      AC_CHECK_LIB([qhull],[qh_new_qhull], [HAVE_QHULL="yes"], [HAVE_QHULL="no"])
      AC_CHECK_HEADERS([qhull/io.h],[HAVE_QHULL_IO="yes"],[HAVE_QHULL_IO="no"])
      AC_CHECK_HEADERS([qhull/qh-io.h],[HAVE_QHULL_QH_IO="yes"],[HAVE_QHULL_QH_IO="no"])
   else
      AC_CHECK_HEADERS([libqhull/libqhull.h],[HAVE_LIBQHULL_LIBHULL="yes"],[HAVE_LIBQHULL_LIBHULL="no"])
      if test "$HAVE_LIBQHULL_LIBHULL" = "yes"; then
         AC_CHECK_LIB([qhull],[qh_new_qhull], [HAVE_QHULL="yes"], [HAVE_QHULL="no"])
         AC_CHECK_HEADERS([libqhull/io.h],[HAVE_LIBQHULL_IO="yes"],[HAVE_LIBQHULL_IO="no"])
         AC_CHECK_HEADERS([libqhull/qh-io.h],[HAVE_LIBQHULL_QH_IO="yes"],[HAVE_LIBQHULL_QH_IO="no"])
      fi
   fi
fi

if test "$HAVE_QHULL" = "yes"; then
  AC_DEFINE(WITH_QHULL,[],[qhull library])
  QHULL_CFLAGS=
  QHULL_LIB=libqhull
  QHULL_LIBS=-lqhull
  LIBS="$QHULL_LIBS $LIBS"
fi

#################
## mongodb C api
#################

HAVE_MONGODB_C=no
MONGODB_C_FILE=

if test "$with_mongodb" != "no"; then
 if test "x$PKG_CONFIG" != x ; then
      ## try first to use pkg-config
      ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
      ## this is not supposed to work since sndfile.pc does not exists
      PKG_CHECK_MODULES(MONGODB_C, libmongoc-1.0 >= 0.90.1 , HAVE_MONGODB_C="yes", HAVE_MONGODB_C="no")
      ## In case of success I just want portaudio be added in GTK_PKGS_CFLAGS
      if test "$HAVE_MONGODB_C" = "yes"; then
      	 # we also need gthread-2.0 for our portaudio files.
	 GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS libmongoc-1.0"
	 GTK_PKGS_LIBS="$GTK_PKGS_LIBS libmongoc-1.0"
         GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
         GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
	 MONGODB_C_FILE=bson.o
      fi
 fi
fi

if test "$HAVE_MONGODB_C" = "yes"; then
  AC_DEFINE(WITH_MONGODB_C,[],[mongodb library])
fi

#########################
## libscipy
## use the library if repository is present
#########################

# AC_CHECK_FILE("src/libscipy-nsp", [libamos_exists="yes"], [libamos_exists="no"])

if test "$with_amoscephes" = yes; then
   AC_MSG_RESULT([using directory src/libscipy-nsp])
   AMOS_CEPHES_LIB=libscipy-nsp
   AC_DEFINE(WITH_LIBAMOS,[],[cephes amos library])
fi

#########################
## gobject introspection
#########################

HAVE_GI="no"

if test xx"$with_gtk" == xx; then 
   if test "$with_gi" != no; then
      ## search for gobject introspection
      if test "x$PKG_CONFIG" != x ; then
      	 ## try first to use pkg-config
         ## If sndfile.pc is found, set GMP_CFLAGS and GMP_LIBS
         ## this is not supposed to work since sndfile.pc does not exists
         PKG_CHECK_MODULES(GIR, gobject-introspection-1.0 >= 1.0 , HAVE_GI="yes", HAVE_GI="no")
         ## In case of success I just want  gobject-introspection-1.0 to be added in GTK_PKGS_CFLAGS
         if test "$HAVE_GI" = "yes"; then
	    GTK_PKGS_CFLAGS="$GTK_PKGS_CFLAGS  gobject-introspection-1.0"
  	    GTK_PKGS_LIBS="$GTK_PKGS_LIBS  gobject-introspection-1.0"
            GTKCFLAGS="\`$PKG_CONFIG $GTK_PKGS_CFLAGS --cflags\`"
            GTKLIBS="\`$PKG_CONFIG $GTK_PKGS_LIBS --libs\`"
         fi  
      fi	
   fi
fi 

if test "$HAVE_GI" = "yes"; then
  AC_DEFINE(WITH_GI,[],[gobject introspection library])
  GI_FILE=girepository.o
fi

#########################
## man vizualization
## webkit should be mandatory.
#########################

if test "x${have_webkit2}" = "xyes" ; then
   MAN_VIZUALIZATION="webkit2"
else
  if test "x${have_webkit}" = "xyes" ; then
   MAN_VIZUALIZATION="webkit-gtk"
  else
    if test "$GTKHTML" = yes; then
     MAN_VIZUALIZATION="gtkhtml2"
    else
     MAN_VIZUALIZATION="no man vizualization tool"
    fi
  fi
fi

#########################
## ocaml 
#########################

builtin(include,config/ocaml.m4)

AC_CHECK_FILE_ALWAYS("toolboxes/compilers/Makefile.incl.in",[scicos_scicosc="yes"], [scicos_scicosc="no"])
AC_CHECK_FILE_ALWAYS("toolboxes/simport/Make.ocaml.in",[scicos_simport="yes"], [scicos_simport="no"])
CAML_OUTPUTS=
TOOLBOX_COMPILERS=
TOOLBOX_SIMPORT=
COMPILERS_IN_FILE=
CAML_BYT_COMP_FLAGS="-strict-sequence -warn-error +A-e-70-69 -annot -g"
CAML_BIN_COMP_FLAGS="-strict-sequence -w +A-e-70-69 -unsafe -noassert -inline 10000"

OCAML_CHECK=no

# ocaml is needed for the following toolboxes 
if test "$scicos_scicosc" = "yes"; then
   OCAML_CHECK=yes
   TOOLBOX_COMPILERS=compilers
   CAML_OUTPUTS="$CAML_OUTPUTS toolboxes/compilers/Makefile.incl"
fi

if test "$scicos_simport" = "yes"; then
   OCAML_CHECK=yes
   TOOLBOX_SIMPORT=simport
   CAML_OUTPUTS="$CAML_OUTPUTS toolboxes/simport/Make.ocaml"
fi 

if test "$OCAML_CHECK" = "yes"; then 
   AC_PROG_OCAML
   AC_PROG_OCAMLYACC
   AC_PROG_OCAMLLEX
   AC_PROG_HTMLC
   AC_PROG_OCAMLPRINTC
   AC_PROG_DUNE
   AC_PROG_OPAM
      
   if test "$OCAMLPRINTC" = "no"; then
      # just do noting
      OCAMLPRINTC=echo
      AC_SUBST(OCAMLPRINTC)
   fi
   if test "$OCAMLC" = "no"; then
 	 AC_MSG_WARN([Ocaml compiler is not found, toolboxes/compilers will not be compiled])
   else 
        TOOLBOX_COMPILERS=compilers
        AC_SUBST(CAML_BYT_COMP_FLAGS)
        AC_SUBST(CAML_BIN_COMP_FLAGS)
   fi			
   # compilers will copy executables in bin/
   COMPILERS_SRC_INSTALL_DIR=../..
   AC_SUBST(COMPILERS_SRC_INSTALL_DIR)

   # To be done, check for num
   # $OCAML_PKG_num will be num or no
   AC_CHECK_OCAML_PKG(num)
   # echo ZZZZZZZZ  $OCAML_PKG_num
   AC_CHECK_OCAML_MODULE(Inum,num,[Num],[+../num])
   # echo ZZZZZZZZ  $Inum
   # chercher aussi
   # ocamlfind query -i-format num
fi 


#########################
## List of default toolboxes 
#########################

TOOLBOXES="$TOOLBOX_COMPILERS $TOOLBOX_SIMPORT"
# add scicos if found
TOOLBOX=scicos-4.4;
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])
# add codegen-peval if found
TOOLBOX=codegen-peval
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])
# add modnum if found
TOOLBOX=modnum_nsp;
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])
# add coselica if found
TOOLBOX=coselica-0.4.8-nsp;
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])
# add coselica if found
TOOLBOX=coselica-0.7
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])
# add distmesh if found
TOOLBOX=distmesh;
AC_CHECK_FILE_ALWAYS("toolboxes/$TOOLBOX",[TOOLBOXES="$TOOLBOXES $TOOLBOX"])

AC_SUBST(TOOLBOXES)

#########################
## substituting variables
#########################

AC_SUBST(SHAREDWIN32)
AC_SUBST(LIBEXE)
AC_SUBST(LIB_TARGET)
AC_SUBST(SHREXT_NAME)
AC_SUBST(RM)
AC_SUBST(AR)
AC_SUBST(DATE)
AC_SUBST(AR_FLAGS)
AC_SUBST(RC)
AC_SUBST(RC_FLAGS)
AC_SUBST(FILES_TO_CLEAN)
AC_SUBST(CC)
AC_SUBST(CC_OPTIONS)
AC_SUBST(CXX_OPTIONS)
AC_SUBST(CC_LDFLAGS)
AC_SUBST(CC_PICFLAGS)
AC_SUBST(FC)
AC_SUBST(FC_OPTIONS)
AC_SUBST(FC_OPTIONS1)
AC_SUBST(CC_OPTIONS1)
AC_SUBST(FC_OPTIONS2)
AC_SUBST(FC_LDFLAGS)
AC_SUBST(FC_PICFLAGS)
AC_SUBST(LD)
AC_SUBST(LD_LDFLAGS)
AC_SUBST(NSP_SCRIPT)
AC_SUBST(FGETARG)
AC_SUBST(HPPA_OLD)
AC_SUBST(DLDLIB)
AC_SUBST(DLD_SUBDIR)
AC_SUBST(XMULIB)
AC_SUBST(GTKCFLAGS)
AC_SUBST(GTKLIBS)
AC_SUBST(GLU_LIBS)
AC_SUBST(TERMCAPLIB)
AC_SUBST(MAIN)
AC_SUBST(MAKEFILE_TARGET)
AC_SUBST(PERICAIRO)
AC_SUBST(GUILIB)
AC_SUBST(GZVT)
AC_SUBST(LIBXDR_LOCAL)
AC_SUBST(LIBXDR)
AC_SUBST(LIBXDRA)
AC_SUBST(XDR)
AC_SUBST(WINXFLAGS)
AC_SUBST(MENUSOBJS)
AC_SUBST(MALLOC)
AC_SUBST(PVMARCH)
AC_SUBST(PVMLIB)
AC_SUBST(PVMNSPDIR)
AC_SUBST(PVMGLIB)
AC_SUBST(PVMTARGET)
AC_SUBST(PVMROOT)
AC_SUBST(PVMROOTR)
AC_SUBST(PVMINST)
AC_SUBST(PVMINCLUDE)
AC_SUBST(PVMHOSTERFILES)
AC_SUBST(PVMHOSTER)
# tcltk
AC_SUBST(TCLTK_INC_PATH)
AC_SUBST(TCLTK_LIBS)
AC_SUBST(TCLTK_NSPDIR)
#
AC_SUBST(NOINLINE)
AC_SUBST(WHICH_BLAS)
AC_SUBST(ATLAS_DIR)
AC_SUBST(IN_ATLAS)
AC_SUBST(IN_FFTPACK)
AC_SUBST(FFTW3_CFLAGS)
AC_SUBST(FFTW3_LIBS)
AC_SUBST(GMP_CFLAGS)
AC_SUBST(GMP_LIBS)
AC_SUBST(SNDFILE_CFLAGS)
AC_SUBST(SNDFILE_LIBS)
AC_SUBST(SNDFILE_LIB)
AC_SUBST(PORTAUDIO_CFLAGS)
AC_SUBST(PORTAUDIO_LIBS)
AC_SUBST(PORTAUDIO_LIB)
AC_SUBST(QHULL_CFLAGS)
AC_SUBST(QHULL_LIBS)
AC_SUBST(QHULL_LIB)
AC_SUBST(HAVE_QHULL)
AC_SUBST(GRAPHVIZ_CFLAGS)
AC_SUBST(GRAPHVIZ_LIBS)
AC_SUBST(GRAPHVIZ_LIB)
#
AC_SUBST(ASOUND_CFLAGS)
AC_SUBST(ASOUND_LIBS)
AC_SUBST(SHELL)
AC_SUBST(DLLTOOL)
AC_SUBST(LD)
AC_SUBST(LIBM)
AC_SUBST(LIBTOOL)
AC_SUBST(LIBTOOL_DEPS)
AC_SUBST(LN_S)
AC_SUBST(NM)
AC_SUBST(OBJDUMP)
AC_SUBST(PACKAGE)
AC_SUBST(RANLIB)
AC_SUBST(STATIC)
AC_SUBST(NSP_VERSION)
AC_SUBST(NSP_HOST_TYPE)
AC_SUBST(CPPFLAGS)
AC_SUBST(LDFLAGS)
AC_SUBST(LIBS)
AC_SUBST(FLIBS)
AC_SUBST(FLIBS_SH)
#AC_SUBST(CC)
AC_SUBST(CFLAGS)
AC_SUBST(FC_USE_CDEC)
AC_SUBST(FC_SUBDIR)
AC_SUBST(BLPR_SCRIPTS)
AC_SUBST(SED_CYGDRIVE)
AC_SUBST(F2C_SUBDIR)
AC_SUBST(EXAMPLES_TESTS)
AC_SUBST(IMPPREF)
AC_SUBST(IMPENV)
AC_SUBST(ZZLEDT)
AC_SUBST(STRIP)
AC_SUBST(PERIGLEXT)
AC_SUBST(HELP_OBJS)
AC_SUBST(WEBKIT_GEN)
AC_SUBST(WEBKIT2_REP)
AC_SUBST(GTKPLUGBUG)
AC_SUBST(MPLUSLIB)
AC_SUBST(MPLUSLIBDIR)
AC_SUBST(ENABLE_DEBUG)
AC_SUBST(UMFPACK_LIBS)
AC_SUBST(CHOLMOD_LIBS)
AC_SUBST(SPQR_LIBS)
AC_SUBST(BLAS_LIBS)
AC_SUBST(LAPACK_LIBS)
AC_SUBST(BLAS_LOCAL)
AC_SUBST(LAPACK_LOCAL)
AC_SUBST(GTK_PKGS_CFLAGS)
AC_SUBST(UFSPARSE_LIB)
AC_SUBST(SYST_FILES)
AC_SUBST(RC_FILE)
AC_SUBST(DUMPEXTS)
AC_SUBST(ZLIB_LIBS)
AC_SUBST(GTKSOURCEVIEW_OBJS)
AC_SUBST(AMOS_CEPHES_LIB)
AC_SUBST(STDCPP_LIBS)
AC_SUBST(MONGODB_C_FILE)
AC_SUBST(VTE_FILE)
AC_SUBST(VTE_PKG)

# for summary file

AC_SUBST(HAVE_FFTW3)
AC_SUBST(HAVE_OPENGL)
AC_SUBST(HAVE_SNDFILE)
AC_SUBST(HAVE_GI)
AC_SUBST(HAVE_PORTAUDIO)
AC_SUBST(HAVE_MONGODB_C)
AC_SUBST(HAVE_GRAPHVIZ)
AC_SUBST(HAVE_ASOUND)
AC_SUBST(HAVE_GLPK)
AC_SUBST(HAVE_CLP)
AC_SUBST(HAVE_CHOLMOD)
AC_SUBST(HAVE_UMFPACK)
AC_SUBST(HAVE_SPQR)
AC_SUBST(HAVE_EPOXY)
AC_SUBST(have_gtksourceview)
AC_SUBST(MAN_VIZUALIZATION)
AC_SUBST(GTK_PKG)
AC_SUBST(GTK_PKGS_CFLAGS)
AC_SUBST(LAPACK_LIBS) AC_SUBST(BLAS_LIBS)
AC_SUBST(CC)
AC_SUBST(CC_OPTIONS)
AC_SUBST(FC)
AC_SUBST(FC_OPTIONS)
AC_SUBST(NSP_ISS)
AC_SUBST(NSP_ISS_GTK)
AC_SUBST(SCICOS_GEN_LIB)
AC_SUBST(GTKDIR)
AC_SUBST(GRAPHICS_LIB_OLD)
AC_SUBST(GI_FILE)
AC_SUBST(GTK_OSX)

AC_SUBST(CROSS)
AC_SUBST(CROSS_VERSION)
AC_SUBST(CROSS_POPULATE)
AC_SUBST(TARGET_MACHINE)
AC_SUBST(CROSS_COPIER)

AC_SUBST(FPIC)

AC_CONFIG_FILES([Makefile.incl Makefile nsp.iss scripts/Makefile src/Makefile src/graphics-old/Makefile  src/graphics-new/Makefile src/menus/Makefile config/Makemex config/Makeso.incl scripts/nsp.g scripts/nsp-gtk2.g scripts/nsp-gtk3.g src/include/nsp/version.h src/gtksci/Makefile pvm3/Makefile pvm3/hoster/Makefile.aimk pvm3/lib/pvmarch src/gzvt2/Makefile src/interp/Makefile config/Makefile.linux src/liblapack/Makefile src/libfft/Makefile src/include/nsp/shext.h src/system/Makefile config/Version.incl config/summary.txt src/types-test/Makefile config/Makefile.incl.mak src/gtk3/Makefile src/gtk2/Makefile config/Makefile.mingw32 toolboxes/Makefile $CAML_OUTPUTS config/Make.ocaml pvm3/conf/LINUXX86_64.def src/include/nsp/machine.h])
AC_OUTPUT

# should be executable
chmod +x pvm3/lib/pvmarch

echo
echo
echo "*******************"
echo "*     Summary     *"
echo "*******************"
echo
echo "FFTW3 support..........:" $HAVE_FFTW3
echo "OpenGl support.........:" $HAVE_OPENGL
echo "Sndfile support........:" $HAVE_SNDFILE
echo "Portaudio support......:" $HAVE_PORTAUDIO
echo "Mongodb support........:" $HAVE_MONGODB_C
echo "Graphviz support.......:" $HAVE_GRAPHVIZ
echo "Asound support.........:" $HAVE_ASOUND
echo "Glpk support...........:" $HAVE_GLPK
echo "Clp support............:" $HAVE_CLP
echo "Cholmod support........:" $HAVE_CHOLMOD
echo "Umfpack support........:" $HAVE_UMFPACK
echo "Spqr support...........:" $HAVE_SPQR
echo "GtkSourceView support..:" $have_gtksourceview
echo "gobject-introspection..:" $HAVE_GI
echo "epoxy support..........:" $HAVE_EPOXY
echo "qhull support..........:" $HAVE_QHULL
echo "man vizualization......:" $MAN_VIZUALIZATION
echo ""
echo "Managed by pkg-config..:" $GTK_PKGS_CFLAGS
echo "Lapack and Blas........:" $LAPACK_LIBS $BLAS_LIBS
if test "$HAVE_GMP" = "yes"; then
   echo "gmp....................:" $GMP_LIBS
fi
if test "xx$ZLIB_LIBS" != "xx"; then
   echo "zlib...................:" $ZLIB_LIBS
fi
echo "Terminal...............:" $TERMCAPLIB
if test "xx$cholmod_libs" != "xx" ; then
   echo "cholmod................:" $CHOLMOD_LIBS
fi
if test "xx$umfpack_libs" != "xx" ; then
   echo "umfpack................:" $UMFPACK_LIBS
fi
if test "xx$spqr_libs" != "xx" ; then
   echo "spqr...................:" $SPQR_LIBS
fi
if test X"$enable_cairo_image" == Xyes; then
   echo "default graphic driver.:" gtk/cairo
else
   echo "default graphic driver.:" gtk
fi
cairo_out=""
if test X"$enable_cairo_pdf" == Xyes; then
   cairo_out=" pdf"
fi
if test X"$enable_cairo_ps" == Xyes; then
   cairo_out="${cairo_out} ps"
fi
if test X"$enable_cairo_svg" == Xyes; then
   cairo_out="${cairo_out} svg"
fi
echo "cairo output files.....:" $cairo_out
echo
if test "x${have_webkit2}" = "xyes" ; then
   man_browser="webkit2"
else
if test "x${have_webkit}" = "xyes" ; then
   man_browser="webkit"
else
if test "$GTKHTML" = yes; then
   man_browser="gtkhtml2"
else
   man_browser="no browser !"
fi
fi
fi
echo "man browser............: " $man_browser
echo
echo "C compiler.............:" $CC
echo "C options..............:" $CC_OPTIONS
echo "C ldflags..............:" $CC_LDFLAGS
echo "Fortran compiler.......:" $FC
echo "Fortran options........:" $FC_OPTIONS
echo "Fortran ldflags........:" $FC_LDFLAGS
echo

# if toolboxes/compilers is present then we need ocaml to compile the toolbox 
if test "$scicos_scicosc" = "yes"; then
   if test "$OCAMLC" = "no"; then
      echo "Ocaml compiler.........:" "no"
   else 
     TOOLBOX_COMPILERS=compilers
      echo "ocamlc compiler........:" "$OCAMLC"
      echo "ocamlopt compiler......:" "$OCAMLOPT"
      echo "ocamlc options.........:" "$CAML_BYT_COMP_FLAGS"
      echo "ocamlopt options.......:" "$CAML_BIN_COMP_FLAGS"

      if test "$DUNE_PROG" = "no"; then
        echo "dune...................:" "no"
      else
        echo "dune...................:" "yes"
      fi 
      if test "$OPAM_PROG" = "no"; then
        echo "opam...................:" "no"
      else
        echo "opam...................:" "yes"
      fi 
   fi			
fi 
echo 
echo "nsp toolboxes..........:" $TOOLBOXES
