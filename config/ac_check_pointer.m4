#===============================pointer size =============================
dnl These checks use AC_CHECK_SIZEOF which only compiles test programs
dnl (no execution), so they also give correct answers when cross-compiling
dnl (for example for win64 where sizeof(int*)=8, sizeof(int)=sizeof(long)=4).

AC_DEFUN([AC_CHECK_POINTER_SIZE_INT], [
dnl OUTPUTS
dnl  defines POINTER_INT if sizeof(int*) == sizeof(int)
AC_CHECK_SIZEOF([int *])
AC_CHECK_SIZEOF([int])
AC_MSG_CHECKING([if sizeof(int*) == sizeof(int)])
if test "$ac_cv_sizeof_int_p" = "0" || test "$ac_cv_sizeof_int" = "0"; then
	AC_MSG_ERROR([cannot determine sizeof(int*) or sizeof(int)])
fi
if test "$ac_cv_sizeof_int_p" = "$ac_cv_sizeof_int"; then
	AC_MSG_RESULT([yes])
	AC_DEFINE(POINTER_INT,[],[sizeof pointer is sizeof int])
else
	AC_MSG_RESULT([no])
fi
]) dnl End of AC_CHECK_POINTER_SIZE_INT


AC_DEFUN([AC_CHECK_POINTER_SIZE_LONG], [
dnl OUTPUTS
dnl  defines POINTER_LONG if sizeof(int*) == sizeof(long)
AC_CHECK_SIZEOF([int *])
AC_CHECK_SIZEOF([long])
AC_MSG_CHECKING([if sizeof(int*) == sizeof(long)])
if test "$ac_cv_sizeof_int_p" = "0" || test "$ac_cv_sizeof_long" = "0"; then
	AC_MSG_ERROR([cannot determine sizeof(int*) or sizeof(long)])
fi
if test "$ac_cv_sizeof_int_p" = "$ac_cv_sizeof_long"; then
	AC_MSG_RESULT([yes])
	AC_DEFINE(POINTER_LONG,[],[sizeof pointer is sizeof long])
else
	AC_MSG_RESULT([no])
fi
]) dnl End of AC_CHECK_POINTER_SIZE_LONG
