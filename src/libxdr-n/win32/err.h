/* compatibility header: build libxdr-n with mingw */
#include <stdio.h>
#define warnx(...) (fprintf(stderr, __VA_ARGS__), fputc('\n', stderr))
