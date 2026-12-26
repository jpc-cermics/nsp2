# The git was moved to the organisation nsp-project 

You must update your git clone with 

git remote set-url origin git@github.com:nsp-project/nsp2.git

# Nsp is a Scientific Software Package. 

* It is based on a complete new rewrite of ScilabGtk
* The interpreter is written in C and objects with an internal class system.
* Gtk toolkit can be used from Nsp through a set of generated wrappers. The language bindings and class for Nsp are generated, the generator being based on the pygtk generator for python.
* It is modular (modular interpreter design, possible dynamic link of internal and external libraries).
* It is a GPL software.

- Author(s):
  - Jean-Philippe Chancelier
  - Bruno Pinçon 
  - François Delebecque 
  - many others for used libraries

Since November 2026, the current updates of nsp (Windows cross-compilation,
GTK3 cleanup and preparation for GTK4, threads, console) are made with the
help of Claude, the AI assistant of Anthropic (through Claude Code).
  


## Download for Windows

A Windows 64-bit installer (built with GTK4) is available on the
[Releases page](https://github.com/jpc-cermics/nsp2/releases/latest):
[nsp-1.5-gtk4-w64.exe](https://github.com/jpc-cermics/nsp2/releases/download/v1.5-gtk4/nsp-1.5-gtk4-w64.exe).
The installer is not signed: Windows SmartScreen may show a warning
("More info" then "Run anyway").

## Building on Debian/Ubuntu

Packages needed to compile nsp2 with all optional features, with GTK4
(the default). The list for `--with-gtk3` is in the table below:

```bash
sudo apt install \
  build-essential gfortran autoconf automake libtool pkgconf \
  libblas-dev liblapack-dev \
  zlib1g-dev libncurses-dev libreadline-dev \
  libgtk-4-dev libgtksourceview-5-dev libwebkitgtk-6.0-dev \
  libepoxy-dev libgl-dev libglu1-mesa-dev \
  gobject-introspection \
  coinor-libclp-dev libglpk-dev libgmp-dev \
  libsuitesparse-dev libqhull-dev libfftw3-dev \
  libsndfile1-dev libasound2-dev portaudio19-dev \
  libgvc-dev libgvplugin-neato-layout8 libmongoc-dev libbson-dev \
  libgirepository-1.0-dev
```

| Feature | Package(s) |
|---|---|
| Compilers and build tools | `build-essential`, `gfortran`, `autoconf`, `automake`, `libtool`, `pkgconf` |
| Linear algebra | `libblas-dev`, `liblapack-dev` |
| Base | `zlib1g-dev`, `libncurses-dev`, `libreadline-dev` |
| GTK and OpenGL graphics | `libgtk-4-dev` (`libgtk-3-dev` with `--with-gtk3`), `libepoxy-dev`, `libgl-dev`, `libglu1-mesa-dev` |
| Editor | `libgtksourceview-5-dev` (`libgtksourceview-4-dev` with `--with-gtk3`) |
| Terminal (`--with-gtk3` only) | `libvte-2.91-dev` |
| GObject introspection (`--with-gi`) | `gobject-introspection` |
| Optimization | `coinor-libclp-dev`, `libglpk-dev` |
| GMP | `libgmp-dev` |
| Sparse matrices (UMFPACK, CHOLMOD, SPQR) | `libsuitesparse-dev` |
| Convex hull | `libqhull-dev` |
| FFT | `libfftw3-dev` |
| Sound | `libsndfile1-dev`, `libasound2-dev`, `portaudio19-dev` |
| Graphviz | `libgvc-dev`; `libgvplugin-neato-layout8` (run time: `neato`, `fdp`, `circo` and `twopi` layouts, `dot` needs nothing more) |
| MongoDB | `libmongoc-dev`, `libbson-dev` |
| HTML help browser | `libwebkitgtk-6.0-dev` (`libwebkit2gtk-4.1-dev` with `--with-gtk3`) |

GTK4 (>= 4.10, with `libgtksourceview-5-dev`) is the default. To build with GTK3
instead, use `./configure --with-gtk3` (or `--without-gtk4`), with
`libgtksourceview-4-dev`.

## running nsp 

The script bin/nsp will detect how to launch nsp 

- Wayland with XWayland: nsp with an x11 backend 
  this will work if the xwayland package is installed 
- Wayland without XWayland: nsp will use nsp -tv
- else: nsp -nw 

## Incompatible changes (scripts and toolboxes)

Changes made for the GTK4 port which may concern scripts or toolboxes:

- `xcursor` (December 2026) takes a cursor name instead of a GDK cursor
  number: `xcursor("move")`, `xcursor("crosshair")`, `xcursor("se-resize")`,
  `xcursor("pointer")`, ... (the CSS cursor names, see the documentation of
  `gdk_cursor_new_from_name`); `xcursor()` restores the default cursor.
  The `GDK.*` cursor constants will not exist with GTK4.
  Old calls such as `xcursor(52)` or `xcursor(GDK.CROSSHAIR)` now raise
  the error "First argument ... of function xcursor should be a string".
  Usual replacements: `GDK.FLEUR` (52) -> `"move"`, `GDK.CROSSHAIR` ->
  `"crosshair"`, `GDK.TOP_LEFT_CORNER` -> `"nw-resize"`,
  `GDK.BOTTOM_RIGHT_CORNER` -> `"se-resize"`, `GDK.PENCIL` -> `"pointer"`.
  The scicos toolbox is already updated.

## Cross-compiling for Windows from Linux

Nsp for Windows (64 bits) is cross-compiled on Linux: no Windows machine is
needed, the result is tested with `wine` and packaged with Inno Setup.
The `x86_64-w64-mingw32` binaries (32-bit Windows is obsolete and no longer
built) are produced with a single configuration:

| Script | C runtime | Compiler | Libraries |
|---|---|---|---|
| `config/configure-ucrt` | UCRT | gcc 16.2.0 built locally in `/opt/mingw-ucrt` | MSYS2 `ucrt64` packages in `/opt/msys2-ucrt` |

UCRT is the default environment of MSYS2: its `mingw64` (msvcrt) repository
is shrinking (about 950 packages against about 4000 for `ucrt64`;
`gtksourceview4`, `glpk`, `coin-or-clp`, `ocaml` are only in `ucrt64`).
Ubuntu provides the UCRT headers and binutils but no UCRT gcc, hence the
locally built toolchain.

The helper scripts live outside the repository, in a `mingw64-build`
directory (here `/usr/local/src/mingw64-build`):

```
mingw64-build/
  ucrt-toolchain/build-ucrt-toolchain.sh   UCRT cross gcc (C, C++, Fortran)
  ocaml-cross/build-ocaml-cross.sh         OCaml cross compiler + num
  msys2-extra/                             local builds for the mingw64 setup
                                           (gtksourceview4, glpk, coin-or clp)
  scripts/withucrt                         put the UCRT gcc first in PATH
  scripts/withmsys2-ucrt                   UCRT gcc + MSYS2 ucrt64 environment
  scripts/msys2-ucrt-pacman.conf           pacman configuration for ucrt64
  scripts/withmsys2, msys2-pacman.conf     same for mingw64 (msvcrt)
```

### 1. The UCRT cross toolchain

`ucrt-toolchain/build-ucrt-toolchain.sh` builds, in `/opt/mingw-ucrt`
(must exist and be writable), the same toolchain as MSYS2 `ucrt64`:
binutils 2.47, mingw-w64 v14.0.0 (`--with-default-msvcrt=ucrt`),
gcc 16.2.0 with C, C++ and Fortran, posix threads (winpthreads) and SEH
exceptions. Matching the MSYS2 configuration is what allows linking with
the MSYS2 libraries and shipping their `libstdc++-6.dll`,
`libgfortran-5.dll`, `libwinpthread-1.dll`.

* The target triplet stays `x86_64-w64-mingw32` (the only one known by
  `configure.ac` and most configure scripts): the toolchain is selected by
  the `PATH` order (`source mingw64-build/scripts/withucrt`).
* Each step leaves a marker in `build/`, a new run restarts after the last
  successful step.
* Check: a program built with it imports `api-ms-win-crt-*.dll` and never
  `msvcrt.dll` (`x86_64-w64-mingw32-objdump -p prog.exe | grep 'DLL Name'`).
* On this machine `/usr/bin/x86_64-w64-mingw32-g++` once was a local script
  running a Windows `g++.exe` under wine; it must be the alternatives link
  (`sudo update-alternatives --auto x86_64-w64-mingw32-g++`).

### 2. MSYS2 packages without Windows

The Ubuntu package `pacman-package-manager` installs MSYS2 packages in a
separate root, with dependency resolution:

```bash
sudo apt install pacman-package-manager
source /usr/local/src/mingw64-build/scripts/withmsys2-ucrt
msys2_ucrt_pacman -Sy --needed mingw-w64-ucrt-x86_64-{gtk4,gtksourceview5,libepoxy,gobject-introspection,zlib,readline,termcap,openblas,suitesparse,fftw,gmp,glpk,coin-or-clp,libsndfile,portaudio,graphviz,qhull,mongo-c-driver}
```

* `msys2_ucrt_pacman` runs `sudo pacman --config msys2-ucrt-pacman.conf
  --noscriptlet` and first creates the directories pacman requires
  (`GPGDir`, `HookDir`, ...). `--noscriptlet`: the post-install scripts are
  Windows scripts; the files they would generate are produced by
  `config/crosscopy-msys2.sh` (see below).
* Signatures are not checked (`SigLevel = Never`, downloads over https);
  the configuration file explains how to import `msys2-keyring`.
* The `.pc` files contain `prefix=/ucrt64`: `PKG_CONFIG_SYSROOT_DIR=/opt/msys2-ucrt`
  makes pkg-config prepend the sysroot, the `.pc` files are not edited.
* XDR: nsp uses its internal XDR library on Windows, the MSYS2
  `portablexdr` package is not needed.

### 3. Configure and build

```bash
./config/configure-ucrt
make
```

What happens (see `configure.ac`):

* the compilers are given with absolute paths (`CC=/opt/mingw-ucrt/bin/x86_64-w64-mingw32-gcc`,
  `CXX`, `F77`, `FC`): a later `make` without `withucrt` cannot silently
  use the Ubuntu (msvcrt) gcc which has the same name;
* `PKG_CONFIG_SYSROOT_DIR` and `MSYS2_PREFIX` are kept by configure and
  exported by `Makefile.incl`: pkg-config is called again at make time
  (GTK flags), so `make` does not need the `with*` scripts;
* `MSYS2_PREFIX` is the MSYS2 environment directory
  (`/opt/msys2-ucrt/ucrt64` or `/opt/msys2/mingw64`), taken from the
  environment or detected under `PKG_CONFIG_SYSROOT_DIR`; configure prints
  `using MSYS2 packages from ...`; the SuiteSparse headers are taken from
  `$MSYS2_PREFIX/include/suitesparse`;
* BLAS and LAPACK: `configure` finds `-lopenblas` by itself when there is no
  `libblas` (openblas provides both); `--with-blas=<lib> --with-lapack=<lib>`
  force another library (on Debian/Ubuntu `libblas.so.3` and `liblapack.so.3`
  are alternatives which may point to openblas:
  `update-alternatives --display libblas.so.3-x86_64-linux-gnu`).

### 4. Runtime files: `make cross-populate`

`cross-populate` runs `config/crosscopy-msys2.sh` (configure stops with
an error for a windows target when no MSYS2 packages are found):

* the dlls are found by following the imports (`objdump -p`) of
  `bin/*.exe`, `bin/libnsp.dll`, the gdk-pixbuf loaders, the gtk modules and
  the graphviz plugins (`core`, `dot_layout`, `neato_layout`, `pango`,
  `rsvg`, `poppler`), and copied **only** from `$MSYS2_PREFIX/bin`: mixing
  dlls from two distributions gives silent failures (wrong glyphs, ...);
  dlls left by a previous populate are removed;
* `etc/fonts`, `etc/gtk-3.0`, icons (Adwaita, hicolor), `gtksourceview-4`,
  glib schemas and themes are copied from MSYS2;
* the files normally generated by pacman hooks are produced:
  `share/glib-2.0/schemas/gschemas.compiled` (`glib-compile-schemas`),
  `lib/gdk-pixbuf-2.0/2.10.0/loaders.cache` (relative paths, generated
  with wine) and the graphviz configuration `bin/config8` (`dot -c`).

### 5. `.lib` import libraries

`libnsp.lib` (for Visual Studio users) is produced from `bin/libnsp.def`.
configure prefers `llvm-lib` (LLVM, a native Linux program accepting the
`lib.exe` arguments, e.g. `/usr/bin/llvm-lib-21`); the 32-bit `lib.exe` of
Visual Studio 2010 run with wine (`/mingw64/bin/lib.exe`, `/mingw64` being
a link to `/usr/x86_64-w64-mingw32`) is the fallback.
`LLVM_LIB=no` forces `lib.exe`, `LLVM_LIB=/path/llvm-lib` forces a program.

`config/Makeso.incl` (also used after installation to build toolboxes, for
example natively on Windows with MSYS2 gcc) chooses the program when `make`
runs: the configure choice, else `llvm-lib`, else `lib.exe` found in the
`PATH`; when none is found only a warning is printed. `make LIBEXE=...`
forces a program.

### 6. OCaml toolboxes (`compilers`, `simport`)

These toolboxes produce executables (`modelicac`, `paksazi`, `translator`,
`XML2Modelica`, `simport`) which must be Windows programs.
`ocaml-cross/build-ocaml-cross.sh` builds an OCaml 5.4.1 cross compiler
(`./configure --target=x86_64-w64-mingw32`, supported since OCaml 5.3)
with the UCRT gcc, in `/opt/mingw-ucrt/ocaml`:

* a native OCaml of the **same version** must be in the `PATH` (opam);
* flexdll (a git submodule of OCaml) is added to the source tree;
* wrappers `/opt/mingw-ucrt/bin/x86_64-w64-mingw32-{ocamlc,ocamlopt,ocamldep,ocamlmklib,ocamllex,ocamlobjinfo,flexlink}`
  put the UCRT gcc first in the `PATH` (the cross compiler calls
  `x86_64-w64-mingw32-gcc` without path); `ocamlyacc.exe` and
  `ocamlrun.exe` of the installation are Windows programs, the native
  `ocamlyacc` is used;
* `num` 1.6 is cross-compiled in `/opt/mingw-ucrt/ocaml/lib/ocaml/num`;
* a findlib toolchain `windows` (`<opam>/lib/findlib.conf.d/windows.conf`)
  allows `ocamlfind -toolchain windows` and `dune build -x windows`
  (executables in `_build/default.windows/`).

When cross compiling, configure finds the `x86_64-w64-mingw32-ocaml*`
wrappers (`AC_CHECK_TOOL`), checks the `windows` toolchain and sets
`DUNE_FLAGS=-x windows`, `DUNE_BUILD_DIR=default.windows` (empty and
`default` for a native build) in `toolboxes/compilers/Makefile.incl`;
without an OCaml cross compiler the OCaml toolboxes are not built (rather
than shipping Linux executables). The produced executables are statically
linked (no OCaml dll to ship) and only import the UCRT.
`toolboxes/compilers/Makefile.incl` is generated by the nsp configure and
should be ignored by the `compilers` repository.
`simport` (own Makefiles) will use `OCAML_BIN_DIR=/opt/mingw-ucrt/bin`,
`OCAML_NAME_PREFIX=x86_64-w64-mingw32-` and `EXE_EXT=.exe`.

### 7. Running under wine

* Create the wine prefix **without** `WINEARCH=win64`: with wine >= 9
  (wow64 mode) it gives a pure 64-bit prefix with an empty `syswow64`, in
  which 32-bit programs such as `lib.exe` fail
  (`could not load kernel32.dll, status c0000135`).
* Fonts: under wine the default pango backend (win32/DirectWrite) displays
  garbage glyphs; nsp detects wine (`wine_get_version` exported by
  `ntdll.dll`) and sets `PANGOCAIRO_BACKEND=fontconfig` unless it is
  already set (`src/gtksci/x_main.c`). On native Windows DirectWrite is
  kept.
* `wine bin/nsp-win.exe`, or in text mode
  `wine bin/nsp-nowin.exe -ns -nw -f script.sce`
  (note: `quit` in such a script does not stop `nsp-nowin`, and with an
  empty standard input it loops on the prompt).

### 8. Windows installer (Inno Setup)

`nsp.iss` (generated from `nsp.iss.in`, which has CRLF line endings) is an
Inno Setup script, compiled with Inno Setup 7 under wine:

```bash
wine "C:\Program Files\Inno Setup 7\ISCC.exe" nsp.iss   # gives ../nsp-<version>-gtk3-w64.exe
```

* `DefaultDirName={autopf}\...` and, for the 64-bit build,
  `ArchitecturesAllowed=x64compatible` and
  `ArchitecturesInstallIn64BitMode=x64compatible` (configure variable
  `NSP_ISS_ARCH`, empty for 32 bits): nsp is installed in
  `C:\Program Files` and refuses 32-bit Windows (requires Inno Setup >= 6.3;
  in Inno Setup 7 these values are the default for 64-bit installers);
* the obsolete directives `WindowShowCaption`, `BackColor`, `BackColor2`
  were removed;
* silent test install: `nsp-...-w64.exe /VERYSILENT /SUPPRESSMSGBOXES /LOG=...`.

### 9. Notes and pitfalls

* gcc >= 15 compiles C23 by default: a K&R declaration `f()` means "no
  argument" (`src/include/nsp/rpc/xdr.h` now declares
  `typedef bool_t (*xdrproc_t)(XDR *, ...)` as libtirpc/glibc), and
  incompatible pointer types are errors (gcc >= 14).
* `long` is 32 bits on Windows: SuiteSparse uses `int64_t`
  (`src/libumfpack/spqr.c`: the QR column permutation was wrong on Windows).
* `objbase.h` (included by `windows.h`/`winsock2.h`) defines `interface`,
  which conflicts with `type->interface` (`nsp/object.h`): add
  `#undef interface` after the windows includes (e.g. `codegen/bson.override`).
* `-luuid`: static mingw-w64 library containing only the COM GUID constants
  (`IID_IUnknown`, `CLSID_ShellLink`, ...), used with `-lole32 -loleaut32`;
  unrelated to the Linux `libuuid` (UUID generation).
* `/mingw64` (link to the old openSUSE tree) is still used by configure to
  find `lib.exe`; it is not used for the MSYS2 packages.
