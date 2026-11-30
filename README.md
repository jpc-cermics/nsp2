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
  


## Building on Debian/Ubuntu

Packages needed to compile nsp2 with all optional features
(checked on Ubuntu 26.04):

```bash
sudo apt install \
  build-essential gfortran autoconf automake libtool pkgconf \
  libblas-dev liblapack-dev \
  zlib1g-dev libncurses-dev libreadline-dev \
  libgtk-3-dev libepoxy-dev libgl-dev libglu1-mesa-dev \
  libgtksourceview-4-dev libvte-2.91-dev \
  gobject-introspection \
  coinor-libclp-dev libglpk-dev libgmp-dev \
  libsuitesparse-dev libqhull-dev libfftw3-dev \
  libsndfile1-dev libasound2-dev portaudio19-dev \
  libgvc-dev libmongoc-dev libbson-dev libgirepository-1.0-dev
```

| Feature | Package(s) |
|---|---|
| Compilers and build tools | `build-essential`, `gfortran`, `autoconf`, `automake`, `libtool`, `pkgconf` |
| Linear algebra | `libblas-dev`, `liblapack-dev` |
| Base | `zlib1g-dev`, `libncurses-dev`, `libreadline-dev` |
| GTK3 and OpenGL graphics | `libgtk-3-dev`, `libepoxy-dev`, `libgl-dev`, `libglu1-mesa-dev` |
| Editor | `libgtksourceview-4-dev` |
| Terminal | `libvte-2.91-dev` |
| GObject introspection (`--with-gi`) | `gobject-introspection` |
| Optimization | `coinor-libclp-dev`, `libglpk-dev` |
| GMP | `libgmp-dev` |
| Sparse matrices (UMFPACK, CHOLMOD, SPQR) | `libsuitesparse-dev` |
| Convex hull | `libqhull-dev` |
| FFT | `libfftw3-dev` |
| Sound | `libsndfile1-dev`, `libasound2-dev`, `portaudio19-dev` |
| Graphviz | `libgvc-dev` |
| MongoDB | `libmongoc-dev`, `libbson-dev` |
| HTML help browser | `libwebkit2gtk-4.1-dev`.



