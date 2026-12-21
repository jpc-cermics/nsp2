# Jupyter kernel for nsp

A cell is run by an `nsp -nw -nb -texmacs` process (see the protocol in
`nsp_kernel/kernel.py`): output, errors (`channel:error`) and the end of
execution (`channel:status`) are separated, variables persist between cells.
Each cell is written in a temporary file and run with `exec(file,display=%t)`,
so that exactly one status is produced per cell.

## Requirements

* `python3` (>= 3.8) on Linux, with `ipykernel` and `jupyter_client` (installed
  by `pip`), and a front end: `jupyter notebook`, `jupyter lab` or
  `jupyter console`.
* nsp, **recent enough**: this kernel needs the `-texmacs` mode with the
  `error` and `status` channels (nsp2 master after December 2026). With an older
  nsp the first cell says so ("this nsp does not support the kernel protocol").
* For the figures without graphic window: GTK4 and `gtk4-broadwayd` (see below).

## Install

With pip (for example for colleagues, in a virtual environment or on a server):

    pip install ./jupyter            # from the nsp2 sources (later: pip install nsp-kernel)
    nsp-kernel install --nsp /path/to/nsp   # optional, see below

The package ships the kernelspec `nsp` (in `<prefix>/share/jupyter/kernels`), so
that jupyter sees the kernel "Nsp" as soon as the package is installed in the
python environment of jupyter. nsp itself is not part of the package: it is
found with, in this order, the environment variable `NSP_BIN`, the `nsp` of the
`PATH` (a symbolic link is fine). `nsp-kernel install` writes a kernelspec which
records the path of nsp (`--nsp`, else the `PATH`), for the current user
(`--user`, the default), the current python environment (`--sys-prefix`) or
`--prefix PREFIX`; a user kernelspec has priority over the one of the package.

From the source tree, without pip:

    cd jupyter
    python3 -m nsp_kernel install

nsp is then the `bin/nsp` of the source tree containing this directory (else the
`nsp` of the PATH); use `--nsp /full/path/to/bin/nsp` to choose another one. The
kernelspec records the path of this directory (`PYTHONPATH`) and of nsp. The
command must be run again if the kernelspec has changed (for example after an
update of this directory) or if nsp is moved. Restart the running kernels after
an update.

Check with `jupyter kernelspec list`; remove with
`jupyter kernelspec uninstall nsp`.

## Use

    jupyter notebook                  # then New > Nsp
    jupyter lab                       # if installed
    jupyter console --kernel=nsp      # text only: figures are not displayed

A first cell to try:

    x=0:0.1:6; plot2d(x,sin(x))

Execute a notebook from the command line (also a way to test the kernel):

    jupyter nbconvert --to notebook --execute --allow-errors test.ipynb

## Behaviour

* Errors are reported as Jupyter errors (red in a notebook) and the nsp
  session goes on. A syntax error in a cell is an error of the whole cell.
* Interrupt (the stop button, or `jupyter console` Ctrl-C) stops a running
  cell, for example `while %t, end`, and the session stays usable.
* Figures: after each cell the open figures are exported with `xs2png` and the
  new or modified ones are shown under the cell. nsp needs a GTK display to
  build its figures. To avoid graphic windows on the desktop the kernel starts
  a private Broadway display (a GTK display which shows nothing locally) and
  runs `scilex` on it, with `DISPLAY` and `WAYLAND_DISPLAY` removed (`scilex` is
  run directly: the script `bin/nsp` would set `DISPLAY=unix:0.0` again). The
  daemon depends on the gtk used by nsp, found with `ldd bin/scilex`:
  `gtk4-broadwayd` (Ubuntu package `libgtk-4-bin`, usually installed with GTK4
  since it is recommended by `libgtk-4-1`) for GTK4, `broadwayd` (`libgtk-3-bin`)
  for GTK3 (not tested with a real GTK3 build of nsp). If the daemon is missing
  or the gtk version is unknown, the graphic windows open normally and a note
  is shown in the first cell. Without a user session (container, server: no
  `XDG_RUNTIME_DIR`) the sockets of the display are put in a private temporary
  directory `/tmp/nspkernel-run*`, removed when the kernel stops normally. Set `NSP_KERNEL_WINDOWS=1` in the environment of
  the kernel to always keep the windows (the figures are also shown in the cell).
* `plot2d()` without argument runs a demo.
* The ANSI colors of nsp output are removed.

## Not done

Completion (Tab) and help (Shift-Tab): nsp itself has no completion.
Syntax highlighting uses the `octave` mode of CodeMirror.
