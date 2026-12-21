# Jupyter kernel for nsp

A cell is run by an `nsp -nw -nb -texmacs` process (see the protocol in
`nsp_kernel/kernel.py`): output, errors (`channel:error`) and the end of
execution (`channel:status`) are separated, variables persist between cells.

    cd jupyter
    python3 -m nsp_kernel install --nsp /path/to/bin/nsp    # --user install
    jupyter notebook   # or jupyter lab / jupyter console --kernel=nsp ; choose "Nsp"

Figures: after each cell the open figures are exported with `xs2png` and the new
or modified ones are shown under the cell. By default nsp is started without
`DISPLAY` so that no graphic window is opened; set `NSP_KERNEL_WINDOWS=1` to keep
the windows.

Needs `jupyter` and `ipykernel`. Not done yet: completion, help.
