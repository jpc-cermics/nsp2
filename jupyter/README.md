# Jupyter kernel for nsp

A cell is run by an `nsp -nw -nb -texmacs` process (see the protocol in
`nsp_kernel/kernel.py`): output, errors (`channel:error`) and the end of
execution (`channel:status`) are separated, variables persist between cells.

    cd jupyter
    python3 -m nsp_kernel install --nsp /path/to/bin/nsp    # --user install
    jupyter notebook   # or jupyter lab / jupyter console --kernel=nsp ; choose "Nsp"

Needs `jupyter` and `ipykernel`. Not done yet: figures (png), completion, help.
