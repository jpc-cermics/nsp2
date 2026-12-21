"""nsp-kernel install [--user | --sys-prefix | --prefix P] [--nsp /path/to/nsp]

Writes the kernelspec 'nsp'. With pip the package already ships a kernelspec
in <prefix>/share/jupyter/kernels/nsp: this command is needed to record the
path of nsp (NSP_BIN) or to install for the current user.
"""
import argparse, json, os, shutil, sys, tempfile
from jupyter_client.kernelspec import KernelSpecManager


def main(argv):
    ap = argparse.ArgumentParser(prog='nsp-kernel install')
    g = ap.add_mutually_exclusive_group()
    g.add_argument('--user', action='store_true',
                   help='install for the current user (default)')
    g.add_argument('--sys-prefix', action='store_true',
                   help='install in the current python environment (venv, conda)')
    g.add_argument('--prefix', default=None, help='install in PREFIX/share/jupyter')
    ap.add_argument('--nsp', default=None, help='path of the nsp executable')
    a = ap.parse_args(argv)
    spec = {
        'argv': [sys.executable, '-Xfrozen_modules=off', '-m', 'nsp_kernel',
                 '-f', '{connection_file}'],
        'display_name': 'Nsp',
        'language': 'nsp',
        'env': {},
    }
    here = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    in_tree = os.path.exists(os.path.join(here, 'pyproject.toml'))
    # nsp: given, else the one of the source tree containing this directory,
    # else the one found in the PATH
    nsp = a.nsp
    if not nsp and in_tree:
        nsp = os.path.join(os.path.dirname(here), 'bin', 'nsp')
        if not os.path.isfile(nsp):
            nsp = None
    nsp = nsp or shutil.which('nsp')
    if not nsp or not os.access(nsp, os.X_OK):
        sys.exit('nsp-kernel install: nsp executable not found (%s): '
                 'use --nsp /path/to/bin/nsp' % nsp)
    spec['env']['NSP_BIN'] = os.path.abspath(nsp)
    if in_tree:
        # run from a source tree (not installed with pip): the package
        # directory must be importable by the kernel
        spec['env']['PYTHONPATH'] = here
    # no debugger warning (there is no debugger for nsp)
    spec['env']['PYDEVD_DISABLE_FILE_VALIDATION'] = '1'
    d = tempfile.mkdtemp()
    with open(os.path.join(d, 'kernel.json'), 'w') as f:
        json.dump(spec, f, indent=1)
    kw = {}
    if a.sys_prefix:
        kw['prefix'] = sys.prefix
    elif a.prefix:
        kw['prefix'] = a.prefix
    else:
        kw['user'] = True
    dest = KernelSpecManager().install_kernel_spec(d, 'nsp', **kw)
    shutil.rmtree(d)
    print('nsp kernel installed in', dest)
