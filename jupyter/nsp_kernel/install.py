"""python3 -m nsp_kernel install [--user|--prefix P] [--nsp /path/to/nsp]"""
import argparse, json, os, shutil, sys, tempfile
from jupyter_client.kernelspec import KernelSpecManager

def main(argv):
    ap = argparse.ArgumentParser(prog='nsp_kernel install')
    ap.add_argument('--user', action='store_true', default=True)
    ap.add_argument('--prefix', default=None)
    ap.add_argument('--nsp', default=None, help='path of the nsp executable')
    a = ap.parse_args(argv)
    spec = {
        'argv': [sys.executable, '-Xfrozen_modules=off', '-m', 'nsp_kernel',
                 '-f', '{connection_file}'],
        'display_name': 'Nsp',
        'language': 'nsp',
        'env': {},
    }
    # the package directory must be importable by the kernel
    here = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    # nsp: given, else the one of the source tree containing this directory,
    # else the one found in the PATH
    nsp = a.nsp or os.path.join(os.path.dirname(here), 'bin', 'nsp')
    if not a.nsp and not os.path.isfile(nsp):
        nsp = shutil.which('nsp')
    if not nsp or not os.access(nsp, os.X_OK):
        sys.exit('nsp_kernel install: nsp executable not found (%s): '
                 'use --nsp /path/to/bin/nsp' % nsp)
    spec['env']['NSP_BIN'] = os.path.abspath(nsp)
    spec['env']['PYTHONPATH'] = here
    # no debugger warning about frozen modules (there is no debugger for nsp)
    spec['env']['PYDEVD_DISABLE_FILE_VALIDATION'] = '1'
    d = tempfile.mkdtemp()
    with open(os.path.join(d, 'kernel.json'), 'w') as f:
        json.dump(spec, f, indent=1)
    dest = KernelSpecManager().install_kernel_spec(
        d, 'nsp', user=a.prefix is None, prefix=a.prefix)
    shutil.rmtree(d)
    print('nsp kernel installed in', dest)
