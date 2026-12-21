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
    nsp = a.nsp or shutil.which('nsp')
    if nsp:
        spec['env']['NSP_BIN'] = os.path.abspath(nsp)
    # the package directory must be importable by the kernel
    here = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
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
