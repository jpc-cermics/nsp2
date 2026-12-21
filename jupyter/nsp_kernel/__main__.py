"""python3 -m nsp_kernel [-f connection_file]   run the kernel (used by jupyter)
   nsp-kernel install [options]                 install the kernelspec
"""
import sys


def cli():
    if len(sys.argv) > 1 and sys.argv[1] == 'install':
        from . import install
        install.main(sys.argv[2:])
    else:
        from ipykernel.kernelapp import IPKernelApp
        from .kernel import NspKernel
        IPKernelApp.launch_instance(kernel_class=NspKernel)


if __name__ == '__main__':
    cli()
