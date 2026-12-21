import sys
from . import install

if __name__ == '__main__':
    if len(sys.argv) > 1 and sys.argv[1] == 'install':
        install.main(sys.argv[2:])
    else:
        from ipykernel.kernelapp import IPKernelApp
        from .kernel import NspKernel
        IPKernelApp.launch_instance(kernel_class=NspKernel)
