#ifndef __RESOURCE_nsp_gtksci_H__
#define __RESOURCE_nsp_gtksci_H__

#include <gio/gio.h>

extern GResource *nsp_gtksci_get_resource (void);

extern void nsp_gtksci_register_resource (void);
extern void nsp_gtksci_unregister_resource (void);

#endif
