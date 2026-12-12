#include "driver.h"
#include <stdio.h>

static int next_handle = 1;

int dev_open(const char *device_name) {
    int h = next_handle++;
    printf("  [C driver] opened '%s' -> handle %d\n", device_name, h);
    return h;
}

int dev_auth(int handle, int role_token) {
    printf("  [C driver] handle %d authenticated with token %d\n", handle, role_token);
    return 0;
}

int dev_write(int handle, unsigned int sector, int value) {
    printf("  [C driver] FLASH WRITE handle=%d sector=0x%04x val=%d\n", handle, sector, value);
    return 0;
}

void dev_close(int handle) {
    printf("  [C driver] closed handle %d\n", handle);
}
