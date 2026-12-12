#include "driver.h"
#include <stdio.h>

int main(void) {
    printf("1. Opening flash0...\n");
    int h1 = dev_open("flash0");

    printf("\n2. Attempting write BEFORE authentication:\n");
    int rc = dev_write(h1, 0x2000, 10);
    printf("   -> returned %d\n", rc);

    printf("\n3. Authenticating as Engineer and writing user sector 0x2000:\n");
    dev_auth(h1, ROLE_ENGINEER);
    rc = dev_write(h1, 0x2000, 42);
    printf("   -> returned %d\n", rc);

    printf("\n4. Engineer attempting write to protected bootloader sector 0x0040:\n");
    rc = dev_write(h1, 0x0040, 99);
    printf("   -> returned %d\n", rc);

    printf("\n5. Escalating to Lead and writing bootloader sector 0x0040:\n");
    dev_auth(h1, ROLE_LEAD);
    rc = dev_write(h1, 0x0040, 99);
    printf("   -> returned %d\n", rc);

    printf("\n6. Closing flash0, then attempting use-after-close write:\n");
    dev_close(h1);
    rc = dev_write(h1, 0x2000, 77);
    printf("   -> returned %d\n", rc);

    printf("\n7. Opening flash1 and forgetting to close it before exit:\n");
    int h2 = dev_open("flash1");
    dev_auth(h2, ROLE_ENGINEER);

    printf("\nmain() returning normally...\n");
    return 0;
}
