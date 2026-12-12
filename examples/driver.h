#ifndef DRIVER_H
#define DRIVER_H

#define ROLE_JUNIOR   0
#define ROLE_ENGINEER 1
#define ROLE_LEAD     2

int  dev_open(const char *device_name);
int  dev_auth(int handle, int role_token);
int  dev_write(int handle, unsigned int sector, int value);
void dev_close(int handle);

#endif
