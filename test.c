#include <stdio.h>
#include <HsFFI.h>

extern int run_type_check(const char*, const char*, const char*);

int main(int argc, char** argv)
{
    hs_init(&argc, &argv);
    int rc = run_type_check("runPolicy", "PolicyRequest", "Production-Deploy-Lead:v3ry_s3cr3t_token");


    printf("Haskell FFI returned: %d\n", rc);
    hs_exit();

	return 0;
}

