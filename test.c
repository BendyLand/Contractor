#include <HsFFI.h>
#include <stdio.h>

extern int run_type_check(const char*, const char*, const char*);

int main(int argc, char** argv)
{
	hs_init(&argc, &argv);
	int rc = run_type_check("commitChanges", "Role", "Engineer");
	int rc2 = run_type_check("pushToProd", "Role", "Lead");
	printf("Haskell FFI returned: %d\n", rc);
	printf("Haskell FFI returned: %d\n", rc2);
	hs_exit();
	return 0;
}

