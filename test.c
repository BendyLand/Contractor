#include <HsFFI.h>
#include <stdio.h>
#include <stdlib.h>

extern int run_type_check(const char*, const char*, const char*, const char*);
int commitChangesHandler();
int pushToProdHandler();

int main(int argc, char** argv)
{
	hs_init(&argc, &argv);
	// int rc = run_type_check("commitChanges", "Role", "Engineer", "[]");
	int rc2 = run_type_check("pushToProd", "Role", "Lead", "[]");
	int rc3 = run_type_check("add", "Role", "Lead", "[1, 2]");
	// printf("Haskell FFI returned: %d\n", rc);
	printf("(Back in C) Haskell FFI returned: %d\n", rc2);
	hs_exit();
	return 0;
}

int commitChanges()
{
	system("git add . && git commit -m 'Git status updated via C FFI!'");
	return 0;
}

int pushToProd()
{
	system("curl -s \"https://www.github.com/BendyLand\"");
	printf("Pushed to prod!\n");
	return 0;
}

int add(int a, int b)
{
	printf("Result will be: %d\n", a + b);
	return a + b;
}
