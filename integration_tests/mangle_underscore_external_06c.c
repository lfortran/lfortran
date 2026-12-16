void mue06_imp_(int *x) { *x += 1; }
int mue06_imp_fn_(int *x) { return *x + 2; }
void mue06_exp_(int *x) { *x += 10; }
void mue06_bindc(int *x) { *x += 100; }
void mue06_custom(int *x) { *x += 1000; }

void mue06_def_c(int *x);
void mue06_def_f_(int *x);

int mue06_call_back(void)
{
    int a = 0;
    int b = 0;
    mue06_def_c(&a);
    mue06_def_f_(&b);
    return a + b;
}
