// `add_five_` is the binding label of the BIND(C) interface `add_five_` and the
// external name of the Fortran external procedure `add_five`.
void add_five_(int *n) {
    *n += 5;
}
