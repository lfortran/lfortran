int data_large_module_02_get(int i);

int main(void) {
    if (data_large_module_02_get(1) != 356) return 1;
    if (data_large_module_02_get(400000) != 457) return 2;
    return 0;
}
