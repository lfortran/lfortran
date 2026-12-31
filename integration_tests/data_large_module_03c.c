int data_large_module_03_get(int i);

int main(void) {
    if (data_large_module_03_get(1) != 570) return 1;
    if (data_large_module_03_get(400000) != 573) return 2;
    if (data_large_module_03_get(1) != 70) return 3;
    return 0;
}
