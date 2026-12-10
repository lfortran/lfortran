int bindc_section_02_sum3(const int *p)
{
    return p[0] * 10000 + p[1] * 100 + p[2];
}

int bindc_section_02_check2x2(const double *p)
{
    if (p[0] != 4.0 || p[1] != 5.0 || p[2] != 7.0 || p[3] != 8.0) {
        return 1;
    }
    return 0;
}

void bindc_section_02_inc3(int *p)
{
    p[0] += 100;
    p[1] += 100;
    p[2] += 100;
}
