#include <stdio.h>

void redirect_stdout_to_file(const char* path)
{
    if (freopen(path, "w", stdout) == NULL) {
        perror("freopen");
    }
}
