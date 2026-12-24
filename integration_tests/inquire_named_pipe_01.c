#include <stdio.h>
#if !defined(_WIN32)
#include <sys/stat.h>
#include <unistd.h>
#endif

static const char *pipe_name = "inquire_named_pipe_01.fifo";
static const char *file_name = "inquire_named_pipe_01.dat";

void remove_files(void)
{
    remove(pipe_name);
    remove(file_name);
}

/* Returns 0 on success, 1 if the system has no named pipes, 2 on error */
int make_files(void)
{
#if defined(_WIN32)
    return 1;
#else
    remove_files();
    FILE *file = fopen(file_name, "w");
    if (!file) return 2;
    fputs("secret\n", file);
    fclose(file);
    if (chmod(file_name, 0) != 0) return 2;
    if (mkfifo(pipe_name, 0600) != 0) return 2;
    /* Waiting for the other end of the pipe would never end */
    alarm(60);
    return 0;
#endif
}
