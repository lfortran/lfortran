/* Keeps the addresses of a send and a receive buffer, as MPI persistent
   requests do; every transfer copies the current data. */
static const int *send_buffer;
static int *receive_buffer;
static int count;

void async04_send_init_(const int *buffer, const int *n) {
    send_buffer = buffer;
    count = *n;
}

void async04_receive_init_(int *buffer, const int *n) {
    receive_buffer = buffer;
    count = *n;
}

void async04_transfer_(void) {
    for (int i = 0; i < count; i++) receive_buffer[i] = send_buffer[i];
}
