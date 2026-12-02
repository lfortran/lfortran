program modules_97
    ! The procedures of a used module, compiled on their own, call
    ! storage_size of a character whose length is known only at run time
    ! (#19638).
    use modules_97_m1, only: bits, inner_bits
    implicit none
    if (bits("abc") /= 24) error stop
    if (inner_bits("abc") /= 48) error stop
    print *, bits("abc"), inner_bits("abc")
end program
