! Calling pure bind(c) module procedures from a separately compiled module
! inside an offloaded `do concurrent` loop.
program gpu_separate_compilation_03
    use iso_c_binding, only: c_int
    use gpu_separate_compilation_03_mod, only: kb, kb_named, kb_sub, call_kb
    implicit none
    integer(c_int) :: a(4), b(4), c(4), d(4)
    integer :: i

    do concurrent (i = 1:4)
        a(i) = kb()
        b(i) = kb_named(int(i, c_int))
        call kb_sub(int(i, c_int), c(i))
        d(i) = call_kb(int(i, c_int))
    end do

    do i = 1, 4
        if (a(i) /= 1) error stop 1
        if (b(i) /= 2 * i + 1) error stop 2
        if (c(i) /= i + 10) error stop 3
        if (d(i) /= 2 * i + 2) error stop 4
    end do

    ! Also call from host code to verify separate-compilation linking.
    if (kb() /= 1) error stop 5
    if (kb_named(5_c_int) /= 11) error stop 6
    print *, "ok"
end program
