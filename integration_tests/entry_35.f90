subroutine sub_a(n)
    implicit none
    integer, intent(inout) :: n
    character*(*) fname
    n = n + 1
    return
    entry sub_b(fname, n)
    n = len_trim(fname)
end subroutine sub_a

subroutine sub_c(k)
    use iso_fortran_env, only: int32
    implicit none
    integer(int32), intent(inout) :: k
    k = k + 10
end subroutine sub_c

program entry_35
    implicit none
    integer :: n
    n = 5
    call sub_a(n)
    if (n /= 6) error stop
    call sub_b("hello  ", n)
    if (n /= 5) error stop
    call sub_c(n)
    if (n /= 15) error stop
    print *, n
end program entry_35
