! A dummy argument of an ENTRY statement hides an entity of the host with the
! same name in the whole procedure, also in the array bounds before it.
! Not a gfortran test: it takes the variable of the host.
module host_assoc_32_m
    integer :: n = 2, m = 2
contains
    subroutine first(a, n)
        real, intent(in) :: a(n, n), b(m, m)
        integer, intent(in) :: n, m
        if (size(a) /= 9) error stop 1
        return
    entry second(b, m)
        if (size(b) /= 9) error stop 2
    end subroutine
end module

program host_assoc_32
    use host_assoc_32_m, only: first, second
    implicit none
    real :: w(3, 3)
    w = 1.0
    call first(w, 3)
    call second(w, 3)
    print *, "ok"
end program
