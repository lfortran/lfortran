! Assumed (*) length type parameters of scalar dummy arguments: positional
! t(*), keyword t(n=*) and kind+len t(k,*) forms, called with actual arguments
! whose len is constant, run-time (automatic) and deferred (allocated); an
! actual declared with keyword type parameters matches a positional dummy.
! The assumed value comes from the actual, never from the default len
! (15.5.2.5, 7.2). INTENT(INOUT) changes are visible to the caller.
module pdt_len_21_m
    implicit none

    type :: vec(n)
        integer, len :: n = 2
        real :: a(n)
    end type

    type :: kvec(k, n)
        integer, kind :: k = 4
        integer, len :: n
        real(k) :: a(n)
        integer :: tag
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    real function total(x)
        type(vec(*)), intent(in) :: x
        if (size(x%a) /= x%n) error stop "total: size /= n"
        total = sum(x%a)
    end function

    integer function get_n(x)
        type(vec(n=*)), intent(in) :: x
        get_n = x%n
    end function

    subroutine scale(x, f)
        type(vec(*)), intent(inout) :: x
        real, intent(in) :: f
        x%a = f * x%a
    end subroutine

    subroutine fill8(x)
        type(kvec(8, *)), intent(inout) :: x
        integer :: i
        if (kind(x%a) /= 8) error stop "fill8: kind"
        do i = 1, x%n
            x%a(i) = real(i, 8) / 2
        end do
        x%tag = x%n
    end subroutine

    subroutine fill4(x)
        type(kvec(n=*)), intent(inout) :: x
        if (kind(x%a) /= 4) error stop "fill4: kind"
        x%a = 1.5
        x%tag = -x%n
    end subroutine

    subroutine work(m)
        integer, intent(in) :: m
        type(vec(m)) :: y
        y%a = 2.0
        if (get_n(y) /= m) error stop "work: get_n"
        if (abs(total(y) - 2.0 * m) > 1e-6) error stop "work: total"
        call scale(y, 3.0)
        if (any(abs(y%a - 6.0) > 1e-6)) error stop "work: scale"
    end subroutine

end module

program pdt_len_21
    use pdt_len_21_m
    implicit none
    type(vec(4)) :: c4
    type(vec) :: cdef
    type(vec(:)), allocatable :: d
    type(kvec(n=5, k=8)) :: k8
    type(kvec(n=3)) :: k4

    c4%a = [1.0, 2.0, 3.0, 4.0]
    cdef%a = [10.0, 20.0]
    if (get_n(c4) /= 4) error stop "get_n(c4)"
    if (get_n(cdef) /= 2) error stop "get_n(cdef)"
    if (abs(total(c4) - 10.0) > 1e-6) error stop "total(c4)"
    if (abs(total(cdef) - 30.0) > 1e-6) error stop "total(cdef)"
    call scale(c4, 2.0)
    if (any(abs(c4%a - [2.0, 4.0, 6.0, 8.0]) > 1e-6)) error stop "scale(c4)"

    call work(rt(3))
    call work(rt(7))

    allocate(vec(rt(6)) :: d)
    d%a = 1.0
    if (get_n(d) /= 6) error stop "get_n(d)"
    call scale(d, 5.0)
    if (abs(total(d) - 30.0) > 1e-6) error stop "total(d)"

    call fill8(k8)
    if (k8%tag /= 5) error stop "k8%tag"
    if (abs(k8%a(5) - 2.5d0) > 1d-12) error stop "k8%a"
    call fill4(k4)
    if (k4%tag /= -3) error stop "k4%tag"
    if (any(abs(k4%a - 1.5) > 1e-6)) error stop "k4%a"

    print *, "ok"
end program
