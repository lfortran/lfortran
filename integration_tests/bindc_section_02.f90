! Non-contiguous array sections passed to explicit-shape bind(c) dummies
! (1-D x(3), 2-D x(2,2), intent(inout) copy-out, and assumed-shape forwarding) (#17317).
module bindc_section_02_m
    use, intrinsic :: iso_c_binding, only: c_int, c_double
    implicit none
    interface
        integer(c_int) function sum3(x) bind(c, name="bindc_section_02_sum3")
            import :: c_int
            integer(c_int), intent(in) :: x(3)
        end function
        integer(c_int) function check2x2(x) bind(c, name="bindc_section_02_check2x2")
            import :: c_int, c_double
            real(c_double), intent(in) :: x(2, 2)
        end function
        subroutine inc3(x) bind(c, name="bindc_section_02_inc3")
            import :: c_int
            integer(c_int), intent(inout) :: x(3)
        end subroutine
    end interface
contains
    subroutine via_assumed_shape(y)
        integer(c_int), intent(inout) :: y(:)
        if (sum3(y) /= 108 * 10000 + 109 * 100 + 110) error stop 5
        call inc3(y)
    end subroutine
end module

program bindc_section_02
    use bindc_section_02_m
    implicit none
    integer(c_int) :: a(6)
    real(c_double) :: m(3, 3)
    integer :: i

    a = [8, 0, 9, 0, 10, 0]
    m = reshape([(real(i, c_double), i = 1, 9)], [3, 3])

    if (sum3(a(1:5:2)) /= 80910) error stop 1
    if (sum3(a(5:1:-2)) /= 100908) error stop 2
    if (check2x2(m(1:2, 2:3)) /= 0) error stop 3

    call inc3(a(1:5:2))
    if (any(a /= [108, 0, 109, 0, 110, 0])) error stop 4

    call via_assumed_shape(a(1:5:2))
    if (any(a /= [208, 0, 209, 0, 210, 0])) error stop 6

    print *, "ok"
end program
