module legacy_array_sections_class_02_mod
    implicit none
    type :: body
        integer :: mass = 0
    end type
    type, extends(body) :: planet
        integer :: moons = 0
    end type
contains
    ! The first four elements as the digits of a number
    integer function digits_rest(x) result(r)
        class(body), intent(in) :: x(2, *)
        r = 1000*x(1, 1)%mass + 100*x(2, 1)%mass + 10*x(1, 2)%mass + x(2, 2)%mass
    end function

    integer function digits_square(x) result(r)
        class(body), intent(in) :: x(2, 2)
        r = 1000*x(1, 1)%mass + 100*x(2, 1)%mass + 10*x(1, 2)%mass + x(2, 2)%mass
    end function
end module

program legacy_array_sections_class_02
    use legacy_array_sections_class_02_mod
    implicit none
    type(planet) :: p(8)
    type(body) :: w(8)
    integer :: i, k
    do i = 1, 8
        p(i)%mass = i
        p(i)%moons = 9 - i
        w(i)%mass = i
    end do
    k = 3
    if (digits_rest(p(1:8)) /= 1234) error stop 1
    if (digits_rest(w(2:7)) /= 2345) error stop 2
    if (digits_rest(p(k:)) /= 3456) error stop 3
    if (digits_rest(p(1:8:2)) /= 1357) error stop 4
    if (digits_square(p(5:8)) /= 5678) error stop 5
    if (digits_square(w(k:k + 3)) /= 3456) error stop 6
    print *, "ok"
end program
