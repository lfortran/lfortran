module legacy_array_sections_class_01_mod
    implicit none
    type :: body
        integer :: mass = 0
    end type
    type, extends(body) :: planet
        integer :: moons = 0
    end type
contains
    ! The first four elements as the digits of a number
    integer function digits_star(x) result(r)
        class(*), intent(in) :: x(2, *)
        r = -1
        select type (x)
        type is (integer)
            r = 1000*x(1, 1) + 100*x(2, 1) + 10*x(1, 2) + x(2, 2)
        type is (planet)
            r = 1000*x(1, 1)%moons + 100*x(2, 1)%moons + 10*x(1, 2)%moons + x(2, 2)%moons
        end select
    end function

    integer function digits_star_4(x) result(r)
        class(*), intent(in) :: x(4)
        r = -1
        select type (x)
        type is (integer)
            r = 1000*x(1) + 100*x(2) + 10*x(3) + x(4)
        type is (planet)
            r = 1000*x(1)%moons + 100*x(2)%moons + 10*x(3)%moons + x(4)%moons
        end select
    end function

    integer function digits_body(x) result(r)
        class(body), intent(in) :: x(*)
        r = 1000*x(1)%mass + 100*x(2)%mass + 10*x(3)%mass + x(4)%mass
    end function

    subroutine double_body(x)
        class(body), intent(inout) :: x(4)
        integer :: i
        do i = 1, 4
            x(i)%mass = 2*x(i)%mass
        end do
    end subroutine

    integer function through_star(y) result(r)
        class(*), intent(in) :: y(:)
        r = digits_star_4(y(3:6))
    end function

    integer function through_body(y) result(r)
        class(body), intent(in) :: y(:)
        r = digits_body(y(3:6))
    end function
end module

program legacy_array_sections_class_01
    use legacy_array_sections_class_01_mod
    implicit none
    integer :: a(8) = [1, 2, 3, 4, 5, 6, 7, 8], b(4, 2), i, k
    type(planet) :: p(8)
    type(body) :: w(8)
    b = reshape(a, [4, 2])
    do i = 1, 8
        p(i)%mass = i
        p(i)%moons = 9 - i
        w(i)%mass = i
    end do
    k = 3

    if (digits_star(a(1:8)) /= 1234) error stop 1
    if (digits_star(a(k:)) /= 3456) error stop 2
    if (digits_star(p(2:5)) /= 7654) error stop 3
    if (digits_star_4(a(3:6)) /= 3456) error stop 4
    if (digits_star_4(b(:, 2)) /= 5678) error stop 5
    if (digits_star_4(b(1:4, 1:1)) /= 1234) error stop 6
    if (digits_star_4(p(k:k + 3)) /= 6543) error stop 7
    if (digits_body(p(1:8)) /= 1234) error stop 8
    if (digits_body(w(2:7)) /= 2345) error stop 9
    if (through_star(a) /= 3456) error stop 10
    if (through_body(p) /= 3456) error stop 11

    call double_body(w(5:8))
    if (any(w%mass /= [1, 2, 3, 4, 10, 12, 14, 16])) error stop 12
    call double_body(p(2:5))
    if (any(p%mass /= [1, 4, 6, 8, 10, 6, 7, 8])) error stop 13
    if (any(p%moons /= [8, 7, 6, 5, 4, 3, 2, 1])) error stop 14
    print *, "ok"
end program
