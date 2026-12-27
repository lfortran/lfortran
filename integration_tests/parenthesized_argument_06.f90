! `(x)` as an actual argument is copied with the rank and the type that `x` has
! in the call: the selector of a SELECT RANK construct, the C characters of a
! bind(c) procedure and an argument of an assumed-rank dummy argument.
module parenthesized_argument_06_mod
    use iso_c_binding, only: c_char
    implicit none
    type :: t
        integer :: n = 7
    end type
    integer :: g(4) = [1, 2, 3, 4]
    integer :: m(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    type(t) :: gt = t(8)
contains
    subroutine define_all()
        g = -1
        m = -1
        gt%n = -1
    end subroutine

    subroutine reset()
        g = [1, 2, 3, 4]
        m = reshape([1, 2, 3, 4], [2, 2])
        gt%n = 8
    end subroutine

    integer function sum_1(a)
        integer, intent(in) :: a(:)
        call define_all()
        sum_1 = sum(a)
        call reset()
    end function

    integer function sum_columns(a)
        integer, intent(in) :: a(2, *)
        call define_all()
        sum_columns = a(1, 1) + 10 * a(2, 1) + 100 * a(1, 2) + 1000 * a(2, 2)
        call reset()
    end function

    integer function sum_4(a)
        integer, intent(in) :: a(*)
        call define_all()
        sum_4 = a(1) + 10 * a(2) + 100 * a(3) + 1000 * a(4)
        call reset()
    end function

    integer function sum_class(a)
        class(*), intent(in) :: a(:)
        call define_all()
        sum_class = 0
        select type (a)
        type is (integer)
            sum_class = sum(a)
        class is (t)
            sum_class = sum(a%n)
        end select
        call reset()
    end function

    integer function first_element(a)
        integer, intent(in) :: a
        call define_all()
        first_element = a
        call reset()
    end function

    integer function sum_t(a)
        type(t), intent(in) :: a(:)
        call define_all()
        sum_t = sum(a%n)
        call reset()
    end function

    integer function value_t(a)
        type(t), intent(in) :: a
        call define_all()
        value_t = a%n
        call reset()
    end function

    logical function is_string(s, expected)
        character(*), intent(in) :: s, expected
        call define_all()
        is_string = s == expected .and. len(s) == len(expected)
        call reset()
    end function

    logical function are_strings(s, expected)
        character(*), intent(in) :: s(:), expected
        call define_all()
        are_strings = all(s == expected)
        call reset()
    end function

    integer function select_integer(a) result(r)
        integer, intent(in) :: a(..)
        r = 0
        select rank (a)
        rank (0)
            r = first_element((a))
        rank (1)
            r = sum_1((a)) + 100 * sum_1((a(2:3)))
        rank (2)
            r = sum_1((a(:, 1))) + 1000 * first_element((a(2, 2)))
        end select
    end function

    ! The dummy arguments have another rank than the selector
    integer function select_other_rank(a) result(r)
        integer, intent(in) :: a(..)
        r = 0
        select rank (a)
        rank (1)
            r = sum_columns((a))
        rank (2)
            r = sum_4((a))
        end select
    end function

    integer function select_unlimited(a) result(r)
        class(*), intent(in) :: a(..)
        r = 0
        select rank (a)
        rank (1)
            r = sum_class((a))
        end select
    end function

    integer function select_class(a) result(r)
        class(t), intent(in) :: a(..)
        r = 0
        select rank (a)
        rank (1)
            r = sum_class((a))
        end select
    end function

    integer function select_type_t(a) result(r)
        type(t), intent(in) :: a(..)
        r = 0
        select rank (a)
        rank (0)
            r = value_t((a))
        rank (1)
            r = sum_t((a))
        end select
    end function

    logical function select_string(a) result(r)
        character(*), intent(in) :: a(..)
        r = .false.
        select rank (a)
        rank (0)
            r = is_string((a), "abc")
        rank (1)
            r = are_strings((a), "xy") .and. are_strings(a(:), "xy")
        end select
    end function

    integer function assumed_rank_t(a) result(r)
        type(t), intent(in) :: a(..)
        call define_all()
        r = 0
        select rank (a)
        rank (0)
            r = a%n
        end select
        call reset()
    end function

    subroutine c_characters(s, c, v) bind(c)
        character(kind=c_char), intent(in) :: s(4)
        character(kind=c_char), intent(in) :: c
        character(kind=c_char), value :: v
        call assumed_shape((s))
        call explicit_shape((s))
        if (.not. is_string((c), "z")) error stop 1
        if (.not. is_string((s(2)), "b")) error stop 2
        if (.not. is_string((v), "v")) error stop 15
        call c_character((v))
    end subroutine

    subroutine c_character(c) bind(c)
        character(kind=c_char), intent(in) :: c
        if (c /= "v") error stop 16
    end subroutine

    subroutine assumed_shape(s)
        character(*), intent(in) :: s(:)
        if (size(s) /= 4 .or. len(s) /= 1) error stop 3
        if (s(1) // s(2) // s(3) // s(4) /= "abcd") error stop 4
    end subroutine

    subroutine explicit_shape(s)
        character(1), intent(in) :: s(4)
        if (s(1) // s(2) // s(3) // s(4) /= "abcd") error stop 5
    end subroutine
end module

program parenthesized_argument_06
    use parenthesized_argument_06_mod
    implicit none
    type(t) :: x(2)
    type(t), allocatable :: y
    character(2) :: strings(3) = "xy"
    character(3) :: string = "abc"
    character(kind=c_char) :: c(4) = ["a", "b", "c", "d"]
    integer :: i

    if (select_integer(g) /= 10 + 100 * 5) error stop 6
    if (select_integer(g(3)) /= 3) error stop 7
    if (select_integer(m) /= 3 + 1000 * 4) error stop 8
    if (select_other_rank(g) /= 4321) error stop 17
    if (select_other_rank(m) /= 4321) error stop 18
    if (select_unlimited(g) /= 10) error stop 19
    if (select_class(x) /= 14) error stop 20
    if (select_type_t(x) /= 14) error stop 9
    if (select_type_t(gt) /= 8) error stop 10
    if (.not. select_string(strings)) error stop 11
    if (.not. select_string(string)) error stop 12

    allocate(y)
    y%n = 9
    do i = 1, 3
        if (assumed_rank_t((gt)) /= 8) error stop 13
        if (assumed_rank_t((y)) /= 9) error stop 14
    end do

    call c_characters(c, "z", "v")
    print *, "ok"
end program
