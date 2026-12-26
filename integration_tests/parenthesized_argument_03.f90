! Character variables and derived types with allocatable components in
! parentheses as actual arguments. GFortran 16 does not copy the characters
! and copies only the outer level of the derived type.
module parenthesized_argument_03_mod
    use iso_c_binding, only: c_char
    implicit none
    type :: list_t
        integer :: n = 0
        integer, allocatable :: items(:)
        character(:), allocatable :: name
    end type
    character(5) :: s = "abcde"
    character(3) :: words(2) = ["one", "two"]
    character(:), allocatable :: text
    type(list_t) :: list, lists(2)
    class(list_t), allocatable :: poly
contains
    subroutine set(k)
        integer, intent(in) :: k
        integer :: i
        s = repeat(achar(96 + k), 5)
        words = s(:3)
        text = repeat(s, k)
        call set_list(list, k)
        do i = 1, 2
            call set_list(lists(i), k)
        end do
        if (allocated(poly)) then
            deallocate(poly)
        end if
        allocate(poly)
        poly%n = k
        allocate(poly%items(k))
        poly%items = k
        poly%name = text
    end subroutine

    subroutine set_list(x, k)
        type(list_t), intent(inout) :: x
        integer, intent(in) :: k
        x%n = k
        if (allocated(x%items)) deallocate(x%items)
        allocate(x%items(k))
        x%items = k
        x%name = text
    end subroutine

    subroutine check_text(x, expected)
        character(*), intent(in) :: x, expected
        call set(3)
        if (len(x) /= len(expected)) error stop 1
        if (x /= expected) error stop 2
        call set(1)
    end subroutine

    subroutine check_texts(x)
        character(*), intent(in) :: x(:)
        call set(3)
        if (any(x /= "aaa")) error stop 3
        call set(1)
    end subroutine

    subroutine check_list(x)
        type(list_t) :: x
        call set(3)
        if (x%n /= 1 .or. size(x%items) /= 1) error stop 4
        if (x%items(1) /= 1 .or. x%name /= "aaaaa") error stop 5
        call set(1)
    end subroutine

    subroutine check_lists(x)
        type(list_t), intent(in) :: x(:)
        call set(3)
        if (any(x%n /= 1) .or. size(x(2)%items) /= 1) error stop 6
        if (x(2)%items(1) /= 1 .or. x(2)%name /= "aaaaa") error stop 7
        call set(1)
    end subroutine

    subroutine check_poly(x)
        class(list_t), intent(in) :: x
        call set(3)
        if (x%n /= 1 .or. size(x%items) /= 1) error stop 8
        if (x%items(1) /= 1 .or. x%name /= "aaaaa") error stop 9
        call set(1)
    end subroutine

    subroutine check_c(x, y) bind(c)
        character(c_char), intent(in) :: x(*), y
        call set(3)
        if (any(x(1:5) /= "a")) error stop 12
        if (y /= "a") error stop 13
        call set(1)
    end subroutine

    function items(x) result(y)
        type(list_t), intent(in) :: x
        integer :: y(x%n)
        call set(3)
        y = x%items
        call set(1)
    end function

    ! `transfer(y, y)` is a value, too
    subroutine check_transfer(x, y)
        character(*), intent(in) :: x
        character(*), intent(inout) :: y
        y = repeat("z", len(y))
        if (x /= repeat("a", len(x))) error stop 15
    end subroutine

    integer function length(x)
        character(*), intent(in) :: x
        call set(3)
        length = len(x)
        if (x /= repeat("a", len(x))) error stop 10
        call set(1)
    end function
end module

program parenthesized_argument_03
    use parenthesized_argument_03_mod
    implicit none
    integer :: i
    call set(1)
    do i = 1, 3
        call check_text((s), "aaaaa")
        call check_text((s(2:3)), "aa")
        call check_text((words(2)), "aaa")
        call check_text((text), "aaaaa")
        call check_text((list%name), "aaaaa")
        call check_texts((words))
        call check_list((list))
        call check_list((lists(2)))
        call check_lists((lists))
        call check_poly((list))
        call check_poly((poly))
        call check_c((s), (s(2:2)))
        if (length((s)) + length((text)) /= 10) error stop 11
        if (any(items((lists(i - i / 3))) + items((list)) /= [2])) error stop 14
    end do
    call check_transfer(transfer(s, s), s)
    print *, "ok"
end program
