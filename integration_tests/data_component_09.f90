module data_component_09_m
    ! The character defaults of the components without a DATA value are padded
    ! with blanks or truncated to the length of the component.
    implicit none
    type :: inner_t
        character(5) :: s = 'a'
    end type
    type :: item_t
        integer :: k
        character(8) :: c = 'ab'
        character(2) :: short = 'long'
        character(4) :: list(2) = 'q'
        character(3) :: names(2) = ['x', 'y']
        character(kind=4, len=6) :: wide = 4_'uvw'
        type(inner_t) :: x, y(2)
    end type
    type(item_t) :: v, a(2)
    data v%k /3/, a(2)%k /4/, a(1)%y(2)%s /'zz'/
contains
    subroutine check(item, k, s)
        type(item_t), intent(in) :: item
        integer, intent(in) :: k
        character(*), intent(in) :: s
        character(8) :: c
        character(5) :: inner
        if (k /= 0 .and. item%k /= k) error stop 1
        c = item%c
        if (c // '|' /= 'ab      |' .or. iachar(c(8:8)) /= 32) error stop 2
        if (item%short // '|' /= 'lo|') error stop 3
        if (item%list(1) // '|' /= 'q   |' .or. item%list(2) // '|' /= 'q   |') error stop 4
        if (item%names(1) // '|' /= 'x  |' .or. item%names(2) // '|' /= 'y  |') error stop 5
        if (item%wide // 4_'|' /= 4_'uvw   |') error stop 6
        inner = item%x%s
        if (inner // '|' /= 'a    |' .or. iachar(inner(5:5)) /= 32) error stop 7
        if (item%y(1)%s // '|' /= 'a    |') error stop 8
        inner = item%y(2)%s
        if (inner // '|' /= s // '|' .or. iachar(inner(5:5)) /= 32) error stop 9
    end subroutine
end module

program data_component_09
    use data_component_09_m
    implicit none
    call check(v, 3, 'a    ')
    call check(a(1), 0, 'zz   ')
    call check(a(2), 4, 'a    ')
    call local()
contains
    subroutine local()
        type(item_t) :: w, b(2)
        data w%k /5/, b(1)%k /6/
        call check(w, 5, 'a    ')
        call check(b(1), 6, 'a    ')
        call check(b(2), 0, 'a    ')
    end subroutine
end program
