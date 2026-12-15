program select_type_class_star_char_02
    implicit none
    integer, parameter :: UCS4 = selected_char_kind('iso_10646')
    class(*), allocatable :: c
    character(len=2) :: t
    integer :: i

    ! 1. class(*), allocatable with default character kind
    c = 'abc'
    select type (c)
    type is (character(*))
        if (c /= 'abc') error stop 1
        if (c(2:2) /= 'b') error stop 2
        if (c(1:2) /= 'ab') error stop 3
        if (c(:2) /= 'ab') error stop 4
        if (c(2:) /= 'bc') error stop 5
        if (c(:) /= 'abc') error stop 6
        i = 2
        if (c(i:i) /= 'b') error stop 7
        t = c(2:3)
        if (t /= 'bc') error stop 8
        if (iachar(c(2:2)) /= iachar('b')) error stop 9
        if (ichar(c(3:3)) /= ichar('c')) error stop 10
    class default
        error stop 11
    end select

    ! 2. class(*), allocatable with UCS4 character kind
    c = UCS4_'xyz'
    select type (c)
    type is (character(len=*, kind=UCS4))
        if (c /= UCS4_'xyz') error stop 12
        if (c(2:2) /= UCS4_'y') error stop 13
        if (c(:2) /= UCS4_'xy') error stop 14
        if (c(2:) /= UCS4_'yz') error stop 15
        i = 3
        if (c(i:i) /= UCS4_'z') error stop 16
        if (iachar(c(1:1)) /= 120) error stop 17
    class default
        error stop 18
    end select

    ! 3. class(*), intent(in) dummy argument (default and UCS4, direct and named associate)
    call check_dummy_default('abc')
    call check_dummy_assoc('abc')
    call check_dummy_ucs4(UCS4_'xyz')
    call check_dummy_ucs4_assoc(UCS4_'xyz')

    print *, "ok"
contains

    subroutine check_dummy_default(s)
        class(*), intent(in) :: s
        character(len=2) :: sub
        integer :: k
        select type (s)
        type is (character(*))
            if (s(2:2) /= 'b') error stop 21
            if (s(:2) /= 'ab') error stop 22
            if (s(2:) /= 'bc') error stop 23
            k = 1
            if (s(k:k) /= 'a') error stop 24
            sub = s(1:2)
            if (sub /= 'ab') error stop 25
            if (iachar(s(1:1)) /= iachar('a')) error stop 26
        class default
            error stop 27
        end select
    end subroutine check_dummy_default

    subroutine check_dummy_assoc(s)
        class(*), intent(in) :: s
        character(len=2) :: sub
        integer :: k
        select type (u => s)
        type is (character(*))
            if (u(2:2) /= 'b') error stop 31
            if (u(:2) /= 'ab') error stop 32
            if (u(2:) /= 'bc') error stop 33
            k = 3
            if (u(k:k) /= 'c') error stop 34
            sub = u(2:3)
            if (sub /= 'bc') error stop 35
            if (iachar(u(2:2)) /= iachar('b')) error stop 36
        class default
            error stop 37
        end select
    end subroutine check_dummy_assoc

    subroutine check_dummy_ucs4(s)
        class(*), intent(in) :: s
        integer :: k
        select type (s)
        type is (character(len=*, kind=UCS4))
            if (iachar(s(1:1)) /= 120) error stop 41
            if (s(2:2) /= UCS4_'y') error stop 42
            if (s(2:) /= UCS4_'yz') error stop 43
            k = 2
            if (s(k:k) /= UCS4_'y') error stop 44
        class default
            error stop 45
        end select
    end subroutine check_dummy_ucs4

    subroutine check_dummy_ucs4_assoc(s)
        class(*), intent(in) :: s
        select type (u => s)
        type is (character(len=*, kind=UCS4))
            if (iachar(u(1:1)) /= 120) error stop 51
            if (u(2:3) /= UCS4_'yz') error stop 52
            if (u(:2) /= UCS4_'xy') error stop 53
        class default
            error stop 54
        end select
    end subroutine check_dummy_ucs4_assoc

end program select_type_class_star_char_02
