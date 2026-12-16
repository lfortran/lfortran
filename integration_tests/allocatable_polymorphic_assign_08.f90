module allocatable_polymorphic_assign_08_m
    implicit none
    type :: item_t
        integer, allocatable :: ia
        integer(8), allocatable :: la
        real(8), allocatable :: ra
        logical, allocatable :: ba
        complex, allocatable :: za
        integer, pointer :: ip => null()
        real(8), pointer :: rp => null()
        logical, pointer :: bp => null()
        complex, pointer :: zp => null()
        integer :: plain = 0
        class(*), allocatable :: value
    contains
        procedure :: get
    end type

    type :: outer_t
        type(item_t) :: inner
    end type
contains
    subroutine get(self, from_allocatable, from_pointer)
        class(item_t), intent(in) :: self
        class(*), allocatable, intent(out) :: from_allocatable, from_pointer
        from_allocatable = self%ia
        from_pointer = self%ip
    end subroutine

    subroutine check_integer(a, expected)
        class(*), allocatable, intent(in) :: a
        integer, intent(in) :: expected
        if (.not. allocated(a)) error stop "not allocated"
        select type (a)
        type is (integer)
            if (a /= expected) error stop "wrong integer value"
        class default
            error stop "wrong dynamic type, expected integer"
        end select
    end subroutine

    subroutine check_real(a, expected)
        class(*), allocatable, intent(in) :: a
        real(8), intent(in) :: expected
        if (.not. allocated(a)) error stop "not allocated"
        select type (a)
        type is (real(8))
            if (abs(a - expected) > 1d-12) error stop "wrong real value"
        class default
            error stop "wrong dynamic type, expected real(8)"
        end select
    end subroutine
end module

program allocatable_polymorphic_assign_08
    use allocatable_polymorphic_assign_08_m
    implicit none
    type(item_t), target :: item
    type(item_t) :: items(3)
    type(outer_t) :: outer
    type(item_t), pointer :: item_ptr
    integer, target :: i, j
    real(8), target :: r
    logical, target :: b
    complex, target :: z
    class(*), allocatable :: a, c

    i = 11
    j = 13
    r = 4.5d0
    b = .true.
    z = (3.0, -4.0)

    ! Scalar allocatable components of intrinsic type
    item%ia = 7
    item%la = 8589934592_8
    item%ra = 2.5d0
    item%ba = .true.
    item%za = (1.0, 2.0)

    a = item%ia
    call check_integer(a, 7)

    ! The copy does not alias the component
    item%ia = 8
    call check_integer(a, 7)
    a = item%ia
    call check_integer(a, 8)

    a = item%la
    select type (a)
    type is (integer(8))
        if (a /= 8589934592_8) error stop "wrong integer(8) value"
    class default
        error stop "wrong dynamic type, expected integer(8)"
    end select

    a = item%ra
    call check_real(a, 2.5d0)

    a = item%ba
    select type (a)
    type is (logical)
        if (.not. a) error stop "wrong logical value"
    class default
        error stop "wrong dynamic type, expected logical"
    end select

    a = item%za
    select type (a)
    type is (complex)
        if (abs(a - (1.0, 2.0)) > 1e-6) error stop "wrong complex value"
    class default
        error stop "wrong dynamic type, expected complex"
    end select

    ! Scalar pointer components of intrinsic type
    item%ip => i
    item%rp => r
    item%bp => b
    item%zp => z

    a = item%ip
    call check_integer(a, 11)

    ! The copy does not alias the target of the component
    i = 12
    call check_integer(a, 11)
    a = item%ip
    call check_integer(a, 12)

    a = item%rp
    call check_real(a, 4.5d0)

    a = item%bp
    select type (a)
    type is (logical)
        if (.not. a) error stop "wrong logical value from pointer"
    class default
        error stop "wrong dynamic type, expected logical"
    end select

    a = item%zp
    select type (a)
    type is (complex)
        if (abs(a - (3.0, -4.0)) > 1e-6) error stop "wrong complex value from pointer"
    class default
        error stop "wrong dynamic type, expected complex"
    end select

    ! A component that is neither allocatable nor a pointer
    item%plain = 5
    a = item%plain
    call check_integer(a, 5)

    ! Components of a component, of an array element and of a pointer target
    outer%inner%ia = 21
    outer%inner%ip => j
    a = outer%inner%ia
    call check_integer(a, 21)
    a = outer%inner%ip
    call check_integer(a, 13)

    items(2)%ia = 31
    items(2)%rp => r
    a = items(2)%ia
    call check_integer(a, 31)
    a = items(2)%rp
    call check_real(a, 4.5d0)

    item_ptr => item
    a = item_ptr%ia
    call check_integer(a, 8)
    a = item_ptr%ip
    call check_integer(a, 12)

    ! Components of a polymorphic dummy argument
    call item%get(a, c)
    call check_integer(a, 8)
    call check_integer(c, 12)

    ! The variable is itself a component
    item%value = item%ia
    call check_integer(item%value, 8)
    item%value = item%rp
    call check_real(item%value, 4.5d0)

    print *, "ok"
end program
