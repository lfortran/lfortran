module allocatable_polymorphic_assign_07_m
    implicit none
    type :: parser_t
        character(:), pointer :: name => null()
    contains
        procedure :: handle
    end type
contains
    subroutine handle(this, argument, args)
        class(parser_t), intent(in) :: this
        character(:), pointer :: argument
        class(*), allocatable, intent(inout) :: args
        character(:), pointer :: q
        q => argument
        args = q
    end subroutine

    subroutine check_string(args, expected)
        class(*), allocatable, intent(in) :: args
        character(*), intent(in) :: expected
        if (.not. allocated(args)) error stop "not allocated"
        select type (args)
        type is (character(*))
            if (len(args) /= len(expected)) error stop "wrong length"
            if (args /= expected) error stop "wrong value"
        class default
            error stop "wrong dynamic type"
        end select
    end subroutine
end module

program allocatable_polymorphic_assign_07
    use allocatable_polymorphic_assign_07_m
    implicit none
    type(parser_t) :: parser
    character(5), target :: s
    character(8), target :: long
    integer, target :: i
    real(8), target :: r
    character(:), pointer :: ptr
    character(5), pointer :: fixed_ptr
    integer, pointer :: int_ptr
    real(8), pointer :: real_ptr
    class(*), allocatable :: args, other

    s = "hello"
    long = "argument"

    ! The value of a deferred-length character pointer
    ptr => s
    args = ptr
    call check_string(args, "hello")

    ! The copy does not alias the target of the pointer
    s = "world"
    call check_string(args, "hello")

    ! An allocated variable takes the length of the new value
    ptr => long
    args = ptr
    call check_string(args, "argument")

    ! In a type-bound procedure
    ptr => s
    call parser%handle(ptr, other)
    call check_string(other, "world")
    ptr => long(1:3)
    call parser%handle(ptr, other)
    call check_string(other, "arg")

    ! A fixed-length character pointer
    fixed_ptr => s
    deallocate(args)
    args = fixed_ptr
    call check_string(args, "world")

    ! A character pointer component
    parser%name => long
    args = parser%name
    call check_string(args, "argument")

    ! Pointers of other intrinsic types
    i = 42
    int_ptr => i
    args = int_ptr
    i = 0
    select type (args)
    type is (integer)
        if (args /= 42) error stop "wrong integer value"
    class default
        error stop "wrong dynamic type"
    end select

    r = 1.5d0
    real_ptr => r
    args = real_ptr
    r = 0
    select type (args)
    type is (real(8))
        if (abs(args - 1.5d0) > 1d-12) error stop "wrong real value"
    class default
        error stop "wrong dynamic type"
    end select

    print *, "ok"
end program
