! INTENT(OUT) dummies of a len-parameterized type with default-initialized
! non-len components: they are reset on entry for scalar, array, optional
! (present and absent) and polymorphic array dummies, while the len values
! still come from the actual; plus REPEAT sized by LEN of a len-dependent
! component (7.5.4.6, 15.5.2.5, 8.5.10).
module pdt_len_78_m
    implicit none
    type :: cfg(n)
        integer, len :: n
        integer :: count = 42
        logical :: ready = .true.
        character(len=n) :: label
        real :: vals(n)
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine out_scalar(x, n)
        type(cfg(*)), intent(out) :: x
        integer, intent(in) :: n
        if (x%count /= 42 .or. .not. x%ready) error stop "scalar not reset"
        if (x%n /= n .or. len(x%label) /= n) error stop "scalar len"
        x%label = repeat("s", len(x%label))
    end subroutine
    subroutine out_array(x)
        type(cfg(*)), intent(out) :: x(:)
        if (any(x%count /= 42) .or. .not. all(x%ready)) error stop "array not reset"
        x(1)%count = 1
    end subroutine
    subroutine out_optional(x, present_expected)
        type(cfg(*)), intent(out), optional :: x
        logical, intent(in) :: present_expected
        if (present(x) .neqv. present_expected) error stop "present"
        if (present(x)) then
            if (x%count /= 42) error stop "optional not reset"
        end if
    end subroutine
    subroutine out_class(x)
        class(cfg(*)), intent(out) :: x(:)
        if (any(x%count /= 42) .or. size(x(1)%vals) /= x(size(x))%n) error stop "class array not reset"
    end subroutine
    subroutine run(n)
        integer, intent(in) :: n
        type(cfg(n)) :: a, b(3)
        a%count = -1
        a%ready = .false.
        call out_scalar(a, n)
        if (a%count /= 42 .or. a%label /= repeat("s", n)) error stop "scalar after runtime"
        b%count = -5
        b%ready = .false.
        call out_array(b)
        if (b(1)%count /= 1 .or. b(2)%count /= 42 .or. .not. b(3)%ready) error stop "array after runtime"
        b%count = -7
        call out_class(b)
        if (any(b%count /= 42)) error stop "class after runtime"
        a%count = 0
        call out_optional(a, .true.)
        if (a%count /= 42) error stop "optional after runtime"
        call out_optional(present_expected=.false.)
    end subroutine
end module

program pdt_len_78
    use pdt_len_78_m
    implicit none
    type(cfg(4)) :: c
    character(len=:), allocatable :: line

    c%count = 9
    call out_scalar(c, 4)
    if (c%count /= 42 .or. c%label /= "ssss") error stop "constant len scalar"
    line = repeat(c%label(1:1), len(c%label)) // repeat("-", 2*len(c%label))
    if (len(line) /= 12 .or. line /= "ssss--------") error stop "repeat with len of component"
    call run(rt(3))
    call run(rt(7))
    print *, "ok"
end program
