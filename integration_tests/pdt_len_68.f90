! Finalization involving len parameters: finalizable non-parameterized
! components inside a len-parameterized type (a scalar and an array whose
! extent is the len) for scalar and array locals, and a polymorphic
! class(base(:)) allocatable holding an extension that is finalized exactly
! once, extension final first, then the parent's (7.5.6.2, 7.5.6.3).
module pdt_len_68_m
    implicit none
    type :: inner
        integer :: id = 0
    contains
        final :: fin_inner
    end type
    type :: holder(n)
        integer, len :: n
        type(inner) :: one
        type(inner) :: many(n)
    end type
    type :: base(n)
        integer, len :: n
        integer :: a(n)
    contains
        final :: fin_base
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        integer :: b(m)
    contains
        final :: fin_ext
    end type
    integer :: n_inner = 0
    character(len=40) :: log = ""
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    impure elemental subroutine fin_inner(x)
        type(inner), intent(inout) :: x
        n_inner = n_inner + 1
    end subroutine
    subroutine fin_base(x)
        type(base(*)), intent(inout) :: x
        write(log(len_trim(log)+1:), '(a,i0)') "B", x%n
    end subroutine
    subroutine fin_ext(x)
        type(ext(*, *)), intent(inout) :: x
        write(log(len_trim(log)+1:), '(a,i0)') "E", x%m
    end subroutine
    subroutine scalar_local(n)
        integer, intent(in) :: n
        type(holder(n)) :: h
        h%one%id = 1
    end subroutine
    subroutine array_local(n)
        integer, intent(in) :: n
        type(holder(n)) :: h(n)
        h(1)%one%id = 1
    end subroutine
    subroutine poly_local(n, m)
        integer, intent(in) :: n, m
        class(base(:)), allocatable :: p
        allocate(ext(n, m) :: p)
        p%a = 1
    end subroutine
end module

program pdt_len_68
    use pdt_len_68_m
    implicit none
    class(base(:)), allocatable :: p
    integer :: n

    n = rt(4)
    call scalar_local(n)
    if (n_inner /= 1 + n) error stop "scalar holder components"
    n_inner = 0
    call array_local(n)
    if (n_inner /= n*(1 + n)) error stop "array holder components"

    allocate(ext(n=2, m=rt(3)) :: p)
    if (p%n /= 2) error stop "p%n"
    deallocate(p)
    if (trim(log) /= "E3B2") error stop "deallocate polymorphic finalization"

    log = ""
    call poly_local(rt(5), 6)
    if (trim(log) /= "E6B5") error stop "end of scope polymorphic finalization"
    print *, "ok"
end program
