! A scalar type(*) dummy of a non-bind(c) procedure receives the raw address
! of its actual argument (a C `void *`), matching C libraries with Fortran
! underscore-mangled interfaces (e.g. PETSc, MPI) and Fortran-to-Fortran calls.
module assumed_type_11_m
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_loc, c_f_pointer
    implicit none

    type :: myctx
        integer(c_int) :: val
    end type

    interface
        subroutine at11_read_int(ctx, out)
            import :: c_int
            type(*), intent(in) :: ctx
            integer(c_int), intent(out) :: out
        end subroutine

        subroutine at11_write_int(ctx, val)
            import :: c_int
            type(*), intent(inout) :: ctx
            integer(c_int), intent(in) :: val
        end subroutine

        subroutine at11_read_double(ctx, out)
            import :: c_double
            type(*), intent(in) :: ctx
            real(c_double), intent(out) :: out
        end subroutine

        subroutine at11_write_chars(ctx)
            type(*), intent(inout) :: ctx
        end subroutine
    end interface

contains

    subroutine f_cloc_read(ctx, out)
        type(*), intent(in), target :: ctx
        integer(c_int), intent(out) :: out
        integer(c_int), pointer :: p
        call c_f_pointer(c_loc(ctx), p)
        out = p
    end subroutine

    subroutine f_forward_to_c(ctx, out)
        type(*), intent(in) :: ctx
        integer(c_int), intent(out) :: out
        call at11_read_int(ctx, out)
    end subroutine

    subroutine f_forward_to_f(ctx, out)
        type(*), intent(in) :: ctx
        integer(c_int), intent(out) :: out
        call f_cloc_read(ctx, out)
    end subroutine

    subroutine f_opt_leaf(ctx, out)
        type(*), intent(in), optional :: ctx
        integer(c_int), intent(out) :: out
        if (present(ctx)) then
            call at11_read_int(ctx, out)
        else
            out = -1
        end if
    end subroutine

    subroutine f_opt_forward(ctx, out)
        type(*), intent(in), optional :: ctx
        integer(c_int), intent(out) :: out
        call f_opt_leaf(ctx, out)
    end subroutine

end module

program assumed_type_11
    use assumed_type_11_m
    implicit none

    type(myctx) :: c
    integer(c_int) :: i, res, arr(3)
    integer(c_int), allocatable :: ia
    integer(c_int), pointer :: ip
    integer(c_int), target :: tgt
    real(c_double) :: d, dres
    character(len=3) :: s

    ! Derived type passed to non-bind(c) C function
    c%val = 42
    res = 0
    call at11_read_int(c, res)
    if (res /= 42) error stop 1

    call at11_write_int(c, 99)
    if (c%val /= 99) error stop 2

    ! Intrinsic scalars
    i = 17
    res = 0
    call at11_read_int(i, res)
    if (res /= 17) error stop 3

    d = 3.25d0
    dres = 0.0d0
    call at11_read_double(d, dres)
    if (abs(dres - 3.25d0) > 1.0d-12) error stop 4

    ! Character scalar
    s = "abc"
    call at11_write_chars(s)
    if (s /= "xyz") error stop 5

    ! Allocatable, pointer, and array element
    allocate(ia)
    ia = 55
    res = 0
    call at11_read_int(ia, res)
    if (res /= 55) error stop 6

    tgt = 66
    ip => tgt
    res = 0
    call at11_read_int(ip, res)
    if (res /= 66) error stop 7

    arr = [10, 20, 30]
    res = 0
    call at11_read_int(arr(2), res)
    if (res /= 20) error stop 8

    ! Fortran-to-Fortran and Fortran-to-C forwarding
    res = 0
    call f_cloc_read(c, res)
    if (res /= 99) error stop 9

    res = 0
    call f_forward_to_c(c, res)
    if (res /= 99) error stop 10

    res = 0
    call f_forward_to_f(c, res)
    if (res /= 99) error stop 11

    ! Optional scalar type(*) dummies (present, absent, and forwarded)
    res = 0
    call f_opt_leaf(c, res)
    if (res /= 99) error stop 12

    res = 0
    call f_opt_leaf(out=res)
    if (res /= -1) error stop 13

    res = 0
    call f_opt_forward(c, res)
    if (res /= 99) error stop 14

    res = 0
    call f_opt_forward(out=res)
    if (res /= -1) error stop 15

    print *, "ok"
end program
