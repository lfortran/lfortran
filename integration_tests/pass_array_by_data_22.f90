module pass_array_by_data_22_mod
    implicit none
    private
    public :: t_atoms, outer_alloc, outer_nested_pabd, mod_private_lb, mod_dummy_lb

    integer :: priv_lb = -3

    type :: t_atoms
        integer :: lmax(2) = [2, 3]
    end type

contains

    subroutine outer_alloc(atoms, itype)
        type(t_atoms), intent(in) :: atoms
        integer, intent(in) :: itype
        complex, allocatable :: lam(:,:)
        complex :: fixed(-2:2, -2:2)
        integer :: l

        l = atoms%lmax(itype)
        allocate(lam(-l:l, -l:l))
        lam = (0.0, 0.0)
        call inner_x(lam)
        if (lam(-l, -l) /= cmplx(-l, -l)) error stop
        if (lam(0, 0) /= (1.0, 2.0)) error stop
        if (lam(l, l) /= cmplx(l, l)) error stop

        if (l == 2) then
            fixed = (0.0, 0.0)
            call inner_a(fixed)
            if (fixed(-2, -2) /= (-2.0, 2.0)) error stop
            if (fixed(0, 0) /= (3.0, 4.0)) error stop
            if (fixed(2, 2) /= (2.0, -2.0)) error stop
        end if
    contains
        subroutine inner_x(x)
            complex, intent(out) :: x(-atoms%lmax(itype):, -atoms%lmax(itype):)
            integer :: lim
            lim = atoms%lmax(itype)
            if (lbound(x, 1) /= -lim .or. ubound(x, 1) /= lim) error stop
            if (lbound(x, 2) /= -lim .or. ubound(x, 2) /= lim) error stop
            if (size(x, 1) /= 2*lim + 1 .or. size(x, 2) /= 2*lim + 1) error stop
            x = (0.0, 0.0)
            x(-lim, -lim) = cmplx(-lim, -lim)
            x(0, 0) = (1.0, 2.0)
            x(lim, lim) = cmplx(lim, lim)
        end subroutine

        ! Dummy name alphabetically precedes `atoms` and `itype`
        subroutine inner_a(a)
            complex, intent(out) :: a(-atoms%lmax(itype):, -atoms%lmax(itype):)
            integer :: lim
            lim = atoms%lmax(itype)
            if (lbound(a, 1) /= -lim .or. ubound(a, 1) /= lim) error stop
            if (lbound(a, 2) /= -lim .or. ubound(a, 2) /= lim) error stop
            a = (0.0, 0.0)
            a(-lim, -lim) = cmplx(-lim, lim)
            a(0, 0) = (3.0, 4.0)
            a(lim, lim) = cmplx(lim, -lim)
        end subroutine
    end subroutine

    ! Both the host and the internal subroutine are specialized by pass_array_by_data
    subroutine outer_nested_pabd(atoms, itype, weights, out_val)
        type(t_atoms), intent(in) :: atoms
        integer, intent(in) :: itype
        real, intent(in) :: weights(:)
        complex, intent(out) :: out_val
        complex, allocatable :: lam(:,:,:,:)
        integer :: l

        l = atoms%lmax(itype)
        allocate(lam(-l:l, -l:l, 2, 2))
        lam = (0.0, 0.0)
        call l_dot_sigma(lam)
        out_val = lam(-l, l, 1, 2) * weights(1) + lam(l, -l, 2, 1) * weights(2)
    contains
        subroutine l_dot_sigma(arr)
            complex, intent(out) :: arr(-atoms%lmax(itype):, -atoms%lmax(itype):, :, :)
            integer :: lim
            lim = atoms%lmax(itype)
            if (lbound(arr, 1) /= -lim .or. ubound(arr, 1) /= lim) error stop
            if (lbound(arr, 2) /= -lim .or. ubound(arr, 2) /= lim) error stop
            if (lbound(arr, 3) /= 1 .or. ubound(arr, 3) /= 2) error stop
            if (lbound(arr, 4) /= 1 .or. ubound(arr, 4) /= 2) error stop
            arr = (0.0, 0.0)
            arr(-lim, lim, 1, 2) = (2.0, -1.0)
            arr(lim, -lim, 2, 1) = (1.0, 3.0)
        end subroutine
    end subroutine

    ! Assumed-shape dummy with private module variable lower bound
    subroutine mod_private_lb(arr)
        integer, intent(inout) :: arr(priv_lb:)
        if (lbound(arr, 1) /= -3 .or. ubound(arr, 1) /= 0) error stop
        arr(-3) = 10
        arr(0) = 40
    end subroutine

    ! Assumed-shape dummy with dummy-argument lower bound
    subroutine mod_dummy_lb(lb, arr)
        integer, intent(in) :: lb
        integer, intent(inout) :: arr(lb:)
        if (lbound(arr, 1) /= lb .or. ubound(arr, 1) /= lb + 3) error stop
        arr(lb) = 100
        arr(lb + 3) = 400
    end subroutine

end module

program pass_array_by_data_22
    use pass_array_by_data_22_mod
    implicit none
    type(t_atoms) :: atoms
    real :: w(2)
    complex :: res
    integer, allocatable :: v(:)
    integer :: vf(4)

    call outer_alloc(atoms, 1)
    call outer_alloc(atoms, 2)

    w = [2.0, 3.0]
    call outer_nested_pabd(atoms, 2, w, res)
    if (abs(res - (7.0, 7.0)) > 1.0e-6) error stop

    allocate(v(4))
    v = 0
    call mod_private_lb(v)
    if (v(1) /= 10 .or. v(4) /= 40) error stop

    vf = 0
    call mod_private_lb(vf)
    if (vf(1) /= 10 .or. vf(4) /= 40) error stop

    v = 0
    call mod_dummy_lb(-5, v)
    if (v(1) /= 100 .or. v(4) /= 400) error stop

    vf = 0
    call mod_dummy_lb(7, vf)
    if (vf(1) /= 100 .or. vf(4) /= 400) error stop

    print *, "ok"
end program
