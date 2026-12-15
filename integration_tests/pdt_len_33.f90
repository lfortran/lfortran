! The len of an automatic object is established on entry to the procedure
! or BLOCK and is not affected by later redefinition of the variables in its
! specification expression (8.3). A specification function (a pure module
! function, 10.1.11) computes a len, both for an automatic object and for a
! function result.
module pdt_len_33_m
    implicit none

    type :: grid(nx, ny)
        integer, len :: nx, ny
        real :: f(nx, ny)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    pure integer function with_halo(m)
        integer, intent(in) :: m
        with_halo = m + 2
    end function

    subroutine fixed_on_entry(m)
        integer, intent(inout) :: m
        type(grid(m, 2 * m)) :: g
        integer :: m0
        m0 = m
        m = m + 10
        if (g%nx /= m0 .or. g%ny /= 2 * m0) error stop "fixed_on_entry: lens changed"
        if (size(g%f, 1) /= m0 .or. size(g%f, 2) /= 2 * m0) error stop "fixed_on_entry: shape"
        block
            type(grid(m, 1)) :: h
            if (h%nx /= m0 + 10) error stop "fixed_on_entry: block len"
            m = 0
            if (h%nx /= m0 + 10) error stop "fixed_on_entry: block len changed"
        end block
    end subroutine

    subroutine halo(m)
        integer, intent(in) :: m
        type(grid(with_halo(m), with_halo(2 * m))) :: g
        if (g%nx /= m + 2 .or. g%ny /= 2 * m + 2) error stop "halo: lens"
        g%f = 0
        g%f(2:m + 1, 2:2 * m + 1) = 1
        if (abs(sum(g%f) - 2 * m * m) > 1e-6) error stop "halo: interior"
    end subroutine

    function padded(g) result(r)
        type(grid(*, *)), intent(in) :: g
        type(grid(with_halo(g%nx), with_halo(g%ny))) :: r
        r%f = 0
        r%f(2:g%nx + 1, 2:g%ny + 1) = g%f
    end function

end module

program pdt_len_33
    use pdt_len_33_m
    implicit none
    integer :: m
    type(grid(2, 3)) :: g

    m = rt(3)
    call fixed_on_entry(m)
    if (m /= 0) error stop "m after fixed_on_entry"
    call halo(rt(1))
    call halo(rt(4))
    g%f = 5
    associate (p => padded(g))
        if (p%nx /= 4 .or. p%ny /= 5) error stop "padded lens"
        if (abs(sum(p%f) - 30) > 1e-6) error stop "padded sum"
        if (abs(p%f(1, 1)) > 0 .or. abs(p%f(3, 4) - 5) > 1e-6) error stop "padded values"
    end associate
    print *, "ok"
end program
