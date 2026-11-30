! ALLOCATE with MOLD=: only the type parameters (and the shape, for an array
! mold) come from the mold; no values are copied (9.7.1.1, 9.7.1.2). A mold
! that is a variable need not be defined (9.7.1.2), so an undefined local
! with a runtime length is used here.
module pdt_len_45_m
    implicit none
    type :: grid(nx, ny)
        integer, len :: nx, ny
        real :: f(nx, ny)
        integer :: count = 0
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine from_mold(mx, my)
        integer, intent(in) :: mx, my
        type(grid(mx, my)) :: tmpl, tarr(3)
        type(grid(:, :)), allocatable :: g, garr(:)
        allocate(g, mold=tmpl)
        if (g%nx /= mx .or. g%ny /= my) error stop "g params"
        if (any(shape(g%f) /= [mx, my])) error stop "shape(g%f)"
        ! Default initialization applies to the new object
        if (g%count /= 0) error stop "g%count default init"
        g%f = 1.0
        if (sum(g%f) /= real(mx * my)) error stop "sum(g%f)"

        allocate(garr, mold=tarr)
        if (size(garr) /= 3) error stop "size(garr)"
        if (garr(3)%nx /= mx .or. garr(1)%ny /= my) error stop "garr params"
        if (any(shape(garr(2)%f) /= [mx, my])) error stop "shape(garr(2)%f)"
    end subroutine
end module

program pdt_len_45
    use pdt_len_45_m
    implicit none
    type(grid(:, :)), allocatable :: a, b
    type(grid(2, 5)) :: fixed

    call from_mold(rt(3), rt(4))
    call from_mold(rt(1), rt(1))

    fixed%f = 9.0
    fixed%count = 42
    allocate(a, mold=fixed)
    if (a%nx /= 2 .or. a%ny /= 5) error stop "a params"
    if (a%count /= 0) error stop "a%count was copied from the mold"

    ! A mold that is itself an allocated deferred-length object
    allocate(b, mold=a)
    if (b%nx /= 2 .or. b%ny /= 5) error stop "b params"
    if (any(shape(b%f) /= [2, 5])) error stop "shape(b%f)"
    print *, "ok"
end program
