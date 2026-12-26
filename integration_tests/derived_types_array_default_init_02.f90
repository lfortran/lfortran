! Default initial value of an array component whose elements have character
! components: each object owns its characters and frees them.
module derived_types_array_default_init_02_mod
    implicit none
    type :: axis_t
        character(len=6) :: label
        character(len=2) :: units(2) = ["cm", "mm"]
        integer :: ticks = 5
    end type
    type :: plot_t
        type(axis_t) :: axes(2) = [axis_t("width"), axis_t("height", ["km", "nm"], 7)]
        character(len=4) :: title = "none"
    end type
    type, extends(plot_t) :: color_plot_t
        type(axis_t) :: grid(2, 1) = reshape([axis_t("east"), axis_t("north")], [2, 1])
    end type
    type :: page_t
        type(plot_t) :: plots(2)
    end type
    type(plot_t) :: shared
contains
    subroutine check(p, code)
        type(plot_t), intent(in) :: p
        integer, intent(in) :: code
        if (p%axes(1)%label /= "width" .or. p%axes(2)%label /= "height") error stop code
        if (any(p%axes(1)%units /= ["cm", "mm"])) error stop code + 1
        if (any(p%axes(2)%units /= ["km", "nm"])) error stop code + 2
        if (any(p%axes%ticks /= [5, 7])) error stop code + 3
        if (p%title /= "none") error stop code + 4
    end subroutine

    subroutine local_plot()
        type(plot_t) :: p
        call check(p, 10)
        ! a change must not reach the default value of the next object
        p%axes(1)%label = "depth"
        p%axes(2)%units(1) = "ft"
        if (p%axes(1)%label /= "depth" .or. p%axes(2)%units(1) /= "ft") error stop 15
    end subroutine

    subroutine reset(p)
        type(plot_t), intent(out) :: p
        p%title = "none"
    end subroutine

    function new_plot() result(p)
        type(plot_t) :: p
    end function
end module

program derived_types_array_default_init_02
    use derived_types_array_default_init_02_mod
    implicit none
    type(plot_t) :: p, q, list(2)
    type(plot_t), allocatable :: a, b(:)
    type(color_plot_t) :: c
    type(page_t) :: page
    integer :: i

    call check(p, 20)
    do i = 1, 3
        call local_plot()
    end do
    q = p
    q%axes(1)%label = "radius"
    call check(p, 30)
    call reset(q)
    call check(q, 40)
    q = new_plot()
    call check(q, 50)
    call check(shared, 60)
    do i = 1, 2
        call check(list(i), 70)
        call check(page%plots(i), 80)
    end do
    allocate(a, b(2))
    call check(a, 90)
    call check(b(2), 100)
    deallocate(a, b)
    call check(c%plot_t, 110)
    if (c%grid(1, 1)%label /= "east" .or. c%grid(2, 1)%label /= "north") error stop 120
    if (c%grid(2, 1)%units(2) /= "mm") error stop 121
    print *, "ok"
end program
