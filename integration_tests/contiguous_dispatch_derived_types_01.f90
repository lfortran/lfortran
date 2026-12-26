! Procedures with assumed-shape dummy arguments that also have scalar dummy
! arguments of derived and character type, called with sections that are
! contiguous or not.
module contiguous_dispatch_derived_types_01_types
    implicit none
    type :: cell
        real(8), allocatable :: area(:)
        integer :: n
    contains
        procedure :: total
    end type
    type, extends(cell) :: marked_cell
        integer :: mark = 7
    end type
contains
    function total(self) result(r)
        class(cell), intent(in) :: self
        real(8) :: r
        r = sum(self%area)
    end function
end module

module contiguous_dispatch_derived_types_01_mod
    use contiguous_dispatch_derived_types_01_types, only: marked => marked_cell
    implicit none
contains
    subroutine flux(c, v, f, stat, errmsg)
        use contiguous_dispatch_derived_types_01_types, only: cell
        type(cell), intent(in) :: c
        real(8), intent(in) :: v(:)
        real(8), intent(out) :: f(:,:)
        integer, intent(out) :: stat
        character(:), allocatable, intent(inout) :: errmsg
        real(8) :: s(c%n)
        integer :: i
        stat = 0
        s = c%area*2
        do i = 1, c%n
            f(:,i) = s(i)*v
        end do
        if (v(1) < 0) then
            stat = 1
            errmsg = "negative"
        end if
    end subroutine

    subroutine poly(c, m, v, r)
        use contiguous_dispatch_derived_types_01_types, only: renamed => cell
        class(renamed), intent(inout) :: c
        type(marked), intent(in), optional :: m
        real(8), intent(in) :: v(:)
        real(8), intent(out) :: r
        real(8) :: s(size(v))
        s = v
        r = sum(s) + c%total()
        if (present(m)) r = r + m%mark
        select type (c)
        type is (marked)
            c%mark = c%mark + size(v)
        end select
    end subroutine
end module

program contiguous_dispatch_derived_types_01
    use contiguous_dispatch_derived_types_01_types
    use contiguous_dispatch_derived_types_01_mod
    implicit none
    type(cell) :: c
    type(marked_cell) :: m
    real(8) :: v(4) = [1d0, 2d0, 3d0, 4d0], f(4,3), r
    integer :: stat
    character(:), allocatable :: errmsg

    allocate(c%area(2), m%area(1))
    c%n = 2
    c%area = [10d0, 20d0]
    m%n = 1
    m%area = [5d0]
    f = -1
    call flux(c, v(1:2), f(1:2,1:2), stat, errmsg)
    if (stat /= 0 .or. allocated(errmsg)) error stop
    if (any(abs(f(1:2,1:2) - reshape([20d0, 40d0, 40d0, 80d0], [2,2])) > 1d-12)) error stop
    f = -1
    call flux(c, v(4:1:-2), f(1:4:3,1:3:2), stat, errmsg)
    if (stat /= 0) error stop
    if (any(abs(f(1:4:3,1:3:2) - reshape([80d0, 40d0, 160d0, 80d0], [2,2])) > 1d-12)) error stop
    if (any(f(2:3,:) /= -1) .or. any(f(:,2) /= -1)) error stop
    call flux(c, -v(1:3:2), f(1:2,1:2), stat, errmsg)
    if (stat /= 1 .or. errmsg /= "negative") error stop
    deallocate(errmsg)
    call flux(c, [-1d0, 1d0], f(1:4:3,1:3:2), stat, errmsg)
    if (stat /= 1 .or. errmsg /= "negative") error stop

    call poly(c, v=v, r=r)
    if (abs(r - 40) > 1d-12) error stop
    call poly(c, m, v(1:3:2), r)
    if (abs(r - 41) > 1d-12) error stop
    call poly(m, m=marked_cell(area=[1d0], n=1), v=v(1:4:3), r=r)
    if (abs(r - 17) > 1d-12) error stop
    if (m%mark /= 9) error stop
    print *, "ok"
end program
