! MOVE_ALLOC between variables and components: the elements of a component are
! those of the variable whose allocation it receives.
module arrays_alias_scopes_03_mod
    implicit none
    type :: box
        integer, allocatable :: k(:)
    end type
    integer, allocatable :: mv(:)
contains
    subroutine give(b)
        type(box), intent(inout) :: b
        call move_alloc(mv, b%k)
    end subroutine

    subroutine take(x, b)
        integer, allocatable, intent(inout) :: x(:)
        type(box), intent(inout) :: b
        call move_alloc(x, b%k)
    end subroutine

    subroutine moves(b, i, j, n, r)
        type(box), intent(inout) :: b
        integer, intent(in) :: i, j, n
        integer, intent(out) :: r
        integer, allocatable :: v(:)
        integer :: l
        r = 0
        do l = 1, n
            mv(i) = l
            call give(b)
            r = r + b%k(j)
            b%k(j) = 10*l
            call move_alloc(b%k, mv)
            r = r + mv(i)
        end do
        allocate(v(4))
        v(i) = 5
        call take(v, b)
        r = 10*r + b%k(j)
    end subroutine
end module

program arrays_alias_scopes_03
    use arrays_alias_scopes_03_mod
    implicit none
    type(box) :: b
    integer :: r
    allocate(mv(4))
    mv = 0
    call moves(b, 2, 2, 5, r)
    if (r /= 1655) error stop
    print *, "ok"
end program
