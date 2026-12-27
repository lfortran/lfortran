! Allocatable and pointer scalars, and such components, passed to an
! assumed-rank dummy argument that is neither.
module assumed_rank_38_mod
    implicit none
    type :: t
        integer :: v = 5
    end type
    type :: holder
        integer, allocatable :: ia
        integer, pointer :: ip
        type(t), allocatable :: ta
        type(t), pointer :: tp
    end type
contains
    integer function get_integer(x) result(r)
        integer, intent(in) :: x(..)
        r = 0
        select rank (x)
        rank (0)
            r = x
        end select
    end function

    integer function get_t(x) result(r)
        type(t), intent(in) :: x(..)
        r = 0
        select rank (x)
        rank (0)
            r = x%v
        end select
    end function
end module

program assumed_rank_38
    use assumed_rank_38_mod
    implicit none
    integer, allocatable :: ia
    integer, pointer :: ip
    integer, target :: i = 3
    type(t), allocatable :: ta
    type(t), pointer :: tp
    type(t), target :: x = t(8)
    type(holder) :: h

    allocate(ia, ta, h%ia, h%ta)
    ia = 2
    ta%v = 7
    h%ia = 11
    h%ta%v = 12
    ip => i
    tp => x
    h%ip => i
    h%tp => x
    if (get_integer(ia) /= 2) error stop 1
    if (get_integer(ip) /= 3) error stop 2
    if (get_integer(h%ia) /= 11) error stop 3
    if (get_integer(h%ip) /= 3) error stop 4
    if (get_t(ta) /= 7) error stop 5
    if (get_t(tp) /= 8) error stop 6
    if (get_t(h%ta) /= 12) error stop 7
    if (get_t(h%tp) /= 8) error stop 8
    print *, "ok"
end program
