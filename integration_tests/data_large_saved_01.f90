! Large arrays (> 1 MB) that DATA initializes in procedures and BLOCKs have
! their values before the first entry, whatever is executed first, and many
! separate values do not become one assignment each.
module data_large_saved_01_mod
implicit none
integer, parameter :: n = 400000
contains

    subroutine branch(k, r)
        integer, intent(in) :: k
        integer, intent(out) :: r
        integer :: a(n), b(n)
        if (k == 1) go to 10
        data a /n*3/
        data b(4) /5/
        r = 0
        return
10      r = 10*a(9) + b(4)
        a(9) = a(9) + 1
    end subroutine

    subroutine changed_before(k, r)
        integer, intent(in) :: k
        integer, intent(out) :: r
        integer :: a(n)
        a(1) = a(1) + k
        data a /200000*3, 200000*4/
        r = a(1)
    end subroutine

    subroutine first(k, r)
        integer, intent(in) :: k
        integer, intent(out) :: r
        integer :: a(n)
        data a /200000*3, 200000*4/
        r = -k
        return
        entry second(k, r)
        r = a(k)
        a(k) = a(k) + 10
    end subroutine

    subroutine shared(r)
        integer, intent(out) :: r
        integer :: a(n), b(n)
        equivalence (a, b)
        data a /n*5/
        r = b(1) + b(n)
        b(1) = b(1) + 1
    end subroutine

    subroutine many_values(call_no)
        integer, intent(in) :: call_no
        integer :: i
        integer :: whole(n), sections(n)
        real(8) :: every_second(200000)
        data (whole(i), i = 1, n) /n*3/
        data sections(1:200000) /200000*3/, sections(200001:n) /200000*4/
        data (every_second(i), i = 1, 200000, 2) /100000*1.5d0/
        if (sum(whole) /= 3*n + call_no - 1) error stop 20
        if (sections(1) /= 2 + call_no) error stop 21
        if (sections(200000) /= 3 .or. sections(200001) /= 4) error stop 22
        if (sections(n) /= 4) error stop 23
        if (every_second(199999) /= 1.5d0 .or. every_second(200000) /= 0) error stop 24
        whole(7) = whole(7) + 1
        sections(1) = sections(1) + 1
    end subroutine

end module

program data_large_saved_01
use data_large_saved_01_mod
implicit none
integer :: i, r
integer :: pieces(n)
data pieces(1:3) /1, 2, 3/, pieces(4) /4/, pieces(5:n - 1) /399995*5/, pieces(n) /6/

call branch(1, r)
if (r /= 35) error stop 1
call branch(1, r)
if (r /= 45) error stop 2
call changed_before(5, r)
if (r /= 8) error stop 3
call changed_before(6, r)
if (r /= 14) error stop 4
call second(n, r)
if (r /= 4) error stop 5
call second(n, r)
if (r /= 14) error stop 6
call shared(r)
if (r /= 10) error stop 7
call shared(r)
if (r /= 11) error stop 8
call many_values(1)
call many_values(2)
do i = 1, 2
    block
        integer :: a(n)
        data a /200000*1, 200000*2/
        a(1) = a(1) + 1
        if (a(1) /= 1 + i .or. a(200000) /= 1 .or. a(n) /= 2) error stop 9
    end block
end do
if (any(pieces(1:5) /= [1, 2, 3, 4, 5])) error stop 10
if (pieces(n - 1) /= 5 .or. pieces(n) /= 6) error stop 11
end program
