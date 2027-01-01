! Intrinsic functions in the subscripts and in the bounds
! of nested loops of a DATA implied do loop
module data_implied_do_19_mod
    implicit none
    type t
        integer :: x(2)
    end type
    integer :: i, j
    integer(8) :: k
    integer :: ma(3), mc(4), md(2, 3), me(6)
    type(t) :: mt(2)
    data (ma(mod(i,3)+1), i=1,3) /1, 2, 3/
    data (mc(ishft(k,1)), mc(ishft(k,1)-1), k=1,2) /2, 1, 4, 3/
    data ((md(3-i, max(j,1)), i=1,2), j=1,3) /2, 1, 4, 3, 6, 5/
    data ((me(i*(i-1)/2+j), j=1,abs(-i)), i=1,3) /1, 2, 3, 4, 5, 6/
    data ((mt(mod(i,2)+1)%x(abs(j)), j=1,2), i=1,2) /3, 4, 1, 2/
end module

subroutine check_procedure()
    implicit none
    integer :: i, j, a(3), c(3)
    data (a(mod(i,3)+1), i=1,3) /1, 2, 3/
    data ((c(modulo(j,3)+1), j=max(i,1),max(i,1)), i=1,3) /10, 20, 30/
    if (any(a /= [3, 1, 2])) error stop
    if (any(c /= [30, 10, 20])) error stop
end subroutine

program data_implied_do_19
    use data_implied_do_19_mod, only: ma, mc, md, me, mt
    implicit none
    integer :: i, p(4)
    ! The initial value of the loop variable is not its value in the loop
    integer, save :: n = 4
    character(2) :: s(3)
    data (p(max(n,1)), n=1,4) /1, 2, 3, 4/
    data (s(merge(1,i+1,i==3)), i=1,3) /"bb", "cc", "aa"/
    if (any(ma /= [3, 1, 2])) error stop
    if (any(mc /= [1, 2, 3, 4])) error stop
    if (any(md /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop
    if (any(me /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(mt(1)%x /= [1, 2]) .or. any(mt(2)%x /= [3, 4])) error stop
    if (any(p /= [1, 2, 3, 4]) .or. n /= 4) error stop
    if (any(s /= ["aa", "bb", "cc"])) error stop
    call check_procedure()
    print *, "ok"
end program
