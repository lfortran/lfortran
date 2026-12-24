! Subscripts of a DATA implied do loop that convert the kind of a loop variable
module data_implied_do_18_mod
    implicit none
    integer :: i
    integer(1) :: k
    integer(8) :: j
    integer :: ma(6), mb(2, 2), mc(4)
    data (ma(2*k), k=1,3) /2, 4, 6/
    data (ma(2*k-1), k=1,3) /1, 3, 5/
    data ((mb(i, 3-j), i=1,2), j=1,2) /3, 4, 1, 2/
    data ((mc(j+2*i), i=0,1), j=1,2) /1, 3, 2, 4/
end module

subroutine check_procedure()
    implicit none
    integer :: i, a(4)
    integer(8) :: j
    data ((a(j+2*i), i=0,1), j=1,2) /1, 3, 2, 4/
    if (any(a /= [1, 2, 3, 4])) error stop
end subroutine

program data_implied_do_18
    use data_implied_do_18_mod, only: ma, mb, mc
    implicit none
    integer :: e(6), i, tri(3)
    integer(1) :: k
    integer(8) :: j
    data (e(2*k), k=1,3) /2, 4, 6/
    data (e(2*k-1), k=1,3) /1, 3, 5/
    data ((tri(i+j-1), j=i,i), i=1,2) /7, 8/, tri(2) /9/
    if (any(ma /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(mb /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    if (any(mc /= [1, 2, 3, 4])) error stop
    if (any(e /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(tri /= [7, 9, 8])) error stop
    call check_procedure()
    print *, "ok"
end program
