! Elements of named constant arrays in the subscripts and in the bounds of
! nested loops of a DATA implied do loop
module data_implied_do_20_mod
    implicit none
    integer, parameter :: perm(3) = [3, 1, 2]
    integer :: i, j
    integer :: ma(3), mb(3)
    data (ma(perm(i)), i=1,3) /3, 1, 2/
    data ((mb(perm(j)), j=perm(i),perm(i)), i=1,3) /10, 20, 30/
end module

program data_implied_do_20
    use data_implied_do_20_mod, only: ma, mb, perm
    implicit none
    integer :: i, j, a(3), b(3)
    data (a(perm(i)), i=1,3) /3, 1, 2/
    data ((b(perm(j)), j=perm(i),perm(i)), i=1,3) /10, 20, 30/
    if (any(ma /= [1, 2, 3])) error stop
    if (any(mb /= [30, 10, 20])) error stop
    if (any(a /= [1, 2, 3])) error stop
    if (any(b /= [30, 10, 20])) error stop
    print *, "ok"
end program
