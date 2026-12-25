! DATA implied do loops with a negative step, without iterations, and with a
! step in a loop without iterations; also with integer(16) loop variables
module data_implied_do_21_mod
    implicit none
    integer :: i, j
    integer :: ma(3), mb(2, 2), mc(4), md(3), me(2), mz, my
    data (ma(i), i=3,1,-1) /3, 2, 1/
    data ((mb(i,j), i=2,1,-1), j=2,1,-1) /4, 3, 2, 1/
    data (mc(i), i=4,1,-3), (mc(i), i=3,2,-1) /4, 1, 3, 2/
    data ((md(i*(i-1)/2+j), j=i,1,-1), i=1,2) /1, 3, 2/
    data (me(i), i=2,1,2), mz /9/
    data ((me(i), i=1,2,-1), j=1,1,-1), my /8/
    integer(16) :: p, q
    integer :: mn(3), mo(6), mp(4)
    data (mn(p), p=3,1,-1) /3, 2, 1/
    data ((mo(p*(p-1)/2+q), q=p,1,-1), p=1,3) /1, 3, 2, 6, 5, 4/
    data (mp((p*2_16**70)/2_16**70), p=1,3,2), (mp(-p), p=-4,-2,2) /1, 3, 4, 2/
end module

subroutine check_procedure()
    implicit none
    integer :: i, j, a(3), b(2, 2), c(1), d(2), e(2), y, z
    integer(8) :: k
    data (a(i), i=3,1,-1) /3, 2, 1/
    data ((b(i,j), i=2,1,-1), j=2,1,-1) /4, 3, 2, 1/
    data (c(i), i=1,1,-1) /7/
    data z, ((d(i), i=2,1), j=1,1,-1) /5/
    ! As many objects as values, with a loop without iterations
    data (d(i), i=2,1), (d(j), j=1,2) /1, 2/
    ! The end of the loop is the largest value of its variable
    data (e(k-huge(k)+2), k=huge(k)-1,huge(k)) /1, 2/
    data ((e(i), i=2,1), j=1,100), y /6/
    integer(16) :: p, q
    integer :: f(3), g(6), h(4)
    data (f(p), p=3,1,-1) /3, 2, 1/
    data ((g(p*(p-1)/2+q), q=p,1,-1), p=1,3) /1, 3, 2, 6, 5, 4/
    data (h((p*2_16**70)/2_16**70), p=1,3,2), (h(-p), p=-4,-2,2) /1, 3, 4, 2/
    if (any(a /= [1, 2, 3])) error stop
    if (any(b /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    if (c(1) /= 7 .or. z /= 5 .or. y /= 6) error stop
    if (any(d /= [1, 2]) .or. any(e /= [1, 2])) error stop
    if (any(f /= [1, 2, 3]) .or. any(g /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(h /= [1, 2, 3, 4])) error stop
end subroutine

program data_implied_do_21
    use data_implied_do_21_mod, only: ma, mb, mc, md, mz, my, mn, mo, mp
    implicit none
    integer :: i, y(4)
    data (y(i), i=4,1,-2), (y(i), i=3,1,-2) /4, 2, 3, 1/
    if (any(ma /= [1, 2, 3])) error stop
    if (any(mb /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    if (any(mc /= [1, 2, 3, 4])) error stop
    if (any(md /= [1, 2, 3])) error stop
    if (mz /= 9 .or. my /= 8) error stop
    if (any(mn /= [1, 2, 3]) .or. any(mo /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(mp /= [1, 2, 3, 4])) error stop
    if (any(y /= [1, 2, 3, 4])) error stop
    call check_procedure()
    print *, "ok"
end program
