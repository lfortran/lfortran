! The type given in the implied do loop of a DATA statement holds for its
! variable (F2018 19.4 p5), without a declaration, or with one of another type.
module data_type_spec_none
    implicit none
    integer, parameter :: ik = selected_int_kind(18)
    integer :: a(3), b(3), c(2, 2), d(3), e(6)
    data (a(i), integer :: i=1,3) /1, 2, 3/
    data (b(i), integer(8) :: i=1,3) /4, 5, 6/
    data ((c(i,j), integer :: i=1,2), integer(8) :: j=1,2) /1, 2, 3, 4/
    data (d(4-i), integer(ik) :: i=1,3) /7, 8, 9/
    data (e(i), integer :: i=1,5,2) /1, 3, 5/, (e(2*i), integer :: i=1,3) /2, 4, 6/
end module

module data_type_spec_real
    implicit real (a-z)
    integer :: ra(3), rb(2, 2)
    data (ra(i), integer :: i=1,3) /11, 12, 13/
    data ((rb(i,j), integer :: i=1,2), integer :: j=1,2) /5, 6, 7, 8/
    data y /2.5/
contains
    real function half(x)
        real :: x
        ! An implicitly typed variable of this function
        i = x / 2
        half = i
    end function
end module

module data_type_spec_declared
    implicit none
    real :: i = 1.5
    character(3) :: j = "abc"
    integer :: da(2, 2)
    data ((da(i,j), integer :: i=1,2), integer :: j=1,2) /1, 2, 3, 4/
end module

subroutine check_none()
    implicit none
    integer :: a(3), c(2, 3)
    real :: i
    data (a(i), integer :: i=1,3) /1, 2, 3/
    data ((c(i,j), integer(8) :: i=1,2), integer :: j=1,3) /1, 2, 3, 4, 5, 6/
    i = 0.5
    if (any(a /= [1, 2, 3])) error stop
    if (any(c /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop
    if (i /= 0.5) error stop
end subroutine

subroutine check_real()
    implicit real (a-z)
    integer :: a(3)
    data (a(i), integer :: i=1,3) /1, 2, 3/
    i = 0.5
    if (any(a /= [1, 2, 3])) error stop
    if (i /= 0.5) error stop
end subroutine

program data_implied_do_17
    use data_type_spec_none
    use data_type_spec_real, only: ra, rb, half
    use data_type_spec_declared, only: i, j, da
    implicit none
    integer :: p(2), q(2, 2)
    data (p(k), integer :: k=1,2) /4, 5/
    data ((q(k,l), integer(8) :: k=1,2), integer :: l=1,2) /1, 2, 3, 4/

    if (any(a /= [1, 2, 3])) error stop
    if (any(b /= [4, 5, 6])) error stop
    if (any(c /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    if (any(d /= [9, 8, 7])) error stop
    if (any(e /= [1, 2, 3, 4, 5, 6])) error stop
    if (any(ra /= [11, 12, 13])) error stop
    if (any(rb /= reshape([5, 6, 7, 8], [2, 2]))) error stop
    if (half(5.0) /= 2.5) error stop
    if (i /= 1.5 .or. j /= "abc") error stop
    if (any(da /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    if (any(p /= [4, 5])) error stop
    if (any(q /= reshape([1, 2, 3, 4], [2, 2]))) error stop
    call check_none()
    call check_real()
    print *, "ok"
end program
