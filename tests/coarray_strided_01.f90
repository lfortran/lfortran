! Strided gets and puts of coindexed sections of a rank-3 coarray: rank-2
! sections with strides and with a scalar subscript in any position, to and
! from noncontiguous local sections, and through an assumed-shape coarray
! dummy associated with a noncontiguous section of the actual, into a
! noncontiguous assumed-shape dummy. Image n's coarray is compared with
! a local model `m` of it, updated the same way.
module coarray_strided_01_m
    implicit none
contains
    subroutine get_put(x, img, v)
        real, intent(inout) :: x(:,:)[*]
        integer, intent(in) :: img
        real, intent(out) :: v(:,:)
        v = x(1:3:2, :)[img]
        x(2, :)[img] = -1
    end subroutine
end module

program coarray_strided_01
    use coarray_strided_01_m
    implicit none
    real :: a(4,5,3)[*], m(4,5,3), b(2,3), c(6,6), e(3,7)
    integer :: i, j, k, me, n
    me = this_image()
    n = num_images()
    do k = 1, 3
        do j = 1, 5
            do i = 1, 4
                a(i,j,k) = 1000*me + 100*i + 10*j + k
                m(i,j,k) = 1000*n + 100*i + 10*j + k
            end do
        end do
    end do
    sync all
    b = a(1:4:3, 2:4, 3)[n]
    if (any(b /= m(1:4:3, 2:4, 3))) error stop 1
    c = 0
    c(1:6:3, 2:6:2) = a(2:3, 1:5:2, 2)[n]
    if (any(c(1:6:3, 2:6:2) /= m(2:3, 1:5:2, 2))) error stop 2
    sync all
    if (me == 1) then
        a(2, 2:5, 1:3:2)[n] = c(1:4, 2:6:4)
        e = 0
        call get_put(a(:, 1:5:2, 2), n, e(1:3:2, 1:7:3))
        if (any(e(1:3:2, 1:7:3) /= m(1:3:2, 1:5:2, 2))) error stop 3
        if (any(e(2, :) /= 0)) error stop 4
    end if
    m(2, 2:5, 1:3:2) = c(1:4, 2:6:4)
    m(2, 1:5:2, 2) = -1
    sync all
    if (me == n) then
        if (any(a /= m)) error stop 5
    end if
    sync all
    if (me == 1) print *, "ok"
end program
