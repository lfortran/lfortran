! Coarray dummy arguments: assumed-shape and allocatable coarray dummies,
! passed on to other procedures, coindexed in subroutines and functions.
module coarrays_92_m
    implicit none
contains
    subroutine bcast(c, src)
        real, intent(inout) :: c(:,:)[*]
        integer, intent(in) :: src
        sync all
        if (this_image() /= src) c = c(:,:)[src]
        sync all
    end subroutine

    subroutine bcast_twice(c, src)
        real, intent(inout) :: c(:,:)[*]
        integer, intent(in) :: src
        call bcast(c, src)
        call bcast(c, src)
    end subroutine

    real function remote_sum(c, img) result(s)
        real, intent(in) :: c(:,:)[*]
        integer, intent(in) :: img
        s = sum(c(:,:)[img])
    end function

    subroutine put_lut(lut, img, val)
        real, intent(inout) :: lut(:,:,:,:,:,:)[*]
        integer, intent(in) :: img
        real, intent(in) :: val(:,:)
        integer :: k, i, j, z
        do z = 1, size(lut, 5)
            do j = 1, size(lut, 3)
                do i = 1, size(lut, 2)
                    do k = 1, size(lut, 1)
                        lut(k, i, j, 1:size(val, 1), z, 1:size(val, 2))[img] = &
                            val + k + 10*i + 100*j + 1000*z
                    end do
                end do
            end do
        end do
    end subroutine

    subroutine load(d, n)
        real, allocatable, intent(inout) :: d(:,:)[:]
        integer, intent(in) :: n
        if (allocated(d)) deallocate(d)
        allocate(d(n, n + 1)[*])
        d = this_image()
    end subroutine
end module

program coarrays_92
    use coarrays_92_m
    implicit none
    real, allocatable :: a(:,:)[:], lut(:,:,:,:,:,:)[:], x(:,:)[:]
    real :: v(3,2)
    integer :: me, n, src, nb, p, q, r, s, t, u

    me = this_image()
    n = num_images()
    src = merge(1, me + 1, me == n)
    nb = merge(n, me - 1, me == 1)

    allocate(a(3,4)[*])
    a = me
    call bcast(a, 1)
    if (any(a /= 1)) error stop 1
    a = me
    call bcast_twice(a, n)
    if (any(a /= n)) error stop 2
    a = me
    sync all
    if (remote_sum(a, src) /= 12*src) error stop 3
    sync all

    allocate(lut(2,2,2,3,2,2)[*], source=0.0)
    v = me*10000
    call put_lut(lut, src, v)
    sync all
    do u = 1, 2
        do t = 1, 2
            do s = 1, 3
                do r = 1, 2
                    do q = 1, 2
                        do p = 1, 2
                            if (lut(p,q,r,s,t,u) /= nb*10000 + p + 10*q + 100*r + 1000*t) &
                                error stop 4
                        end do
                    end do
                end do
            end do
        end do
    end do

    call load(x, 3)
    if (size(x, 1) /= 3 .or. size(x, 2) /= 4) error stop 5
    sync all
    if (any(x(:,:)[src] /= src)) error stop 6
    call load(x, 2)
    if (size(x, 2) /= 3) error stop 7
    if (me == 1) print *, "ok"
end program
