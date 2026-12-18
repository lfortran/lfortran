! An allocatable coarray declared in a BLOCK construct is deallocated when
! the construct is left (F2023 9.7.3.2), however it is left. Each call
! allocates 1 MiB, so a coarray that is never freed runs the memory out.
program coarrays_102
    implicit none
    integer :: i, r
    r = 0
    do i = 1, 2000
        r = r + run(mod(i, 4))
    end do
    if (r /= 161000) error stop 1
    print *, "ok"

contains

    integer function run(mode) result(res)
        integer, intent(in) :: mode
        integer :: j
        res = 0
        blk: block
            integer, allocatable :: a(:)[:]
            allocate(a(262144)[*])
            a = mode
            if (mode == 1) exit blk
            if (mode == 2) then
                res = 20
                return
            end if
            do j = 1, 3
                if (j == 2) exit
                res = res + 1
            end do
        end block blk
        res = res + 100
    end function

end program
