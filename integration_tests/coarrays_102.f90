! An allocatable coarray declared in a BLOCK construct is deallocated when
! the construct is left (F2023 9.7.3.2), however it is left: by reaching its
! end, or by RETURN, EXIT, CYCLE or GO TO, including an EXIT or CYCLE that
! targets a DO loop or another named construct around the BLOCK. Each call
! allocates 4 MiB, so a coarray that is never freed runs the memory out.
program coarrays_102
    implicit none
    integer, parameter :: expect_basic(0:3) = [101, 100, 20, 101]
    integer, parameter :: expect_loop(0:3) = [100, 100, 100, 100]
    integer, parameter :: expect_named(0:3) = [1100, 0, 1100, 1100]
    integer, parameter :: expect_goto(0:3) = [111, 100, 111, 111]
    integer, parameter :: expect_nested(0:3) = [111, 100, 0, 111]
    integer :: i, m
    do i = 1, 250
        m = mod(i, 4)
        if (f_basic(m) /= expect_basic(m)) error stop 1
        if (f_loop(m) /= expect_loop(m)) error stop 2
        if (f_named(m) /= expect_named(m)) error stop 3
        if (f_goto(m) /= expect_goto(m)) error stop 4
        if (f_nested(m) /= expect_nested(m)) error stop 5
    end do
    print *, "ok"

contains

    ! EXIT <block-name>, RETURN, and an EXIT of a loop inside the BLOCK.
    integer function f_basic(mode) result(res)
        integer, intent(in) :: mode
        integer :: j
        res = 0
        blk: block
            integer, allocatable :: a(:)[:]
            allocate(a(1048576)[*])
            a(1:10) = mode
            if (a(2) /= mode) error stop 10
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

    ! EXIT and CYCLE that leave the BLOCK and a DO loop around it.
    integer function f_loop(mode) result(res)
        integer, intent(in) :: mode
        integer :: k
        res = 0
        outer: do k = 1, 1
            blk: block
                integer, allocatable :: a(:)[:]
                allocate(a(1048576)[*])
                a(1:10) = mode
                if (a(2) /= mode) error stop 11
                if (mode == 0) exit
                if (mode == 1) exit outer
                if (mode == 2) cycle outer
                cycle
            end block blk
            res = res + 10
        end do outer
        res = res + 100
    end function

    ! EXIT of an IF construct around the BLOCK.
    integer function f_named(mode) result(res)
        integer, intent(in) :: mode
        res = 0
        ifc: if (mode < 5) then
            blk2: block
                integer, allocatable :: a(:)[:]
                allocate(a(1048576)[*])
                a(1:10) = mode
                if (a(2) /= mode) error stop 13
                if (mode == 1) exit ifc
                res = res + 100
            end block blk2
            res = res + 1000
        end if ifc
    end function

    ! GO TO a statement outside the BLOCK.
    integer function f_goto(mode) result(res)
        integer, intent(in) :: mode
        res = 0
        blk: block
            integer, allocatable :: a(:)[:]
            allocate(a(1048576)[*])
            a(1:10) = mode
            if (a(2) /= mode) error stop 15
            if (mode == 1) go to 100
            res = 1
        end block blk
        res = res + 10
100     res = res + 100
    end function

    ! Two nested BLOCKs: both are left by an EXIT of the outer one or a RETURN.
    integer function f_nested(mode) result(res)
        integer, intent(in) :: mode
        res = 0
        outer: block
            integer, allocatable :: a(:)[:]
            allocate(a(1048576)[*])
            a(1:10) = mode
            if (a(2) /= mode) error stop 16
            inner: block
                integer, allocatable :: b(:)[:]
                allocate(b(1048576)[*])
                b(1:10) = mode + 1
                if (b(2) /= mode + 1) error stop 17
                if (mode == 1) exit outer
                if (mode == 2) return
                res = res + 1
            end block inner
            res = res + 10
        end block outer
        res = res + 100
    end function

end program
