program read_140
    implicit none
    call test_external_unit()
    call test_internal_buffer()
    call test_allocatable()
    call test_multidim_and_nested()
    print *, "ok"
contains

    subroutine assert_close(a, b)
        real(8), intent(in) :: a, b
        if (abs(a - b) > 1.0d-12) error stop
    end subroutine

    subroutine test_external_unit()
        integer :: nf(3, 2), idx(0:2), k, i, n, u
        real(8) :: loads(0:6)

        nf = reshape([1, 2, 3, 4, 5, 6], [3, 2])
        idx = [6, 2, 4]

        open(newunit=u, file="read_140_ext.tmp", status="replace", action="write")
        write(u, '(A)') "2 2 10.0 20.0 30.0 1 1.5 2.5 3.5"
        write(u, '(A)') "40.0 50.0 60.0"
        write(u, '(A)') "7.0 8.0 9.0"
        write(u, '(A)') "11.0 22.0 33.0"
        close(u)

        open(newunit=u, file="read_140_ext.tmp", status="old", action="read")

        ! Implied-do loop with vector-subscripted array and 0: lower bound
        loads = -1.0d0
        read(u, *) n, (k, loads(nf(:, k)), i = 1, n)
        if (n /= 2) error stop
        call assert_close(loads(0), -1.0d0)
        call assert_close(loads(1), 1.5d0)
        call assert_close(loads(2), 2.5d0)
        call assert_close(loads(3), 3.5d0)
        call assert_close(loads(4), 10.0d0)
        call assert_close(loads(5), 20.0d0)
        call assert_close(loads(6), 30.0d0)

        ! Standalone vector-subscripted read with section subscript
        loads = 0.0d0
        k = 2
        read(u, *) loads(nf(:, k))
        call assert_close(loads(0), 0.0d0)
        call assert_close(loads(1), 0.0d0)
        call assert_close(loads(4), 40.0d0)
        call assert_close(loads(5), 50.0d0)
        call assert_close(loads(6), 60.0d0)

        ! Reversed/strided section as vector subscript
        loads = 0.0d0
        k = 1
        read(u, *) loads(nf(3:1:-1, k))
        call assert_close(loads(3), 7.0d0)
        call assert_close(loads(2), 8.0d0)
        call assert_close(loads(1), 9.0d0)

        ! Plain 1D vector subscript with 0: lower bound
        loads = 0.0d0
        read(u, *) loads(idx)
        call assert_close(loads(6), 11.0d0)
        call assert_close(loads(2), 22.0d0)
        call assert_close(loads(4), 33.0d0)

        close(u, status="delete")
    end subroutine

    subroutine test_internal_buffer()
        integer :: nf(3, 2), idx(0:2), k, i, n
        real(8) :: loads(0:6)
        character(len=96) :: buf

        nf = reshape([1, 2, 3, 4, 5, 6], [3, 2])
        idx = [5, 1, 3]

        ! Implied-do loop on internal file
        loads = -2.0d0
        buf = "2 2 10.0 20.0 30.0 1 4.0 5.0 6.0"
        read(buf, *) n, (k, loads(nf(:, k)), i = 1, n)
        if (n /= 2) error stop
        call assert_close(loads(0), -2.0d0)
        call assert_close(loads(1), 4.0d0)
        call assert_close(loads(2), 5.0d0)
        call assert_close(loads(3), 6.0d0)
        call assert_close(loads(4), 10.0d0)
        call assert_close(loads(5), 20.0d0)
        call assert_close(loads(6), 30.0d0)

        ! Standalone on internal file
        loads = 0.0d0
        k = 2
        buf = "100.0 200.0 300.0"
        read(buf, *) loads(nf(:, k))
        call assert_close(loads(4), 100.0d0)
        call assert_close(loads(5), 200.0d0)
        call assert_close(loads(6), 300.0d0)

        ! Plain 1D vector subscript on internal file
        loads = 0.0d0
        buf = "1.25 2.50 3.75"
        read(buf, *) loads(idx)
        call assert_close(loads(5), 1.25d0)
        call assert_close(loads(1), 2.50d0)
        call assert_close(loads(3), 3.75d0)
    end subroutine

    subroutine test_allocatable()
        integer, allocatable :: nf(:, :)
        real(8), allocatable :: loads(:)
        integer :: k, i, n, u
        character(len=96) :: buf

        allocate(loads(0:6))
        allocate(nf(0:2, 1:2))
        nf(0:2, 1) = [1, 2, 3]
        nf(0:2, 2) = [4, 5, 6]

        ! External unit with allocatable target (0:6) and allocatable index (0:2, 1:2)
        open(newunit=u, file="read_140_alloc.tmp", status="replace", action="write")
        write(u, '(A)') "2 2 10.5 20.5 30.5 1 1.25 2.25 3.25"
        write(u, '(A)') "77.0 88.0 99.0"
        close(u)

        open(newunit=u, file="read_140_alloc.tmp", status="old", action="read")
        loads = -3.0d0
        read(u, *) n, (k, loads(nf(:, k)), i = 1, n)
        if (n /= 2) error stop
        call assert_close(loads(0), -3.0d0)
        call assert_close(loads(1), 1.25d0)
        call assert_close(loads(2), 2.25d0)
        call assert_close(loads(3), 3.25d0)
        call assert_close(loads(4), 10.5d0)
        call assert_close(loads(5), 20.5d0)
        call assert_close(loads(6), 30.5d0)

        loads = 0.0d0
        k = 2
        read(u, *) loads(nf(:, k))
        call assert_close(loads(4), 77.0d0)
        call assert_close(loads(5), 88.0d0)
        call assert_close(loads(6), 99.0d0)
        close(u, status="delete")

        ! Internal buffer with allocatable arrays
        loads = -4.0d0
        buf = "1 2 15.0 25.0 35.0"
        read(buf, *) n, (k, loads(nf(:, k)), i = 1, n)
        if (n /= 1) error stop
        call assert_close(loads(0), -4.0d0)
        call assert_close(loads(4), 15.0d0)
        call assert_close(loads(5), 25.0d0)
        call assert_close(loads(6), 35.0d0)

        loads = 0.0d0
        k = 1
        buf = "9.0 8.0 7.0"
        read(buf, *) loads(nf(:, k))
        call assert_close(loads(1), 9.0d0)
        call assert_close(loads(2), 8.0d0)
        call assert_close(loads(3), 7.0d0)
    end subroutine

    subroutine test_multidim_and_nested()
        real(8) :: mat(3, 3), vec(0:5)
        integer :: ridx(2), cidx(2), map(4), sel(2)
        character(len=96) :: buf

        ridx = [3, 1]
        cidx = [2, 1]

        ! Mixed vector subscript + triplet (column-major order: rows vary fastest)
        mat = 0.0d0
        buf = "1.0 2.0 3.0 4.0 5.0 6.0"
        read(buf, *) mat(ridx, :)
        call assert_close(mat(3, 1), 1.0d0)
        call assert_close(mat(1, 1), 2.0d0)
        call assert_close(mat(3, 2), 3.0d0)
        call assert_close(mat(1, 2), 4.0d0)
        call assert_close(mat(3, 3), 5.0d0)
        call assert_close(mat(1, 3), 6.0d0)
        call assert_close(mat(2, 1), 0.0d0)

        ! Two vector subscripts (column-major: ridx varies fastest)
        mat = 0.0d0
        buf = "11.0 12.0 21.0 22.0"
        read(buf, *) mat(ridx, cidx)
        call assert_close(mat(3, 2), 11.0d0)
        call assert_close(mat(1, 2), 12.0d0)
        call assert_close(mat(3, 1), 21.0d0)
        call assert_close(mat(1, 1), 22.0d0)

        ! Nested vector subscript: vec(map(sel))
        map = [5, 3, 1, 4]
        sel = [4, 2]
        vec = 0.0d0
        buf = "42.0 33.0"
        read(buf, *) vec(map(sel))
        call assert_close(vec(4), 42.0d0)
        call assert_close(vec(3), 33.0d0)
        call assert_close(vec(0), 0.0d0)
    end subroutine

end program read_140
