program contig_stmt_03
    real :: x(4)
    real, target :: y(6)
    real, pointer :: p(:)
    x = [1.0, 2.0, 3.0, 4.0]
    call add_one(x)
    if (any(abs(x - [2.0, 3.0, 4.0, 5.0]) > 1.0e-6)) error stop 1

    y = [10.0, 20.0, 30.0, 40.0, 50.0, 60.0]
    p => y(1:6:2)
    call add_one(p)
    if (any(abs(y - [11.0, 20.0, 31.0, 40.0, 51.0, 60.0]) > 1.0e-6)) error stop 2

    print *, "ok"
contains
    subroutine add_one(a)
        contiguous :: a
        real :: a(:)
        if (.not. is_contiguous(a)) error stop 3
        a = a + 1.0
    end subroutine add_one
end program contig_stmt_03
