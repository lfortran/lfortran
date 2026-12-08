! Implicitly typed declarations inside BLOCK constructs under --implicit-typing:
! default implicit typing on first BLOCK, shadowing a host scalar, nested
! BLOCKs, explicit IMPLICIT in host scope, and IMPLICIT NONE in host scope
! with DIMENSION before type declaration (#20043).
program block_38
    ! Default implicit typing in BLOCK as the very first statement
    block
        dimension a(3)
        dimension n(2)
        a = [1.0, 2.0, 3.0]
        n = [10, 20]
        if (any(a /= [1.0, 2.0, 3.0])) error stop 1
        if (any(n /= [10, 20])) error stop 2
    end block

    ! Local DIMENSION in BLOCK shadowing a host scalar
    a = 99.0
    block
        dimension a(2)
        a = [4.0, 5.0]
        if (any(a /= [4.0, 5.0])) error stop 3
    end block
    if (a /= 99.0) error stop 4

    ! Nested BLOCK inheriting default implicit typing
    block
        block
            dimension c(2)
            c = [6.0, 7.0]
            if (any(c /= [6.0, 7.0])) error stop 5
        end block
    end block

    call host_explicit_implicit()
    call host_implicit_none()
    print *, "ok"
contains

    subroutine host_explicit_implicit()
        implicit integer (a-h)
        implicit double precision (o-z)
        block
            dimension a(3)
            dimension x(2)
            a = [1, 2, 3]
            x = [1.5d0, 2.5d0]
            if (kind(x) /= kind(1.0d0)) error stop 6
            if (any(a /= [1, 2, 3])) error stop 7
            if (any(x /= [1.5d0, 2.5d0])) error stop 8
            block
                dimension b(2)
                b = [4, 5]
                if (any(b /= [4, 5])) error stop 9
            end block
        end block
    end subroutine host_explicit_implicit

    subroutine host_implicit_none()
        implicit none
        block
            dimension d(3)
            integer :: d
            d = [7, 8, 9]
            if (any(d /= [7, 8, 9])) error stop 10
        end block
    end subroutine host_implicit_none

end program block_38
