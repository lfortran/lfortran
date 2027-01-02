! An array of the host does not hide the INTRINSIC statement in a BLOCK that
! does not import the array (F2018 8.8), see #15648.
! GFortran 15.3 does not support IMPORT in a BLOCK. GFortran 16.2 reports an
! error for a reference to a name of the host that the BLOCK does not import.
program explicit_intrinsic_04
    implicit none
    intrinsic :: abs
    call s()
    print *, "ok"

contains

    subroutine s()
        integer :: abs(3), i
        abs = [10, 20, 30]
        block
            import, none
            if (abs(2) /= 2) error stop 1
            block
                if (abs(2) /= 2) error stop 2
            end block
        end block
        block
            import, only: i
            i = abs(2)
            if (i /= 2) error stop 3
        end block
        block
            import, only: abs
            if (abs(2) /= 20) error stop 4
        end block
        block
            import :: i
            if (abs(2) /= 20) error stop 5
        end block
        block
            import, none
            integer :: abs(2)
            abs = [5, 6]
            if (abs(2) /= 6) error stop 6
        end block
    end subroutine

end program
