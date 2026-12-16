program newunit_external_01
    implicit none
    interface
        subroutine open_it_i4(ok)
            logical, intent(out) :: ok
        end subroutine open_it_i4
        subroutine open_it_i8(ok)
            logical, intent(out) :: ok
        end subroutine open_it_i8
        subroutine open_it_again(ok)
            logical, intent(out) :: ok
        end subroutine open_it_again
    end interface
    logical :: ok1, ok2, ok3

    call open_it_i4(ok1)
    if (.not. ok1) error stop 1

    call open_it_i8(ok2)
    if (.not. ok2) error stop 2

    call open_it_again(ok3)
    if (.not. ok3) error stop 3
end program newunit_external_01
