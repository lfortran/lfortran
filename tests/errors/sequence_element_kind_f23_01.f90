! An array element actual argument sequence associated with an array dummy
! argument must have the dummy's type and kind. --std=f23 enables sequence
! association (#20718) but must not reinterpret integer(8) elements as
! integer(4) ones, as --legacy-array-sections does.
subroutine s(a)
    implicit none
    integer, intent(inout) :: a(2)
    a = 5
end subroutine s

program sequence_element_kind_f23_01
    implicit none
    interface
        subroutine s(a)
            integer, intent(inout) :: a(2)
        end subroutine s
    end interface
    integer(8) :: y(4)
    y = 0
    call s(y(2))
    print *, y
end program sequence_element_kind_f23_01
