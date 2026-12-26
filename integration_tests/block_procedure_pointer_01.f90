! A procedure pointer of a BLOCK with a null() initializer has the SAVE attribute:
! it keeps its association when the BLOCK is executed again.
! Not a gfortran test: gfortran 15, which CI uses on Linux, makes the pointer an
! undefined external symbol and does not link the program. gfortran 16 does.
module block_procedure_pointer_01_mod
    implicit none
    abstract interface
        integer function func(i)
            integer, intent(in) :: i
        end function
    end interface
contains
    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function
end module

program block_procedure_pointer_01
    use block_procedure_pointer_01_mod
    implicit none
    integer :: i
    do i = 1, 3
        block
            procedure(func), pointer :: pf => null()
            if (i == 1) then
                if (associated(pf)) error stop
                pf => twice
            else
                if (.not. associated(pf, twice)) error stop
                if (pf(i) /= 2*i) error stop
            end if
        end block
    end do
end program
