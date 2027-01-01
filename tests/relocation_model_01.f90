module relocation_model_01_mod
    implicit none
    integer :: counter = 0
contains
    subroutine increment()
        counter = counter + 1
    end subroutine increment
end module relocation_model_01_mod

program relocation_model_01
    use relocation_model_01_mod, only: counter, increment
    implicit none
    call increment()
    if (counter /= 1) error stop
end program relocation_model_01
