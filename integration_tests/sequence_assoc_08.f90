! Two elements of three characters are too few for two elements of six
program sequence_assoc_08
    implicit none
    character(len=3), allocatable :: three(:)
    allocate(three(2))
    three = "abc"
    call longer(three, 2)
contains
    subroutine longer(a, n)
        integer, intent(in) :: n
        character(len=6), intent(in) :: a(n)
        print *, len(a), size(a)
    end subroutine
end program
