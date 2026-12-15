! External procedures with len PDT dummies need an explicit interface
! (15.4.2.2): an interface block in the main program uses IMPORT to access
! the module type, for an external subroutine with an assumed-len dummy and
! an external function whose result len comes from an integer dummy.
module pdt_len_35_m
    implicit none
    type :: tape(n)
        integer, len :: n
        character(len=n) :: label
        integer :: cells(n)
    end type
end module

subroutine pdt_len_35_clear(t, ch)
    use pdt_len_35_m, only: tape
    implicit none
    type(tape(*)), intent(inout) :: t
    character, intent(in) :: ch
    t%label = repeat(ch, t%n)
    t%cells = t%n
end subroutine

function pdt_len_35_make(m) result(t)
    use pdt_len_35_m, only: tape
    implicit none
    integer, intent(in) :: m
    type(tape(m)) :: t
    integer :: i
    t%label = repeat("#", m)
    t%cells = [(i, i = 1, m)]
end function

program pdt_len_35
    use pdt_len_35_m, only: tape
    implicit none

    interface
        subroutine pdt_len_35_clear(t, ch)
            import :: tape
            implicit none
            type(tape(*)), intent(inout) :: t
            character, intent(in) :: ch
        end subroutine

        function pdt_len_35_make(m) result(t)
            import :: tape
            implicit none
            integer, intent(in) :: m
            type(tape(m)) :: t
        end function
    end interface

    type(tape(3)) :: a
    type(tape(:)), allocatable :: b

    call pdt_len_35_clear(a, "x")
    if (a%label /= "xxx" .or. any(a%cells /= 3)) error stop "clear(a)"
    allocate(tape(5 + command_argument_count()) :: b)
    call pdt_len_35_clear(b, "y")
    if (b%label /= "yyyyy" .or. any(b%cells /= 5)) error stop "clear(b)"
    a = pdt_len_35_make(3)
    if (a%label /= "###" .or. any(a%cells /= [1, 2, 3])) error stop "a = make(3)"
    associate (c => pdt_len_35_make(4 + command_argument_count()))
        if (c%n /= 4 .or. c%cells(4) /= 4) error stop "make(4)"
    end associate
    print *, "ok"
end program
