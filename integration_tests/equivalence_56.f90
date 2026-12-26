! The storage of an EQUIVALENCE set holds the initial values of all of its
! variables, whatever their types are, also when no variable of the set
! contains all the others.
module equivalence_56_mod
    implicit none
    integer :: mi(3)
    logical :: ml(3)
    equivalence (mi, ml)
    data mi /1, 0, 5/
    ! neither contains the other
    integer :: head(4)
    real :: tail(4)
    equivalence (head(3), tail(1))
    data head(1) /-5000000/, tail(2) /1.5/, tail(4) /-2.0/
    integer, parameter :: one_half(1) = transfer(1.5, [0])
end module

program equivalence_56
    use equivalence_56_mod
    implicit none
    if (any(mi /= [1, 0, 5])) error stop
    if (ml(2) .or. .not. ml(1)) error stop
    if (any(head /= [-5000000, 0, 0, one_half(1)])) error stop
    if (any(tail /= [0.0, 1.5, 0.0, -2.0])) error stop
    tail(1) = 1.5
    if (head(3) /= one_half(1)) error stop
    call logical_scalar(1)
    call logical_scalar(2)
    call signaling_nan(1)
    call signaling_nan(2)
    call integers_in_real_work_array(1)
    call integers_in_real_work_array(2)
    call real_after_integer()
    call late_data(1)
    call late_data(2)
    call past_the_end()
    call before_the_start()
    call characters_in_one_statement(1)
    call characters_in_one_statement(2)
    call characters_in_several_statements(1)
    call characters_in_several_statements(2)
    call three_characters()
    call null_characters()
    call zeros()
contains
    subroutine logical_scalar(call_number)
        integer, intent(in) :: call_number
        integer :: i
        logical :: l
        equivalence (i, l)
        data i /-1/
        if (i /= -call_number) error stop
        i = i - 1
    end subroutine

    ! The bits of -5000000 are a signaling NaN.
    subroutine signaling_nan(call_number)
        integer, intent(in) :: call_number
        integer :: i(3)
        real :: x(3)
        equivalence (i, x)
        data i /-5000000, 1, 2/
        if (any(i /= [-5000000, call_number, 2])) error stop
        i(2) = i(2) + 1
    end subroutine

    ! No integer variable contains the others.
    subroutine integers_in_real_work_array(call_number)
        integer, intent(in) :: call_number
        real :: work(100)
        integer :: iwork(50), k
        equivalence (iwork(1), work(1)), (k, work(60))
        data k /-6000000/, iwork(1) /12/, work(100) /2.5/
        if (k /= -6000000 .or. iwork(1) /= 11 + call_number) error stop
        if (work(100) /= 2.5 .or. work(99) /= 0.0) error stop
        iwork(1) = iwork(1) + 1
    end subroutine

    ! The bytes that i gave are not a value of type real or logical.
    subroutine real_after_integer()
        integer :: i(3)
        real :: x(3)
        logical :: l(3)
        equivalence (i, x, l)
        data i(1) /-5000000/
        data x(2) /1.5/
        data l(3) /.true./
        if (i(1) /= -5000000 .or. x(2) /= 1.5 .or. .not. l(3)) error stop
    end subroutine

    subroutine late_data(call_number)
        integer, intent(in) :: call_number
        integer :: i(2)
        real :: x(2)
        equivalence (i, x)
        if (i(1) /= -5000000 .or. i(2) /= call_number) error stop
        data i /-5000000, 1/
        i(2) = i(2) + 1
    end subroutine

    subroutine past_the_end()
        integer :: a(4), b(4), guard(4)
        equivalence (a(3), b(1))
        guard = 0
        b = [5, 6, 7, 8]
        if (any(a(3:4) /= [5, 6]) .or. any(b /= [5, 6, 7, 8])) error stop
        if (any(guard /= 0)) error stop
    end subroutine

    subroutine before_the_start()
        real(8) :: a(2)
        integer :: b(3), c
        equivalence (a(1), b(3)), (c, b(1))
        a = 1.5d0
        b(1:2) = [3, 4]
        if (c /= 3 .or. b(2) /= 4 .or. any(a /= 1.5d0)) error stop
    end subroutine

    ! The elements that DATA does not name do not change the other variable.
    subroutine characters_in_one_statement(call_number)
        integer, intent(in) :: call_number
        character(4) :: name(3)
        character(2) :: half(6)
        equivalence (name(1), half(1))
        data name(1) /'AbCd'/, half(3) /'Xy'/, half(4) /'Zw'/, name(3) /'last'/
        if (name(1) /= 'AbCd' .or. name(3) /= 'last') error stop
        if (call_number == 1) then
            if (name(2) /= 'XyZw') error stop
            if (any(half /= ['Ab', 'Cd', 'Xy', 'Zw', 'la', 'st'])) error stop
        else
            if (name(2) /= 'Xy12' .or. half(4) /= '12') error stop
        end if
        half(4) = '12'
    end subroutine

    subroutine characters_in_several_statements(call_number)
        integer, intent(in) :: call_number
        character(4) :: name(3)
        character(2) :: half(6)
        integer :: i
        equivalence (half, name)
        data (half(i), i = 3, 4) /2*'Xy'/
        data name(1) /' b'/, name(3) /'last'/
        if (name(1) /= ' b' .or. name(2) /= 'XyXy') error stop
        if (call_number == 1) then
            if (name(3) /= 'last') error stop
        else
            if (name(3) /= 'zast') error stop
        end if
        half(5)(1:1) = 'z'
    end subroutine

    subroutine three_characters()
        character(1) :: all(12)
        character(3) :: three(2)
        character(4) :: four
        character(2) :: two(2)
        equivalence (all(1), three(1)), (all(5), four), (all(9), two(1))
        data two(2) /'kl'/, three(1) /'abc'/, four(2:4) /'fgh'/, all(4) /'d'/, &
            four(1:1) /'e'/, two(1) /'i '/
        if (any(all /= ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', ' ', 'k', 'l'])) error stop
        if (three(2) /= 'def' .or. four /= 'efgh') error stop
    end subroutine

    ! A value that is equal to the default value of the other type is kept.
    subroutine null_characters()
        character(2) :: whole(3)
        character(1) :: part(6)
        character(1), parameter :: null = achar(0)
        equivalence (whole, part)
        data part(3) /null/, whole(1) /'ab'/, part(4) /' '/, whole(3) /'  '/
        if (part(3) /= null .or. part(4) /= ' ') error stop
        if (whole(1) /= 'ab' .or. whole(3) /= ' ') error stop
    end subroutine

    subroutine zeros()
        integer :: i(4)
        integer(2) :: half(8)
        real :: x(2)
        equivalence (i, half), (i(3), x)
        data i(1) /-1/, half(3) /0/, x(1) /0.0/, half(4) /7/, x(2) /2.0/
        if (i(1) /= -1 .or. half(3) /= 0 .or. half(4) /= 7) error stop
        if (i(3) /= 0 .or. x(2) /= 2.0) error stop
    end subroutine
end program
