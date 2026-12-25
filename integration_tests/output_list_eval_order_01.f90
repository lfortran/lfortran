! The items of an output list are evaluated in the order they appear, also
! when a later implied-do loop or array constructor is evaluated into a
! temporary before the statement (#22056).
module output_list_eval_order_01_m
    implicit none
    integer :: calls = 0
    integer :: order(8) = 0
    integer :: n_order = 0
contains
    integer function next()
        calls = calls + 1
        next = calls
    end function

    integer function tagged(tag)
        integer, intent(in) :: tag
        calls = calls + 1
        n_order = n_order + 1
        order(n_order) = tag
        tagged = calls
    end function

    subroutine reset()
        calls = 0
        order = 0
        n_order = 0
    end subroutine
end module

program output_list_eval_order_01
    use output_list_eval_order_01_m
    implicit none
    integer :: i, n, u, values(3)
    character(40) :: line

    n = 2
    call reset()
    write(line, '(4i3)') next(), (next(), i=1, n)
    if (line(1:9) /= '  1  2  3') error stop
    if (calls /= 3) error stop

    write(line, '(4i3)') next(), [next(), next()]
    if (line(1:9) /= '  4  5  6') error stop
    if (calls /= 6) error stop

    call reset()
    print '(4i3)', tagged(1), (tagged(2), i=1, n)
    if (calls /= 3 .or. n_order /= 3) error stop
    if (order(1) /= 1 .or. order(2) /= 2 .or. order(3) /= 2) error stop

    call reset()
    print '(4i3)', tagged(1), [tagged(2), tagged(3)]
    if (calls /= 3 .or. n_order /= 3) error stop
    if (order(1) /= 1 .or. order(2) /= 2 .or. order(3) /= 3) error stop

    call reset()
    open(newunit=u, status='scratch', form='unformatted')
    write(u) next(), (next(), i=1, n)
    rewind(u)
    read(u) values
    close(u)
    if (values(1) /= 1 .or. values(2) /= 2 .or. values(3) /= 3) error stop
    if (calls /= 3) error stop
end program
