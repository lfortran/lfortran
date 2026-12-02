program modules_96
    ! A module compiled on its own holds only its own procedures, not the
    ! intrinsics called by the procedures of the modules it uses (#19638).
    use modules_96_m1, only: shout, count_nonblank, trace_of_square
    use modules_96_m2, only: welcome
    use modules_96_m3, only: quadruple
    implicit none
    real :: a(2, 2)
    if (quadruple(5) /= 20) error stop
    if (welcome("world  ") /= "Hello, world!") error stop
    if (shout("  hi  ") /= "hi!!") error stop
    if (count_nonblank("abc   ") /= 3) error stop
    a = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    if (abs(trace_of_square(a) - 29.0) > 1e-5) error stop
    print *, "ok"
end program
