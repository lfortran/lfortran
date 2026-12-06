module optional_21_mod
    implicit none
contains
    function f(t, output_times, frequency_window) result(y)
        integer, intent(in), optional :: t
        integer, allocatable, intent(out), optional :: output_times
        integer, intent(in), optional :: frequency_window
        integer :: y
        y = 1
        if (present(t)) y = y + t
        if (present(frequency_window)) y = y + frequency_window
        if (present(output_times)) output_times = y
    end function
end module

program optional_21
    use optional_21_mod, only: f
    implicit none
    integer, allocatable :: fw
    if (f(frequency_window=fw) /= 1) error stop 1
    allocate(fw)
    fw = 5
    if (f(frequency_window=fw) /= 6) error stop 2
    print *, "ok"
end program
