module string_array_param_len_01_m1
    implicit none
    character(9), parameter :: keys(2) = [character(9) :: "isometric", "front"]
end module string_array_param_len_01_m1

module string_array_param_len_01_m2
    use string_array_param_len_01_m1, only: keys
    implicit none
contains
    subroutine check_wider()
        character(14), parameter :: presets(*) = [character(14) :: keys, "normal_to_grid"]
        if (size(presets) /= 3) error stop
        if (len(presets) /= 14) error stop
        if (presets(1) /= "isometric     ") error stop
        if (presets(2) /= "front         ") error stop
        if (presets(3) /= "normal_to_grid") error stop
    end subroutine check_wider

    subroutine check_narrower()
        character(5), parameter :: short_keys(*) = [character(5) :: keys, "extra"]
        if (size(short_keys) /= 3) error stop
        if (len(short_keys) /= 5) error stop
        if (short_keys(1) /= "isome") error stop
        if (short_keys(2) /= "front") error stop
        if (short_keys(3) /= "extra") error stop
    end subroutine check_narrower

    subroutine check_reshape()
        character(12), parameter :: mat(2, 1) = reshape(keys, [2, 1])
        if (len(mat) /= 12) error stop
        if (mat(1, 1) /= "isometric   ") error stop
        if (mat(2, 1) /= "front       ") error stop
    end subroutine check_reshape

    subroutine check_original(idx)
        integer, intent(in) :: idx
        if (len(keys) /= 9) error stop
        if (len(keys(idx)) /= 9) error stop
        if (keys(1) /= "isometric") error stop
        if (keys(2) /= "front    ") error stop
        if (trim(keys(idx)) /= "isometric") error stop
    end subroutine check_original
end module string_array_param_len_01_m2

program string_array_param_len_01
    use string_array_param_len_01_m2, only: check_wider, check_narrower, check_reshape, check_original
    implicit none
    call check_wider()
    call check_narrower()
    call check_reshape()
    call check_original(1)
    print *, "ok"
end program string_array_param_len_01
