program monolithic_multi_file_01
    implicit none
    interface
        subroutine mmf01_ext_update(delta)
            integer, intent(in) :: delta
        end subroutine mmf01_ext_update
        subroutine mmf01_ext_read(out_val)
            integer, intent(out) :: out_val
        end subroutine mmf01_ext_read
    end interface
    integer :: v

    call mmf01_ext_update(4)
    call mmf01_ext_read(v)
    if (v /= 26) error stop
    print *, "ok"
end program monolithic_multi_file_01
