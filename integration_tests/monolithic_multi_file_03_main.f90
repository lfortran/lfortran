program monolithic_multi_file_03
    use mmf03_mod, only: sm1_val
    implicit none
    interface
        subroutine mmf03_ext(x, r)
            integer, intent(in) :: x
            integer, intent(out) :: r
        end subroutine mmf03_ext
    end interface
    integer :: r1, r2

    r1 = sm1_val(5)
    call mmf03_ext(5, r2)
    if (r1 /= 17) error stop
    if (r2 /= 22) error stop
    print *, "ok"
end program monolithic_multi_file_03
