integer function mrl02_second() result(r)
    use monolithic_repeated_lib_02_mod, only: mrl02_count
    implicit none
    interface
        integer function mrl02_first()
        end function mrl02_first
    end interface
    integer :: x, y, i
    common /mrl02_common/ x, y
    i = mrl02_count()
    x = x + 10
    r = mrl02_first()
end function mrl02_second
