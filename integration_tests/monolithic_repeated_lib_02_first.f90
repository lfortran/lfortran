integer function mrl02_first() result(r)
    use monolithic_repeated_lib_02_mod, only: mrl02_count
    implicit none
    integer, save :: j = 5
    integer :: x, y, i
    common /mrl02_common/ x, y
    i = mrl02_count()
    j = j + 1
    x = x + 1
    r = j
end function mrl02_first
