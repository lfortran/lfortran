! The BLOCK DATA is in the file of a procedure that is called, because with
! --separate-compilation LLD does not extract an archive member that only
! initializes a common block (#21423).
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

block data mrl02_data
    implicit none
    integer :: x, y
    common /mrl02_common/ x, y
    data x, y /1, 2/
end block data mrl02_data
