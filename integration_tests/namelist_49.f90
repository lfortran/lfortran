module namelist_49_mod
    implicit none
    integer :: mod_val = 0
contains
    subroutine read_nl(arr)
        integer, intent(inout) :: arr(:)
        integer :: loc_val
        character(len=16) :: loc_str
        namelist /my_nl/ mod_val, loc_val, loc_str
        character(len=128) :: buf
        loc_val = 0
        loc_str = ''
        buf = "&my_nl mod_val=7, loc_val=42, loc_str='hello' /"
        read(buf, nml=my_nl)
        arr(1) = loc_val
        if (trim(loc_str) /= 'hello') error stop
    end subroutine read_nl
end module namelist_49_mod

program namelist_49
    use namelist_49_mod
    implicit none
    integer :: a(2)
    a = 0
    call read_nl(a)
    print *, mod_val, a(1)
    if (mod_val /= 7 .or. a(1) /= 42) error stop
end program namelist_49
