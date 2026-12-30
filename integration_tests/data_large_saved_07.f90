! NAMELIST input and output of large DATA arrays use the names in the source.
module data_large_saved_07_m
    implicit none
contains
    subroutine module_read(r)
        integer, intent(out) :: r
        integer :: arr(300000)
        character(40) :: buf(3)
        namelist /g/ arr
        data arr /300000*6/
        buf = [character(40) :: '&g', ' arr(3) = 9', '/']
        read(buf, nml=g)
        r = arr(3) + arr(2)
    end subroutine
end module

subroutine external_write(ok)
    implicit none
    logical, intent(out) :: ok
    integer :: arr(300000), u, ios
    character(200) :: line
    namelist /g/ arr
    data arr /300000*6/
    ok = .false.
    open(newunit=u, status='scratch', delim='none')
    write(u, nml=g)
    rewind(u)
    do
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) exit
        line = adjustl(line)
        if (line(1:3) == 'ARR' .or. line(1:3) == 'arr') ok = .true.
    end do
    arr = 0
    rewind(u)
    read(u, nml=g)
    ok = ok .and. all(arr == 6)
    close(u)
end subroutine

program data_large_saved_07
    use data_large_saved_07_m
    implicit none
    interface
        subroutine external_write(ok)
            logical, intent(out) :: ok
        end subroutine
    end interface
    integer :: r
    logical :: ok
    call module_read(r)
    if (r /= 15) error stop 1
    call internal_read(r)
    if (r /= 13) error stop 2
    call external_write(ok)
    if (.not. ok) error stop 3
contains
    subroutine internal_read(r)
        integer, intent(out) :: r
        integer :: arr(300000)
        character(40) :: buf(3)
        namelist /g/ arr
        data arr /300000*5/
        buf = [character(40) :: '&g', ' arr(3) = 8', '/']
        read(buf, nml=g)
        r = arr(3) + arr(2)
    end subroutine
end program
