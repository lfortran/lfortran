program print_unit_6_file_01
    ! PRINT writes to unit 6, also after an OPEN statement connects it to a file
    use, intrinsic :: iso_fortran_env, only: output_unit
    implicit none

    character(*), parameter :: file = "print_unit_6_file_01.txt"
    character(*), parameter :: expected(8) = [character(16) :: "first", "second 2", &
        "third", "", "open record", "4.50", "sixth", "after a rewind"]
    character(16) :: line
    integer :: unit, i, status

    open(unit=output_unit, file=file, form="formatted", status="replace")
    write(output_unit, "(a)") "first"
    print "(a,i2)", "second", 2
    write(*, "(a)") "third"
    print *
    write(output_unit, "(a)", advance="no") "open "
    print "(a)", "record"
    print "(f4.2)", 4.5
    call show("sixth")
    close(output_unit)

    open(newunit=unit, file=file, status="old", action="read")
    do i = 1, 7
        read(unit, "(a)") line
        if (adjustl(line) /= expected(i)) error stop 1
    end do
    read(unit, "(a)", iostat=status) line
    if (.not. is_iostat_end(status)) error stop 2
    close(unit)

    ! A PRINT after REWIND replaces the contents
    open(unit=output_unit, file=file, form="formatted", status="old")
    rewind(output_unit)
    print "(a)", "after a rewind"
    close(output_unit)

    open(newunit=unit, file=file, status="old", action="read")
    read(unit, "(a)") line
    if (line /= expected(8)) error stop 3
    read(unit, "(a)", iostat=status) line
    if (.not. is_iostat_end(status)) error stop 4
    close(unit, status="delete")

contains

    subroutine show(text)
        character(*), intent(in) :: text
        print *, text
    end subroutine

end program
