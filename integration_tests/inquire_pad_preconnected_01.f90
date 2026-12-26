program inquire_pad_preconnected_01
! PAD= of INQUIRE for units that have a connection but no name (preconnected
! and scratch units), a named file, and a unit without a connection
use, intrinsic :: iso_fortran_env, only: input_unit, output_unit, error_unit
implicit none
integer, parameter :: units(3) = [input_unit, output_unit, error_unit]
character(len=*), parameter :: file_name = "inquire_pad_preconnected_01.txt"
character(len=12) :: form, blank, delim, pad
logical :: opened
integer :: i, u

do i = 1, size(units)
    inquire(unit=units(i), opened=opened, form=form, blank=blank, delim=delim, pad=pad)
    if (.not. opened) error stop
    if (form /= "FORMATTED") error stop
    if (blank /= "NULL") error stop
    if (delim /= "NONE") error stop
    if (pad /= "YES") error stop
end do

open(newunit=u, status="scratch")
inquire(unit=u, pad=pad)
if (pad /= "YES") error stop
close(u)
inquire(unit=u, pad=pad)
if (pad /= "UNDEFINED") error stop

open(newunit=u, status="scratch", pad="no")
inquire(unit=u, pad=pad)
if (pad /= "NO") error stop
close(u)

open(newunit=u, status="scratch", form="unformatted")
inquire(unit=u, pad=pad, form=form)
if (pad /= "UNDEFINED") error stop
if (form /= "UNFORMATTED") error stop
close(u)

open(newunit=u, file=file_name, status="replace", pad="no")
inquire(unit=u, pad=pad)
if (pad /= "NO") error stop
inquire(file=file_name, pad=pad)
if (pad /= "NO") error stop
close(u, status="delete")

print "(a)", "ok"
end program
