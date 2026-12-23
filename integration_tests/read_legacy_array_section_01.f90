! READ of a section of a dummy array with the last dimension 1, which
! --legacy-array-sections treats as assumed-size. The bounds of the section
! use a value that an earlier item of the statement reads.
module read_legacy_array_section_01_m
implicit none
contains
    subroutine read_vector(u, a)
        integer, intent(in) :: u
        integer, intent(inout) :: a(1)
        integer :: n
        n = 1
        read(u, '(9i2)') n, a(1:n)
    end subroutine
    subroutine read_columns(u, b)
        integer, intent(in) :: u
        integer, intent(inout) :: b(2,1)
        integer :: n
        n = 1
        read(u, '(9i2)') n, b(:,1:n)
    end subroutine
end module

program read_legacy_array_section_01
use read_legacy_array_section_01_m
implicit none
integer :: u, a(8)
open(newunit=u, status="scratch")
write(u, '(9i2)') 3, 1, 2, 3
write(u, '(9i2)') 2, 1, 2, 3, 4
rewind(u)
a = 0
call read_vector(u, a)
if (any(a /= [1, 2, 3, 0, 0, 0, 0, 0])) error stop
a = 0
call read_columns(u, a)
if (any(a /= [1, 2, 3, 4, 0, 0, 0, 0])) error stop
close(u)
end program
