! Implicitly typed local entities with the name of a BLOCK DATA unit (#21806)

subroutine as_variable(x)
    tables = 3.0
    x = tables + 1.0
end subroutine

subroutine as_statement_function(x)
    tables(k) = k + 1
    x = tables(4)
end subroutine

subroutine as_namelist_object(x)
    character(len=20) :: line
    namelist /input/ tables
    line = "&input tables=2.5 /"
    read(line, nml=input)
    x = tables
end subroutine

subroutine as_constant(x)
    parameter (tables = 6.0)
    x = tables
end subroutine

block data tables
    common /numbers/ a, b
    data a, b /1.0, 2.0/
end block data

subroutine as_later_constant(x)
    parameter (tables = 7.0)
    x = tables
end subroutine

program block_data_name_01
    implicit none
    real :: x, a, b
    common /numbers/ a, b
    external :: tables
    call as_variable(x)
    if (abs(x - 4.0) > 1e-6) error stop 1
    call as_statement_function(x)
    if (abs(x - 5.0) > 1e-6) error stop 2
    call as_namelist_object(x)
    if (abs(x - 2.5) > 1e-6) error stop 3
    call as_constant(x)
    if (abs(x - 6.0) > 1e-6) error stop 5
    call as_later_constant(x)
    if (abs(x - 7.0) > 1e-6) error stop 6
    if (abs(a - 1.0) > 1e-6 .or. abs(b - 2.0) > 1e-6) error stop 4
end program
