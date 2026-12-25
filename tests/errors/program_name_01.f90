! The name of the main program cannot be used for anything else inside of it
program program_name_01
    program_name_01 = 3  ! {Error} cannot use a 'Program' as a variable
    call s
    call s2
contains
    subroutine internal
        program_name_01 = 4  ! {Error} cannot use a 'Program' as a variable
        call program_name_01  ! {Error} Symbol type not supported
    end subroutine
end program

! In other program units it is no procedure, even without an explicit interface
subroutine s
    call program_name_01  ! {Error} 'program_name_01' is the main program and cannot be referenced as a procedure
end subroutine

subroutine s2
    y = program_name_01(3.0)  ! {Error} 'program_name_01' is the main program and cannot be referenced as a procedure
    print *, y
end subroutine

subroutine s3
    external program_name_01  ! {Error} 'program_name_01' is the main program and cannot be referenced as a procedure
    call t(program_name_01)
end subroutine

subroutine t(f)
    external f
    call f
end subroutine
