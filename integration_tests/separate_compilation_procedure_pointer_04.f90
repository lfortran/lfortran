program separate_compilation_procedure_pointer_04
    use separate_compilation_procedure_pointer_04a_mod, only: tool_t
    implicit none
    type(tool_t) :: tool
    integer :: value

    value = 0
    call tool%run(value)
    if (value /= 42) error stop
end program
