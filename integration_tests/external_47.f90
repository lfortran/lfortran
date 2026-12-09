! A host_only_object module using a runtime-initialized module alongside an
! unrelated global procedure: pass_unused_functions must keep the weak module's
! global initializer (#17288).
program external_47
    use external_47_local
    implicit none
    interface
        subroutine external_47_unrelated(x)
            integer, intent(out) :: x
        end subroutine
    end interface
    character(len=4) :: s
    integer :: x
    s = local_s()
    call external_47_unrelated(x)
    print *, s, x
    if (s /= "abcd") error stop 1
    if (x /= 5) error stop 2
end program
