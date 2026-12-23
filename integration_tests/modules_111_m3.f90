module modules_111_m3
    use modules_111_m1, only: kernel, nested_kernel
    use modules_111_m2, only: double_it, triple_it
    implicit none
    procedure(kernel), pointer :: mod_p => null()
    procedure(nested_kernel), pointer :: mod_nested_p => null()
contains
    subroutine init(p, np)
        procedure(kernel), pointer, intent(out) :: p
        procedure(nested_kernel), pointer, intent(out) :: np
        p => double_it
        np => triple_it
        mod_p => double_it
        mod_nested_p => triple_it
    end subroutine init
end module modules_111_m3
