! A subroutine with a derived type dummy argument that declares a derived type
module gpu_local_type_01_m
    implicit none
    type :: t
        integer :: n = 1
    end type
contains
    subroutine add(x, r)
        type(t), intent(inout) :: x
        integer, intent(inout) :: r(:)
        type :: loc
            integer :: s = 2
        end type
        type(loc) :: l
        integer :: i, s
        l%s = l%s + x%n
        s = l%s
        do concurrent (i = 1:size(r))
            r(i) = r(i) + s
        end do
        x%n = l%s
    end subroutine
end module

program gpu_local_type_01
    use gpu_local_type_01_m
    implicit none
    type(t) :: x
    integer :: r(4)
    r = [1, 2, 3, 4]
    call add(x, r)
    if (any(r /= [4, 5, 6, 7])) error stop 1
    if (x%n /= 3) error stop 2
end program
