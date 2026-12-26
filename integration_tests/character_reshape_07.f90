module character_reshape_07_mod
implicit none
contains

function copy(a) result(r)
    character(*), intent(in) :: a(:,:)
    character(len(a)) :: r(size(a, 1), size(a, 2))
    r = a
end function

! The length of the function result depends on the `reshape`
subroutine allocate_source(n)
    integer, intent(in) :: n
    character(n) :: c(4)
    character(:), allocatable :: q(:,:)
    c = ["aa", "bb", "cc", "dd"]
    allocate(q, source=copy(reshape(c, [2, 2], order=[2, 1])))
    if (len(q) /= 2) error stop 41
    if (any(shape(q) /= [2, 2])) error stop 42
    if (any(q(:,1) /= ["aa", "cc"])) error stop 43
    if (any(q(:,2) /= ["bb", "dd"])) error stop 44
end subroutine

end module

program character_reshape_07
use character_reshape_07_mod
implicit none
call allocate_source(2)
end program
