module associate_78_data
    implicit none
    type :: t
        integer :: n = 1
        integer :: c(4) = [1, 2, 3, 4]
    end type
    type, extends(t) :: e
        integer :: q = 5
    end type
    integer :: i = 3
    integer :: a(4) = [10, 20, 30, 40]
    integer :: grid(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    integer, target :: tgt(4) = [1, 2, 3, 4]
    integer, pointer :: ptr(:) => null()
    integer, allocatable :: al(:)
    character(4) :: str = "abcd"
    character(3) :: names(3) = ["abc", "def", "ghi"]
    character(:), allocatable :: text
    type(t) :: s
    type(t) :: sa(3)
    class(t), allocatable :: poly
    class(*), allocatable :: any_value
end module
