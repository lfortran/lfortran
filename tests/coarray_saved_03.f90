module coarray_saved_03_a
integer, save :: c[*]
end module

module coarray_saved_03_b
use coarray_saved_03_a
integer :: b(300) = 1
end module

module coarray_saved_03_c
use coarray_saved_03_b
integer :: d(300) = 2
end module

module coarray_saved_03_other
integer :: o(300) = 3
end module
