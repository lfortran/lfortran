module mmf04_mod
    use iso_c_binding, only: c_int
    implicit none
    private
    public :: label, tags, base_arr, elem_ptr, big_arr, gc, make_vec

    character(len=5) :: label = "hello"
    character(len=4) :: tags(2) = ["ab  ", "cd  "]
    integer, target, save :: base_arr(4) = [1, 2, 3, 4]
    integer, pointer :: elem_ptr => base_arr(2)
    integer :: big_arr(100000) = 7
    integer(c_int), bind(c, name="mmf04_gc") :: gc = 42_c_int
contains
    pure integer function priv_len(n) result(k)
        integer, intent(in) :: n
        k = n + 1
    end function priv_len

    function make_vec(n) result(v)
        integer, intent(in) :: n
        integer :: v(priv_len(n))
        v = n
    end function make_vec
end module mmf04_mod
