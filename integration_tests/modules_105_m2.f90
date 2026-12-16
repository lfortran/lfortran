module modules_105_m2
    use modules_105_m1, only: buf_t
    implicit none
    type :: parser_t
        type(buf_t) :: buf
    end type parser_t
end module modules_105_m2
