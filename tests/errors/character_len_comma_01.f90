! A comma after the type, without `::`, is allowed only after a
! `CHARACTER*len` length selector (F2023 R723).
program character_len_comma_01
    integer, x
    character(10), y
end program
