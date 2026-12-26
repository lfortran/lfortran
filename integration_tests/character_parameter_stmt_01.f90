program character_parameter_stmt_01
! A PARAMETER statement pads or truncates its value to the length that an
! earlier type declaration gives the named constant.
implicit none
character(16) :: ver, versn
character(3) :: cut
character(4) :: arr(2)
character(*) :: star, stars(2)
character(6) :: trimmed
parameter (versn = " 4.1")
parameter (cut = "abcdef")
parameter (arr = ["ab", "cd"])
parameter (star = "hello")
parameter (stars = ["ab", "cd"])
parameter (trimmed = trim("ab  "))
character(16) :: line

ver = " 4.1"
if (ver /= versn) error stop
if (len(versn) /= 16) error stop
if (versn(5:16) /= " ") error stop
if (versn // "|" /= " 4.1            |") error stop
write(line, "(a)") versn
if (line /= " 4.1") error stop
if (len(cut) /= 3) error stop
if (cut // "|" /= "abc|") error stop
if (arr(1) // "|" /= "ab  |") error stop
if (arr(2) // "|" /= "cd  |") error stop
if (len(star) /= 5) error stop
if (star // "|" /= "hello|") error stop
if (len(stars) /= 2) error stop
if (stars(1) // stars(2) // "|" /= "abcd|") error stop
if (trimmed // "|" /= "ab    |") error stop
end program
