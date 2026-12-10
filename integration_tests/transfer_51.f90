program transfer_51
   ! The result of transfer(source, mold) with an array mold holds as many
   ! mold elements as it takes to cover source, so an empty source gives an
   ! empty result. A source length of zero was not recognised as a known
   ! size, and the result fell back to 64 elements.
   implicit none
   character(len=*), parameter :: empty = ""

   if (size(transfer("", [1])) /= 0) error stop "empty literal, integer mold"
   if (size(transfer(empty, [1])) /= 0) error stop "empty parameter, integer mold"
   if (size(transfer("", [1_8])) /= 0) error stop "empty literal, integer(8) mold"

   ! Non-empty sources round up to whole mold elements.
   if (size(transfer("a", [1])) /= 1) error stop "one byte needs one element"
   if (size(transfer("abcd", [1])) /= 1) error stop "four bytes fit one element"
   if (size(transfer("abcde", [1])) /= 2) error stop "five bytes need two elements"

   print *, "ok"
end program transfer_51
