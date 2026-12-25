      program fixed_form_function_byte_01
c     The type prefix BYTE of a function (an extension, like INTEGER*1)
      implicit none
      byte half, total, k, low, spaced
      external half, total, spaced
      byte bytes(3), byte1
      if (half(9) /= 4) error stop 1
      k = 100
      if (half(int(k)) /= 50) error stop 2
      bytes = 3
      byte1 = 2
      if (total(bytes, 3) + byte1 /= 11) error stop 3
      if (low() /= -128) error stop 4
      if (kind(half(1)) /= 1 .or. kind(inner(1)) /= 1) error stop 5
      if (inner(127) /= -127) error stop 6
      if (fact(5) /= 120) error stop 7
      if (spaced(3, 4) /= 7) error stop 8
      print *, half(9), total(bytes, 3), low(), inner(1), fact(4)
      contains
      byte function inner(i)
      integer, intent(in) :: i
      inner = int(-i, 1)
      end function inner
      recursive byte function fact(i) result(r)
      integer, intent(in) :: i
      r = 1
      if (i > 1) r = int(i*fact(i - 1), 1)
      end function fact
      end

      BYTE FUNCTION HALF(I)
      INTEGER I
      HALF = INT(I/2, 1)
      END

      BYTEFUNCTION TOTAL(B, N)
      INTEGER N, I
      BYTE B(N)
      TOTAL = 0
      DO 10 I = 1, N
   10 TOTAL = TOTAL + B(I)
      END

      byte function low()
      low = int(-128, 1)
      return
      end function

      by te fun
c     A comment between the lines of a header
     1ction spaced(i,
     2 j) ! the header ends here
      integer i, j
      spaced = int(i + j, 1)
      end
