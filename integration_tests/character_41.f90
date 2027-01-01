c     The comma after the length selector of character*len, in fixed
c     form, with a space before it (issue #18909, from NWChem).
      subroutine s(altloc, chain)
      character*1 ,altloc,chain
      altloc = 'a'
      chain = 'b'
      if (altloc == 'a') chain = 'c'
      end

      program character_41
      character*1 ,a,b
      character*3, c
      call s(a, b)
      if (a /= 'a') error stop
      if (b /= 'c') error stop
      c = 'xyzw'
      if (c /= 'xyz') error stop
      print *, a, b, c
      end
