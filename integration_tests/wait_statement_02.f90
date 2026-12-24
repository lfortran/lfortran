C     WAIT statement in fixed form, and WAIT as the name of an array
      PROGRAM WAIT02
      INTEGER IOS, K
      INTEGER WAIT(3)
      OPEN(10, STATUS='SCRATCH', ASYNCHRONOUS='YES')
      WAIT(2) = 5
      WAIT (3) = WAIT(2) + 1
      IF (WAIT(3) .NE. 6) ERROR STOP
      CALL WAITER(IOS)
      IF (IOS .NE. 0) ERROR STOP
      CLOSE(10)
      PRINT *, 'ok'
      END PROGRAM

      SUBROUTINE WAITER(IOS)
      INTEGER IOS, WAITED
      WAITED = 1
      IOS = 7
      WRITE(10, '(I3)', ASYNCHRONOUS='YES') WAITED
      WAIT(10)
      WAIT (UNIT = 10,
     &      IOSTAT = IOS)
      IF (WAITED .EQ. 1) WAIT(10, ERR=20)
      RETURN
   20 WAIT(10)
      ERROR STOP
      END SUBROUTINE
