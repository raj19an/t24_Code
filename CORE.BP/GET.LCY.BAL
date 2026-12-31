*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE GET.LCY.BAL(RESULT, YCCY, CCY.AMT)
*_____________________________________________________________________________
*
* This routine will return lcy amount of the given currency amount.
*
* Incoming:
* YCCY - Currency code (Ex, GBP, CHF, etc)
* CCY.AMT - foreign currency amount.
*
* Outgoing:
* RESULT - Local amount.
*_____________________________________________________________________________
*
$INSERT I_COMMON
$INSERT I_EQUATE

      IF YCCY EQ LCCY THEN
         RESULT = CCY.AMT
      END ELSE
         LCY.AMT = ''
         CALL MIDDLE.RATE.CONV.CHECK(CCY.AMT, YCCY, '', '', LCY.AMT, '', '')
         RESULT = LCY.AMT
      END

      RETURN

   END
