* Version 10 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.AM.MOD
*========================================================================
* Mathematical MOD function
* in  : O.DATA dividend and the divisor expression separate by '*'
* out : O.DATA returns result of MOD function either "0"
*
*     Author : PID
*     Date   : 08/07/2002
*========================================================================
*
*========================================================================
$INSERT I_EQUATE
$INSERT I_COMMON
$INSERT I_ENQUIRY.COMMON

*========================================================================
* Main controlling section
*========================================================================
*
      YDIVIDEND = FIELD(O.DATA,'*',1)
      YDIVISOR = FIELD(O.DATA,'*',2)

      IF NUM(YDIVIDEND) AND NUM(YDIVISOR) THEN
         O.DATA = MOD(YDIVIDEND,YDIVISOR)
      END ELSE
         O.DATA = '0'
      END

      RETURN

   END
