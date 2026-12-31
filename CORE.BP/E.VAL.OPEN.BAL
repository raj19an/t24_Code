* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.VAL.OPEN.BAL
*----------------------------------------------------------------------
* This routine is used to get the opening balance to be used for
* display in the VAL.STMT.ENT.BOOK enquiry
*
* INCOMING PARAMETER  - Y.INP.DATA which is opening bal.
* OUTGOING PARAMETER  - O.DATA which is opening balance amount
*----------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
      COM /VSTMT/ YACCT.NO, YSTART.DATE, YEND.DATE, YOPEN.BAL
*
      Y.INP.DATA = YOPEN.BAL
      O.DATA = Y.INP.DATA
      RETURN
*
   END

