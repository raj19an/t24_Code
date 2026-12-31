* Version 5 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE ENQ.GET.BAL
*----------------------------------------------------------------------
* This routine is used to find the opening balance to be used for
* display in the NOSTRO.FWD.BAL enquiry
*
* INCOMING PARAMETER  - O.DATA which is account no.
* OUTGOING PARAMETER  - O.DATA which is opening balance amount
*----------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
*
      Y.INP.DATA = O.DATA
      Y.OUT.DATA = ''
      CALL GET.ENQ.BALANCE(Y.INP.DATA,"",Y.OUT.DATA)
      O.DATA = Y.OUT.DATA
      RETURN
   END

