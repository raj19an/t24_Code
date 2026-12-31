* Version 2 25/05/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.LIMIT.ACCOUNT.OS
*
*     LIMIT ACCOUNT O/S (ENQ'S)
*     =========================
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.LIMIT
*
*=====MAIN CONTROL========================================================
*
      DIM LIMIT(LI.AUDIT.DATE.TIME) ; MATPARSE LIMIT FROM R.RECORD
      CALL LIMIT.GET.ACC.BALS(MAT LIMIT,'','',O.DATA)
      RETURN
   END

