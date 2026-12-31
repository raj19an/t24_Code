* Version 1 13/04/00  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GC.DIAGNOSTIC.COB(ID)
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
*
*-----------------------------------------------------------------------------
* Modification History:
*
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.EB.GC.DIAGNOSTIC
$INSERT I_EB.GC.DIAGNOSTIC.COB.COMMON
*-----------------------------------------------------------------------------
* Perform the transaction/contract processing in this routine. All files & standard
* variables should be setup in XX.EOD.LOAD and passed using the named common I_XX.EOD.COMMON

      R.EB.GC.DIAGNOSTIC = ''
      YERR = ''
      CALL F.READ(FN.EB.GC.DIAGNOSTIC,ID,R.EB.GC.DIAGNOSTIC,F.EB.GC.DIAGNOSTIC,YERR)

      IF NOT(YERR) AND R.EB.GC.DIAGNOSTIC<EB.GCD.DEATH.DATE> < TODAY THEN
         CALL F.DELETE(FN.EB.GC.DIAGNOSTIC,ID)
      END

      RETURN
   END
