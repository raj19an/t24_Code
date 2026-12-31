* Version 1 13/04/00  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>-4</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GC.CONSTRAINTS.COB(ID)
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
*
*-----------------------------------------------------------------------------
* Modification History:
*
* 26/09/05 - BG_100009448
*            Constraints with no last valid date should not be removed.
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_EB.GC.CONSTRAINTS.COB.COMMON
$INSERT I_F.EB.GC.CONSTRAINTS
*-----------------------------------------------------------------------------
* Perform the transaction/contract processing in this routine. All files & standard
* variables should be setup in XX.EOD.LOAD and passed using the named common I_XX.EOD.COMMON

      CALL F.READ(FN.EB.GC.CONSTRAINTS,ID,R.EB.GC.CONST,F.EB.GC.CONSTRAINTS,ER)
*
      LAST.VALID.DATE = R.EB.GC.CONST<EB.GCC.LAST.VALID.DATE>          ; * BG_100009448 S
      IF LAST.VALID.DATE AND LAST.VALID.DATE < TODAY THEN    ; * BG_100009448 E
         DIM R.DIM.CONST(C$SYSDIM)
         MATPARSE R.DIM.CONST FROM R.EB.GC.CONST
*Write record to history file
         CALL EB.HIST.REC.WRITE(FN.EB.GC.CONSTRAINTS,ID,MAT R.DIM.CONST,C$SYSDIM)
*Delete record from live file
         CALL F.DELETE(FN.EB.GC.CONSTRAINTS,ID)
      END

      RETURN
   END
