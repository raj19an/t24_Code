*-----------------------------------------------------------------------------
* <Rating>567</Rating>
*-----------------------------------------------------------------------------
* Version 9 02/06/00  GLOBUS Release No. 200508 30/06/05
* Version 11.2.LU released on 12/08/91
*
*           AUTHOR    : CHANDRA
*           DATE      : 13 MAR 1987
*
*
*-----------------------------------------------------------------------
      SUBROUTINE PM.CONTROL.FX
*-----------------------------------------------------------------------
*
*This subroutine is the control module for ACTIVITY and POSITION
*update for FX application.
*This routine is called by FX program.
*This routine in turn calls other subroutines to do the processing for
*position updates
*
* 12/09/95 PIF GB9500719
*          Correction of Setting of No.Of.Rows for an Option Deal
*          First attempt in June not correct.
*
$INSERT I_COMMON
$INSERT I_PM.COMMON
$INSERT I_EQUATE
*$INSERT I_F.FOREIGN.EXCHANGE
$INSERT I_F.FOREX
$INSERT I_F.PM.PARAMETER
*----------------------------------------------------------------------
* MAIN SECTION
*----------------------------------------------------------------------
*
      GOSUB INIT.RTN
      IF ETEXT THEN GOTO RETURN.TO.CALLER
      GOSUB MAIN.RTN
RETURN.TO.CALLER:                        ; * Exit from the subroutine
      RETURN
*
*---------------------------------------------------------------------
INIT.RTN:
*----------------------------------------------------------------------
*
      START.ROW=0
      RETURN.CODE=0
      READ.CODE=''
      DEAL.ID=''
      TRAN.PROC.CODE=''
      TRAN.PROC.DETAIL=''
      ACTION=''
      RET.CODE = ""
      NO.OF.ROWS = PM.PARAM.REC<PM.PP.FX.ROW>
      NO.OF.COLS = PM.PARAM.REC<PM.PP.COL>
      END.ROW=0
*PIF GB9500719 change for Optiondeals
      IF R.NEW(FX.SWAP.REF.NO) = '' THEN
         DEAL.ID=ID.NEW
      END ELSE
         DEAL.ID=R.NEW(FX.SWAP.REF.NO)
         NO.OF.ROWS=NO.OF.ROWS*(COUNT(DEAL.ID,VM)+(DEAL.ID <> ''))
      END
      IF R.NEW(FX.OPTION.DATE) THEN
         NO.OF.ROWS = NO.OF.ROWS * 10
      END
* End of chnage for GB9500719
      REC.STATUS=R.NEW(FX.RECORD.STATUS)
      SORT.MATCH.FLAG=2
      RETURN
*
*----------------------------------------------------------------------
MAIN.RTN:
*----------------------------------------------------------------------
      CALL PM.DETERMINE.ACTION(REC.STATUS,ACTION,READ.CODE,RETURN.CODE)
      IF ACTION='S' THEN RETURN
      IF ACTION = 'A' THEN
         NO.OF.ROWS=NO.OF.ROWS*2
      END
      DIM MAT.ACTIVITY(NO.OF.ROWS,NO.OF.COLS)
      MAT MAT.ACTIVITY=''
      IF RETURN.CODE > 10 THEN RETURN
      IF ACTION='N' OR ACTION='A' THEN
         CALL PM.FX.ACTIVITY(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,DEAL.ID,READ.CODE,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
         IF RETURN.CODE > 10 THEN RETURN
         START.ROW=END.ROW
      END
      IF ACTION = 'D' THEN
         IF R.NEW(FX.DEAL.SUB.TYPE) = 'NE' THEN
            DEAL.ID = 'NE' : ID.COMPANY : R.NEW(FX.NEGOTIATED.REF.NO)
         END
      END
      CALL PM.COMMON.CONTROL(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,ACTION,DEAL.ID,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
      IF RETURN.CODE<11 THEN ETEXT = ''
      RETURN
   END

