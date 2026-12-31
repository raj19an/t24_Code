*-----------------------------------------------------------------------------
* <Rating>130</Rating>
*-----------------------------------------------------------------------------
* Version 10 25/10/00  GLOBUS Release No. 200602 09/01/06
* Version 11.2.LU released on 12/08/91
*-----------------------------------------------------------------------
*
*  This subroutine is the control module for ACTIVITY and POSITION
*  update for MM application.
*  This routine is called by FX program.
*  This routine in turn calls other subrotines to do the processing for
*  position updates
*-----------------------------------------------------------------------

      SUBROUTINE PM.CONTROL.MM

$INSERT I_COMMON
$INSERT I_PM.COMMON
$INSERT I_EQUATE
$INSERT I_F.MM.MONEY.MARKET
$INSERT I_F.PM.PARAMETER


      GOSUB INIT.RTN
      CALL PM.DETERMINE.ACTION(RECORD.STATUS, ACTION, READ.CODE,
         RETURN.CODE)
      IF RETURN.CODE > 10 THEN GOTO RETURN.TO.CALLER:
      IF ACTION = 'S'
         THEN GOTO RETURN.TO.CALLER:
      GOSUB SETUP.ENV:
      DIM MAT.ACTIVITY(NO.OF.ROWS,NO.OF.COLS)
      MAT MAT.ACTIVITY = ''
      IF (ACTION = 'N') OR (ACTION = 'A')
      THEN
         TEMP.TRAN.PROC.CODE = TRAN.PROC.CODE
         CALL PM.MM.ACTIVITY(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,DEAL.ID,READ.CODE,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
         IF APPLICATION = "MM.MONEY.MARKET" AND V$FUNCTION = "R" THEN
            IF TRAN.PROC.CODE<1,1> EQ "D" THEN
               ACTION = "D"
               TRAN.PROC.CODE = TEMP.TRAN.PROC.CODE
            END
         END
         IF RETURN.CODE > 10
            THEN GOTO RETURN.TO.CALLER:
         START.ROW = END.ROW
      END
      CALL PM.COMMON.CONTROL(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,ACTION,DEAL.ID,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
      IF RETURN.CODE < 11
         THEN ETEXT = ''

RETURN.TO.CALLER:
      RETURN
*

INIT.RTN:

      START.ROW = 0
      RETURN.CODE = 0
      READ.CODE = ''
      DEAL.ID = ''
      TRAN.PROC.CODE = ''
      TRAN.PROC.DETAIL = ''
      ACTION = ''
      RET.CODE = ''
      NO.OF.ROWS = PM.PARAM.REC<PM.PP.MM.ROW>
      NO.OF.COLS = PM.PARAM.REC<PM.PP.COL>
      END.ROW = 0
      DEAL.ID = ID.NEW
      IF R.NEW(MM.FID.ASSOC.LD.REF) <> ''
      THEN
         DEAL.ID := VM : R.NEW(MM.FID.ASSOC.LD.REF)
         NO.OF.ROWS = 2 * NO.OF.ROWS
      END
      RECORD.STATUS = R.NEW(MM.RECORD.STATUS)
      SORT.MATCH.FLAG = 2
      RETURN
*

SETUP.ENV:

      IF (APPLICATION = "MM.RECEIPT.ENTRY" OR APPLICATION = "MM.PAYMENT.ENTRY")
         THEN ACTION = "A"

      IF APPLICATION EQ "MM.MONEY.MARKET" AND V$FUNCTION EQ "R" THEN
         ACTION = "A"
      END

      IF ACTION = 'A' THEN
         NO.OF.ROWS = NO.OF.ROWS * 2
      END
      RETURN
   END

