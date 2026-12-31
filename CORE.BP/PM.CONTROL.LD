*-----------------------------------------------------------------------------
* <Rating>-47</Rating>
*-----------------------------------------------------------------------------
* Version 14 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------
*
*  This subroutine is the control module for ACTIVITY and POSITION
*  update for LD application.
*  This routine in turn calls other subrotines to do the processing for
*  position updates
*
* 04/02/97 - GB9700117
*            PM.LD.ACTIVITY now returns a dynamic array. Redimension MAT.ACTIVITY to
*            the NO.OF.ROWS returned and parse the array into the varaible
*
* 01/12/97 - GB9701423
*            The last change is only fine for new entries.  Must read the
*            PM.TRAN.ACTIVITY record to determine the old entries and set
*            NO.OF.ROWS accordingly.
*
* 28/07/08 - CI_10056967
*            Since MAT.ACTIVITY array has been resized to hold the size of PM.TRAN.ACTIVITY,
*            MAT.ACTIVITY array needs to be reinitialised to assign values  to new positions
*            in the array
*-----------------------------------------------------------------------

    SUBROUTINE PM.CONTROL.LD

    $INSERT I_COMMON
    $INSERT I_PM.COMMON
    $INSERT I_EQUATE
    $INSERT I_F.LD.LOANS.AND.DEPOSITS
    $INSERT I_F.PM.PARAMETER
    $INSERT I_F.USER
    $INSERT I_PM.MAT.ACTIVITY

    GOSUB INIT.RTN
    IF (COMMITMENT) THEN
        RETURN
    END
    CALL PM.DETERMINE.ACTION(RECORD.STATUS, ACTION, READ.CODE, RETURN.CODE)
    IF RETURN.CODE > 10 THEN
        RETURN
    END
    IF ACTION = 'S' THEN
        RETURN
    END
    GOSUB SETUP.ENV:
    DIM TEMP.MAT(NO.OF.ROWS)
    DIM MAT.ACTIVITY(NO.OF.ROWS,NO.OF.COLS)
    MAT MAT.ACTIVITY = ''
    MAT TEMP.MAT = ""
    ACTIVITY.ARRAY = ""

    IF (ACTION = 'N') OR (ACTION = 'A') THEN
        TEMP.TRAN.PROC.CODE = TRAN.PROC.CODE
        SAVE.NO.ROWS = NO.OF.ROWS
        CALL PM.LD.ACTIVITY(ACTIVITY.ARRAY, NO.OF.ROWS, NO.OF.COLS, START.ROW, END.ROW, DEAL.ID, READ.CODE, TRAN.PROC.CODE, TRAN.PROC.DETAIL, RETURN.CODE)
*
* GB9900975
* Must check return.code right after the call to PM.LD.ACTIVITY
        IF RETURN.CODE > 10 AND TRAN.PROC.CODE = "" THEN
            RETURN
        END
*
** Dimension MAT.ACTIVITY to the NO.OF.ROWS returned
** Matparse into TEMP.MAT and then move into MAT.ACTIVITY
*
* GB9701423
* Always add 1 to NO.OF.ROWS because LOOP WHILE
*
        NO.OF.ROWS += 1
*
* Determine the no. of old entries from pm.tran.activity
*
        YCCY.MKT = ''
        CALL DBR('PM.TRAN.ACTIVITY':FM:1,ID.NEW,YCCY.MKT)
        NO.OF.ROWS.OLD = DCOUNT(YCCY.MKT,VM)
        NO.OF.ROWS.TOT = NO.OF.ROWS + NO.OF.ROWS.OLD
        IF NO.OF.ROWS.TOT > NO.OF.ROWS THEN
            NO.OF.ROWS = NO.OF.ROWS.TOT
        END
*
        GOSUB SETUP.ENV       ;* Reset no rows
        DIM MAT.ACTIVITY(NO.OF.ROWS, NO.OF.COLS)
        DIM TEMP.MAT(NO.OF.ROWS)
*
        MATPARSE TEMP.MAT FROM ACTIVITY.ARRAY
        FOR ROW = 1 TO NO.OF.ROWS
            FOR COL = 1 TO PM.MA.DLY.POSN.KEY
                MAT.ACTIVITY(ROW, COL) = TEMP.MAT(ROW)<1,COL>
            NEXT COL
        NEXT ROW
        IF APPLICATION = "LD.LOANS.AND.DEPOSITS" AND TRAN.PROC.CODE<1,1> = 'D' THEN
            ACTION = 'D'
            TRN.PROC.CODE = TEMP.TRAN.PROC.CODE
        END

        START.ROW = END.ROW
*
    END ELSE
*
* Determine the no. of old entries from pm.tran.activity
* that's also the total number of rows needed
*
        YCCY.MKT = ''
        CALL DBR('PM.TRAN.ACTIVITY':FM:1,ID.NEW,YCCY.MKT)
        NO.OF.ROWS.TOT = DCOUNT(YCCY.MKT,VM)
        IF NO.OF.ROWS.TOT > NO.OF.ROWS THEN
            NO.OF.ROWS = NO.OF.ROWS.TOT
            DIM MAT.ACTIVITY(NO.OF.ROWS, NO.OF.COLS)
            MAT MAT.ACTIVITY=""
            DIM TEMP.MAT(NO.OF.ROWS)
        END
*
    END

    CALL PM.COMMON.CONTROL(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,ACTION,DEAL.ID,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
    IF RETURN.CODE < 11 THEN
        ETEXT = ''
    END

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
    RECORD.STATUS = R.NEW(LD.RECORD.STATUS)
    COMMITMENT = (R.NEW(LD.CATEGORY) > 21094)
    SORT.MATCH.FLAG = 2
    RETURN
*

SETUP.ENV:

    IF (APPLICATION = "LD.RECEIPT.ENTRY" OR APPLICATION = "LD.PAYMENT.ENTRY") THEN
        ACTION = "A"
    END

    IF APPLICATION = 'LD.LOANS.AND.DEPOSITS' AND V$FUNCTION = 'R' THEN
        ACTION = 'A'
    END

    RETURN
END

