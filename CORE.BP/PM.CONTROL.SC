*-----------------------------------------------------------------------------
* <Rating>523</Rating>
*-----------------------------------------------------------------------------
* Version 13 14/06/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 11.2.LU released on 12/08/91
*
*           AUTHOR    : CHANDRA
*           DATE      : 13 MAR 1987
*
*
*-----------------------------------------------------------------------
    SUBROUTINE PM.CONTROL.SC(R.TEMP)
*-----------------------------------------------------------------------
*
*This subroutine is the control module for ACTIVITY and POSITION
*update for SC application.
*This routine is called by SC program.
*This routine in turn calls other subroutines to do the processing for
*position updates
*
*************************************************************************
* 07/08/02 - CI_10002994
*            SCFCS entries do not get raised when the Value Date
*            is greater then TODAY.
*
* 08/01/03 - EN_10001575
*            Entries should be raised from SC.SETT.ENTRIES when
*            CASH.HOLD.SETTLE is set to 'YES'
*
* 13/07/06 - CI_10042592
*            PM.TRAN.ACTIVITY is assigned with transaction value date
*            for SCFCS class.It should be STMT.ENTRY value date
*
* 30/05/07 - CI_10049437
*            Variable PM.TODAY needs to be initialised
*
* 20/05/09 - CI_10063037
*            handle reversal and deletion of reversal
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_PM.COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SEC.TRADE
    $INSERT I_F.SECURITY.TRANSFER
    $INSERT I_F.ENTITLEMENT
    $INSERT I_F.DIARY
    $INSERT I_PM.MAT.ACTIVITY
    $INSERT I_F.PM.PARAMETER
    $INSERT I_F.PM.TRAN.ACTIVITY
*----------------------------------------------------------------------
* MAIN SECTION
*----------------------------------------------------------------------
*
    GOSUB INIT.RTN
    IF NOT(ETEXT) THEN
        GOSUB MAIN.RTN
    END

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
    BP.FLAG = 0
    TRAN.PROC.CODE=''
    TRAN.PROC.DETAIL=''
    ACTION=''
    RET.CODE = ""
    END.ROW=0
    DEAL.ID=ID.NEW
    SETT.CHK = ''
    PM.TODAY = TODAY
*
    BEGIN CASE
    CASE APPLICATION = 'SEC.TRADE'
        REC.STATUS=R.NEW(SC.SBS.RECORD.STATUS)
        SETT.CHK = R.NEW(SC.SBS.CASH.HOLD.SETTLE)
        IF SETT.CHK = 'YES' THEN
            GOSUB READ.SETT.ENTRIES
        END ELSE
            GOSUB READ.HOLD:
        END
    CASE APPLICATION = 'SECURITY.TRANSFER'
        SETT.CHK = R.NEW(SC.STR.CASH.HOLD.SETTLE)
        IF SETT.CHK = 'YES' THEN
            GOSUB READ.SETT.ENTRIES
        END ELSE
            GOSUB READ.HOLD:
        END
        REC.STATUS=R.NEW(SC.STR.RECORD.STATUS)
    CASE APPLICATION = 'ENTITLEMENT'
        SETT.CHK = R.NEW(SC.ENT.CUST.ACT.SUSP.CAT)
        IF SETT.CHK THEN
            SETT.CHK = 'YES'
        END
        IF SETT.CHK = 'YES' THEN
            GOSUB READ.SETT.ENTRIES
        END ELSE
            GOSUB READ.HOLD:
        END
        REC.STATUS=R.NEW(SC.ENT.RECORD.STATUS)
    CASE APPLICATION = 'DIARY'
        SETT.CHK = R.NEW(SC.DIA.CASH.HOLD.SETTLE)
        IF SETT.CHK = 'YES' THEN
            GOSUB READ.SETT.ENTRIES
        END ELSE
            GOSUB READ.HOLD:
        END
        REC.STATUS=R.NEW(SC.DIA.RECORD.STATUS)
    END CASE
    SORT.MATCH.FLAG=2
*
    IF V$FUNCTION EQ 'R' OR V$FUNCTION = 'D' THEN ;* Need to check if we have one, could be reversing matured deal
        GOSUB READ.TRAN
    END ELSE
        TRAN.REC = ''         ;* no record means reversal of matured deal
    END
    NO.OF.ROWS =1000
    NO.OF.COLS = 50
    RETURN
*
*----------------------------------------------------------------------
MAIN.RTN:
*----------------------------------------------------------------------
    CALL PM.DETERMINE.ACTION.SC(REC.STATUS,ACTION,READ.CODE,RETURN.CODE)
    IF ACTION='S' THEN
        RETURN
    END

    IF V$FUNCTION = 'R' THEN
        TRAND.POS = 0         ;* set if we have a PMT with deletion flag set
        IF TRAN.REC THEN      ;* check to see if its flagged for deletion
            LOCATE 'D' IN TRAN.REC<PM.TRAN.PROC.CD,1> SETTING TRAND.POS ELSE
                TRAND.POS = 0
            END
        END

* if no pm tran activity then we are reversing a matured contract for the first time today
* any gap data will be on sc.trading.posn and the cash will be on the CAL
* so we need to regenerate the original movements with negative amounts

        IF NOT(TRAN.REC) OR TRAND.POS THEN        ;* if no pm tran activity then we are reversing a matured contract with
            ACTION = 'A'      ;* set if no pmt record or pmt has been set to delete
        END
    END


    IF ACTION = 'A' THEN
        NO.OF.ROWS=NO.OF.ROWS*2
    END
    DIM MAT.ACTIVITY(NO.OF.ROWS,NO.OF.COLS)
    MAT MAT.ACTIVITY=''
    IF V$FUNCTION = 'D' AND REC.STATUS = 'RNAU' THEN
        IF TRAN.REC AND TRAN.REC<PM.CCY.AMT,1> LT 0 THEN    ;* deleting reversal of matured deal booked before today
            MAT MAT.ACTIVITY = ''
            END.ROW = 0
            TRAN.PROC.CODE = ''
            TRAN.PROC.DETAIL = ''
            ACTION = 'D'
        END
    END
    IF RETURN.CODE > 10 THEN
        RETURN
    END

    IF ACTION='N' OR ACTION='A' THEN
        CALL PM.SC.ACTIVITY(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,DEAL.ID,READ.CODE,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE, ENTRY.REC , BP.FLAG)
        IF RETURN.CODE > 10 THEN
            RETURN
        END
*
        IF V$FUNCTION EQ 'R' OR BP.FLAG THEN
            NEG.FLAG = 1
            FOR II = 1 TO END.ROW       ;* check to see if we have generated anything
                IF MAT.ACTIVITY(II,PM.MA.POSN.CLASS) THEN
                    NEG.FLAG = 0
                END
            NEXT
            IF NEG.FLAG THEN  ;* nothing generated
                MAT MAT.ACTIVITY = ''
                END.ROW = 0
                TRAN.PROC.CODE = ''
                TRAN.PROC.DETAIL = ''
                ACTION = 'D'
            END
        END
        START.ROW=END.ROW
    END

    CALL PM.COMMON.CONTROL(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,ACTION,DEAL.ID,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
    IF RETURN.CODE<11 THEN
        ETEXT = ''
    END

    RETURN

*****************************************************
READ.SETT.ENTRIES:
*=================
    ENTRY.REC = ''
    ENTRY.ID = ID.NEW
    FN.SC.SETT.ENTRIES = "F.SC.SETT.ENTRIES"
    FV.SC.SETT.ENTRIES = ''
    CALL OPF(FN.SC.SETT.ENTRIES,FV.SC.SETT.ENTRIES)

    ERR.SETT = ''
    CALL F.READ(FN.SC.SETT.ENTRIES,ENTRY.ID,ENTRY.REC,FV.SC.SETT.ENTRIES,ERR.SETT)

    RETURN

***********************************************************
READ.HOLD:

    ENTRY.REC = ''
    F.HOLD.ENTRY = ''
    CALL OPF('F.ENTRY.HOLD',F.HOLD.ENTRY)
    ER = ''
    ENTRY.ID = 'SC':ID.NEW
    CALL F.READ('F.ENTRY.HOLD',ENTRY.ID,ENTRY.REC,F.HOLD.ENTRY,ER)
*
*
    IF ENTRY.REC = '' THEN
        GOSUB READ.SC.HOLD.ENTRIES
    END

    IF ER THEN
        ENTRY.REC = R.TEMP
    END
    IF ENTRY.REC = '' THEN
        RETURN
    END
    RETURN

******************************************************************
READ.SC.HOLD.ENTRIES:

    ENTRY.REC = ''
    F.HOLD.ENTRY = ''
    CALL OPF('F.SC.HOLD.ENTRIES',F.HOLD.ENTRIES)
    ER = ''
    ENTRY.ID = ID.NEW
    CALL F.READ('F.SC.HOLD.ENTRIES',ENTRY.ID,ENTRY.REC,F.HOLD.ENTRIES,ER)
    IF ENTRY.REC = '' THEN
        RETURN
    END
    RETURN
*
******************************************************************
*
READ.TRAN:
*
    TRAN.REC =''
    ER = ''
    CALL F.READ('F.PM.TRAN.ACTIVITY',ID.NEW,TRAN.REC,F.PM.TRAN.ACTIVITY,ER)
    IF ER THEN
        TRAN.REC = ''
    END
*
    RETURN
*****************************************************************
END
