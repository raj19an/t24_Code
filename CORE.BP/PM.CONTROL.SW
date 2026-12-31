*-----------------------------------------------------------------------------
* <Rating>-37</Rating>
*-----------------------------------------------------------------------------
* Version 5 15/05/01  GLOBUS Release No. G12.0.00 29/06/01
*
    SUBROUTINE PM.CONTROL.SW
*
************************************************************************
*
*  This subroutine is the control module for ACTIVITY and POSITION
*  update for the SW (Swaps) application.
*  This routine in turn calls other subroutines to do the processing
*  for Position updates.
*
************************************************************************
*
* 17/09/04 - BG_100007206
*            Cache read PM.PARAMETER.
*
* 08/09/08 - BG_100019835
*            Rating Reduction
*
************************************************************************
*
*  Insert files.
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_PM.COMMON
    $INSERT I_F.PM.PARAMETER
    $INSERT I_F.USER
    $INSERT I_SW.COMMON
    $INSERT I_F.SWAP
    $INSERT I_F.COMPANY
*
************************************************************************
*
    GOSUB INITIALISATION
*
    IF NOT(PM.CALL) THEN
        RETURN
    END
*
    GOSUB INIT.RTN
*
    CALL PM.DETERMINE.ACTION(RECORD.STATUS, ACTION, READ.CODE, RETURN.CODE)
*
    IF RETURN.CODE > 10 THEN
        RETURN
    END
*
    IF ACTION = 'S' THEN
        RETURN
    END
*
    GOSUB SETUP.ENV
*
    DIM MAT.ACTIVITY(NO.OF.ROWS,NO.OF.COLS)
    MAT MAT.ACTIVITY = ''
*
    IF (ACTION = 'N') OR (ACTION = 'A') THEN
*
        TEMP.TRAN.PROC.CODE = TRAN.PROC.CODE
*
        CALL PM.SW.ACTIVITY(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,DEAL.ID,READ.CODE,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
*
        IF RETURN.CODE > 10 THEN
            RETURN
        END
*
        START.ROW = END.ROW
*
    END
*
    DEAL.ID = ID.NEW
    CALL PM.COMMON.CONTROL(MAT MAT.ACTIVITY,NO.OF.ROWS,NO.OF.COLS,START.ROW,END.ROW,ACTION,DEAL.ID,TRAN.PROC.CODE,TRAN.PROC.DETAIL,RETURN.CODE)
*
    IF RETURN.CODE < 11 THEN
        ETEXT = ''
    END
*
    RETURN
*
************************************************************************
*
INITIALISATION:
*
*  Determine whether Position Management is an active/installed
*  Globus application.
*
    LOCATE 'PM' IN R.COMPANY(EB.COM.APPLICATIONS)<1,1> SETTING POSN ELSE
        POSN = 0
    END
*
*  Determine whether Swaps has been defined on the PM.PARAMETER SYSTEM
*  record.
*
    IF POSN THEN
        F.PM.PARAMETER = ""
        PM.PARAM.REC = ""
        ER = ""
        CALL OPF("F.PM.PARAMETER",F.PM.PARAMETER)
        CALL CACHE.READ("F.PM.PARAMETER", "SYSTEM", PM.PARAM.REC, ER)
*
        IF ER THEN
            TEXT = "MISSING PM PARAMETER RECORD"
            CALL FATAL.ERROR("SWAP")
        END ELSE
            LOCATE "SW" IN PM.PARAM.REC<PM.PP.APPLN.INC,1> SETTING POSN ELSE
                POSN = 0
            END
        END
*
    END
*
*  Call PM routines to build PM activity and position records.
*
    IF POSN THEN
        PM.CALL = 1
        CALL PM.SETUP.PARAM   ;* Initialisation,open PM files etc.
    END ELSE
        PM.CALL = 0
    END
*
    RETURN
*
************************************************************************
*
INIT.RTN:
*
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
    RECORD.STATUS = R.NEW(SW.RECORD.STATUS)
    SORT.MATCH.FLAG = 2
*
    RETURN
*
************************************************************************
*
SETUP.ENV:
*
    NO.OF.ROWS = NO.OF.ROWS * 20
*
* If amending a contract double the matrix size to allow for
* the backing out of the old information.
*
    IF ID.OLD THEN
        NO.OF.ROWS = NO.OF.ROWS * 2
    END
*
    RETURN
*
************************************************************************
*
END
