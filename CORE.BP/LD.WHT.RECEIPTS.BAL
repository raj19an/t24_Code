* Version 3 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>833</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LD.WHT.RECEIPTS.BAL
*
*
* 09/09/02 - EN_10001077
*            Conversion of error messages to error codes.

REM "LD.WHT.RECEIPTS.BAL",840822-001,"MAINPGM"
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.CURRENCY
*************************************************************************
    PGM.TYPE="L"    ;* LIVE ONLY
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.F = 'RECEIPT.NUM'
    ID.N = '12'

    ID.CHECKFILE = ''
    ID.CONCATFILE = ''
*
    F(1) = 'XX<WHT.ID' ; N(1) = '16'
    F(2) = 'XX-WHT.OR.SYND' ; N(2) = '11'
    F(3) = 'XX-WHT.CCY' ; N(3) = '3'
    F(4) = 'XX-RECEIPT.TOTAL' ; N(4) = '18'
    F(5) = 'XX>PROCESSDATE' ; N(5) = '10'
*
    T(1)<1> = 'AA'
    T(2)<1> = 'A'
    T(3)<1> = 'CCY'
    T(4)<1> = 'AMT' ; T(4)<2> = '-':VM:'3.X'
    T(5)<1> = 'D'
*
    CHECKFILE(3)="CURRENCY":FM:EB.CUR.CCY.NAME:FM:'L'
*
*
    V = 5 ;* number of fields
*
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        RETURN
    END
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
    CALL RECORDID.INPUT
    IF MESSAGE = "RET" THEN
        RETURN
    END
* return to PGM.SELECTION
    IF MESSAGE = "NEW FUNCTION" THEN
*========================================================================
REM "CHECK FUNCTION:
        IF V$FUNCTION = "V" THEN
            E = "LD.RTN.NO.FUNT.APP.5" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
        END
*========================================================================
        IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        END
        GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
*========================================================================
    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN
        GOTO ID.INPUT
    END
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
    BEGIN CASE
    CASE SCREEN.MODE = "MULTI"
        IF FILE.TYPE = "I" THEN
            CALL FIELD.MULTI.INPUT
        END ELSE 
            CALL FIELD.MULTI.DISPLAY
        END
    CASE INDEX("CHI",V$FUNCTION,1) > 0 ; CALL FIELD.INPUT
    CASE PGM.TYPE[1,1] = "T" ; CALL TABLE.DISPLAY
    CASE OTHERWISE ; CALL FIELD.DISPLAY
    END CASE
*------------------------------------------------------------------------
HANDLE.MESSAGE:
    BEGIN CASE
    CASE MESSAGE = "REPEAT" ; NULL
    CASE MESSAGE = "VAL"
        MESSAGE = ""
        IF V$FUNCTION = "D" OR V$FUNCTION = "R" THEN
*========================================================================
REM "HANDLING REVERSAL:
*========================================================================
            NULL
        END ELSE
*========================================================================
REM "HANDLING 'VAL'-CHECKS:
*========================================================================
REM "HANDLE AUTOM. CALCULATED FIELDS (BEGINNING WITH OVERRIDE):
*========================================================================
REM "HANDLING UPDATE SPECIAL FILES:
*========================================================================
        END
        CALL UNAUTH.RECORD.WRITE
        IF MESSAGE = "ERROR" THEN
            GOTO FIELD.DISPLAY.OR.INPUT
        END
        IF MESSAGE = "AUT" THEN
            GOTO HANDLE.MESSAGE
        END
    CASE MESSAGE = "AUT"
*========================================================================
REM "DEFINE FINAL CHECKS BEFORE STORING AUTHORISED LIFE FILE RECORD:
*========================================================================
        IF R.NEW(V-4)[1,1] = "R" THEN
            E ="LD.RTN.REVERSAL.NOT.ALLOWED" ; GOTO ID.ERROR
* reversal normally only after special checks
* e.g. you can't reverse CUSTOMER record before ACCOUNT record
        END
        CALL AUTH.RECORD.WRITE
        IF MESSAGE = "ERROR" THEN
            GOTO FIELD.DISPLAY.OR.INPUT
        END
    CASE OTHERWISE
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
*========================================================================
*      IF SEQU > "" THEN SEQU = SEQU:"I":STR("0",3-LEN(A+1)):A+1
        IF T.SEQU <> "" THEN
            T.SEQU<-1> = A + 1
        END
        GOTO FIELD.DISPLAY.OR.INPUT
*------------------------------------------------------------------------
    END CASE
    GOTO ID.INPUT
*************************************************************************
END
