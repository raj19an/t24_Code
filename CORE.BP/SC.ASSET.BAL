* Version 10 22/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>1580</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.ASSET.BAL
* WRITTEN BY : S.GANAPATHY
*
*     Last updated by ANDREAS (dev) at 10:19:57 on 07/24/92
*
*******************************************************************************
*
* CHANGE CONTROL
* --------------
*
* 14/08/97 - GB9700924
*            ING0102 - 10 Digit Customer Number
*
* 06/10/99 - GB9901400
*            Add new fields to hold the average nominal and asset balance
*            for the month.
*
* 17/02/00 - GB0000213
*            For the field NOMINAL, the IN2AMT routine has been
*            changed to IN2NOMAMT to accept six decimals for security
*            positions
* 23/09/02 - EN_10001200
*            Conversion of error messages to error codes.
*
* 28/01/04 - EN_10002165
*            Conversion of Nominals to Local Currency
*
* 23/03/04 - EN_10002873
*            Removal of SCAC.ADV.EXT
*
* 31/07/06 - BG_100011786
*            SAFECUSTODY.VALUES file to be read with EB.READ.PARAMETER
*
*******************************************************************************
*
*----------------------------------------------------------------
* ROUTINE TO VIEW THE FILE F.SC.ASSET.BAL
*---------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_F.CUSTOMER
    $INSERT I_F.SC.ASSET.BAL
    $INSERT I_F.CURRENCY
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.SAFECUSTODY.VALUES
    $INSERT I_F.DATES
*
    GOSUB INITIALISE
    CALL SC.ASSET.BAL.FIELD.DEFINITIONS

    IF LEN(V$FUNCTION) > 1 THEN RETURN
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
    THIS.MONTH = R.DATES(EB.DAT.TODAY)[1,6]
    F.SAFE.VALS = ''

    F.SAFECUSTODY.VALUES = ''
    FN.SAFECUSTODY.VALUES = 'F.SAFECUSTODY.VALUES'
    CALL OPF(FN.SAFECUSTODY.VALUES,F.SAFECUSTODY.VALUES)

    R.SCV = '' ; ER = ''
    CALL EB.READ.PARAMETER(FN.SAFECUSTODY.VALUES,'N','',R.SCV,'',F.SAFECUSTODY.VALUES,ER)
    IF ER THEN
        TEXT = 'SAFECUSTODY.VALUES NOT SETUP'
        CALL REM
        RETURN
    END
    LOCATE 'IC' IN R.SCV<SC.SCV.CHARGE.TYPE,1> SETTING POS ELSE
        TEXT = 'SAFECUSTODY.VALUES NOT SETUP'
        CALL REM
        RETURN
    END
    START.MONTH = R.SCV<SC.SCV.LAST.RUN.DATE,POS>[1,6]
* ENABLE INPUT WHEN USING THE 'INPUT' VERSION.
    FUNCTIONS.ALLOW = 'PS'
    IF INDEX(PGM.VERSION,'INPUT',1) THEN
        T(SC.ABL.EXT.DATE)<3> = ''
        T(SC.ABL.SUB.AST.TYPE)<3> = ''
        T(SC.ABL.ASSET.BAL)<3> = ''
*
* FUNCTIONS PRINT, SEE, INPUT, DELETE AUTHORISE AND REVERSE ARE ALLOWED
        FUNCTIONS.ALLOW = 'ISPDRA'
    END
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
        IF INDEX('EL', V$FUNCTION,1) THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        END ELSE
            IF NOT(INDEX(FUNCTIONS.ALLOW,V$FUNCTION,1)) THEN
                E = "SC.SCAB.NO.FUNT.APP" ; V$FUNCTION = ""
                CALL ERR ; GOTO ID.INPUT
            END
        END
        GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:

*--------------------------------------------------------

    K.SEC.ACC = FIELD(ID.NEW,'.',1)
    R.SEC.ACC.MASTER = '' ; ER = ''
    CALL F.READ(FN.SEC.ACC.MASTER,K.SEC.ACC,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,ER)
    IF ER THEN
        E = 'SC.RTN.INVALID':FM:'SEC.ACC.MASTER ':K.SEC.ACC
    END

    SEC.NO = FIELD(ID.NEW,'.',2)
    IF SEC.NO THEN
        ER = '' ; R.SECURITY.MASTER = ''
        CALL F.READ(FN.SECURITY.MASTER,SEC.NO,R.SECURITY.MASTER,F.SECURITY.MASTER,ER)
        IF ER THEN
            E = 'SC.RTN.INVALID':FM:'SECURITY.MASTER ':SEC.NO
        END
    END

    IF E THEN
        CALL ERR ; GOTO ID.INPUT
    END

    ID.NEW = K.SEC.ACC:'.':SEC.NO

    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN
        GOTO ID.INPUT
    END
*
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
    IF NOT(R.NEW(SC.ABL.CUSTOMER)) THEN
        R.SAM = '' ; ER = ''
        K.SEC.ACC = FIELD(ID.NEW,'.',1)
        CALL F.READ(FN.SEC.ACC.MASTER,K.SEC.ACC,R.SAM,F.SEC.ACC.MASTER,ER)
        R.NEW(SC.ABL.CUSTOMER) = R.SAM<SC.SAM.CUSTOMER.NUMBER>
        R.NEW(SC.ABL.REFERENCE.CCY) = R.SAM<SC.SAM.REFERENCE.CURRENCY>
        R.NEW(SC.ABL.PORTFOLIO) = K.SEC.ACC
        SEC.NO = FIELD(ID.NEW,'.',2)
        R.NEW(SC.ABL.SECURITY.CODE) = SEC.NO
    END
FIELD.DISPLAY.OR.INPUT:
    BEGIN CASE
    CASE SCREEN.MODE = "MULTI"
        IF FILE.TYPE = "I" THEN
            CALL FIELD.MULTI.INPUT
        END ELSE
            CALL FIELD.MULTI.DISPLAY
        END
    CASE FILE.TYPE = "I" ; CALL FIELD.INPUT
    CASE OTHERWISE ; CALL FIELD.DISPLAY
    END CASE
*------------------------------------------------------------------------
HANDLE.MESSAGE:
    BEGIN CASE
    CASE MESSAGE = ""
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
*========================================================================
        BEGIN CASE
        CASE AF = SC.ABL.EXT.DATE
            IF COMI[1,6] LE START.MONTH THEN
                E = 'CHARGES ALREADY  CALCULATED FOR THIS MONTH'
                CALL ERR ; T.SEQU = 'IFLD'
                GOTO FIELD.DISPLAY.OR.INPUT
            END
            IF COMI[1,6] GE THIS.MONTH THEN
                E ='SC.SCAB.INP.ALLOW.PREVIOUS.MONTHS.ONLY'
                CALL ERR ; T.SEQU = 'IFLD'
                GOTO FIELD.DISPLAY.OR.INPUT
            END
            EX.DATES = COUNT(R.NEW(AF),VM) + (R.NEW(AF) <> '')
            FOR I = 1 TO EX.DATES
                IF R.NEW(AF)<1,I>[1,6] = COMI[1,6] AND AV <> I THEN
                    E ='SC.SCAB.ONLY.ONE.INP.PER.MONTH.ALLOW'
                    CALL ERR ; T.SEQU = 'IFLD'
                    GOTO FIELD.DISPLAY.OR.INPUT
                END
            NEXT I
        END CASE
        IF T.SEQU <> "" THEN
            T.SEQU<-1> = A+1
        END
        GOTO FIELD.DISPLAY.OR.INPUT
*------------------------------------------------------------------------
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
        EX.DATES = COUNT(R.NEW(SC.ABL.EXT.DATE),VM) + 1
        FOR I = 1 TO EX.DATES
            ASSET.BALS = R.NEW(SC.ABL.ASSET.BAL)<1,I>
            CONVERT SM TO VM IN ASSET.BALS
            TOT.BAL = SUM(ASSET.BALS)
            R.NEW(SC.ABL.TOT.ASSET.BAL)<1,I> = TOT.BAL
        NEXT I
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
* reversal sometimes after special checks only
        CALL AUTH.RECORD.WRITE
        IF MESSAGE = "ERROR" THEN
            GOTO FIELD.DISPLAY.OR.INPUT
        END
    END CASE
    GOTO ID.INPUT
*************************************************************************
INITIALISE:

    FN.SEC.ACC.MASTER = 'F.SEC.ACC.MASTER'
    F.SEC.ACC.MASTER = ''
    CALL OPF(FN.SEC.ACC.MASTER,F.SEC.ACC.MASTER)

    FN.SECURITY.MASTER = 'F.SECURITY.MASTER'
    F.SECURITY.MASTER = ''
    CALL OPF(FN.SECURITY.MASTER,F.SECURITY.MASTER)

    RETURN
*************************************************************************
END
