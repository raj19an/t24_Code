*-----------------------------------------------------------------------------
* <Rating>567</Rating>
*-----------------------------------------------------------------------------
* Version 12 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.1.0A released on 29/09/89
    SUBROUTINE ACCR.ACCT.CR
REM "ACCR.ACCT.CR",850415-001,"MAINPGM"
*
* GB9400210- 09-05-94
*            Allow equivalent currencies, initially for ZAR/ZAL processing
*
* 03/04/01 - GB0100940
*            New fields for Minimum Debit Interest
*
* 18/06/01 - GB0101830
*
* 18/09/02 - GLOBUS_EN_10001159
*          Conversion Of all Error Messages to Error Codes
*
* 06/06/08 - EN_10003706
*            Multiple linked taxes to calculate and apply tax on a tax.
*
* 24/06/08 - EN_10003730 and EN_10003749
*            Interest accrual adjustment for current cap period. Manual
*            adjustment field added. Move field definitions to a seperate
*            routine.
************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CATEGORY
    $INSERT I_F.CUSTOMER
    $INSERT I_F.TAX
    $INSERT I_F.TRANSACTION
    $INSERT I_F.CURRENCY
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/ACCR.ACCT.CR/.../G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
    ID.F = "ACCOUNT.NUMBER" ; ID.N = "16.2" ; ID.T = "ACC"
    ID.CHECKFILE = "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME

    CALL STMT.ACCT.CR.FIELDS

    PREFIX = "IC.ACRCR"
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN RETURN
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
            E = "IC.RTN.NO.FUNT.APP" ; V$FUNCTION = ""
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
    YCCY = ""
    CALL DBR("ACCOUNT":FM:AC.CURRENCY:FM:"..S",COMI,YCCY)
    IF ETEXT <> "" THEN
        E = ETEXT ; GOTO ID.ERROR
    END
    T(5)<2,2> = YCCY ; T(7)<2,2> = YCCY ; T(13)<2,2> = YCCY
    T(20)<2,2> = YCCY ; T(21)<2,2> = YCCY ; T(22)<2,2> = YCCY ; T(23)<2,2> = YCCY
* update 'AMT'-Type with Currency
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
    IF SCREEN.MODE = "MULTI" THEN
        CALL FIELD.MULTI.DISPLAY
    END ELSE
        CALL FIELD.DISPLAY
    END
*------------------------------------------------------------------------
    GOTO ID.INPUT
*************************************************************************
END
