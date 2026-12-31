* Version 12 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>4516</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.STD.BOND.RED
*
*     Last updated by SECURITIES (ANDREAS) at 11:11:57 on 03/02/1987.
*
* 18/04/96 - GB9600459
*            Addition of new field to allow a local TAX on foreign
*            fees in REDEMPTION.CUS. Also twelve reserved fields.
*
* 01/05/96 - GB9600525
*            Use three reserve fields to specify the P & L category
*            and the transaction codes for reallowance processing.
*
* 24/09/02 - EN_10001219
*            Conversion of error messages to error codes.
*
* 05/05/06 - EN_10002900
*            SC Parameter records to be read using EB.READ.PARAMETER
*

    $INSERT I_COMMON
    $INSERT I_EQUATE
*
    $INSERT I_F.COUNTRY
    $INSERT I_F.COMPANY
    $INSERT I_F.REDEMPTION.TYPE
    $INSERT I_F.NOMINEE.CODE
    $INSERT I_F.SC.DEL.INSTR
    $INSERT I_F.CATEGORY
    $INSERT I_F.ACCOUNT.CLASS
    $INSERT I_F.SC.TRANS.NAME
    $INSERT I_F.SC.TRANS.TYPE
    $INSERT I_F.SC.STD.BOND.RED
    $INSERT I_F.TRANSACTION
    $INSERT I_F.SC.PARAMETER
*
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
* FIELD DEFINITIONS FOR SC.STD.BOND.RED
*
    ID.F = 'COMPANY.CODE'
    ID.N = '11.1'
    ID.T<1> = 'COM'
    ID.CONCATFILE = 'AR'
    ID.CHECKFILE = "COMPANY":FM:EB.COM.COMPANY.NAME:FM:"L.A"
*
    F(1) = 'PRE.ADVICE.TYPE' ; N(1) = '5.1.C'
    F(2) = 'ADVICE.TYPE' ; N(2) = '5.1.C'
    F(3) = 'NOMINEE.CODE' ; N(3) = '5'
    F(4) = 'DELIVERY.INSTR' ; N(4) = '5.1'
    F(5) = 'SEC.DR.TRANS.CODE' ; N(5) = '3.1.C'
    F(6) = 'DEP.CR.TRANS.CODE' ; N(6) = '3.1.C'
    F(7) = 'CL.FOR.CATEGORY' ; N(7) = '6.4.C'
    F(8) = 'CL.FOR.CR.CODE' ; N(8) = '3.1.C'
    F(9) = 'DP.FOR.CATEGORY' ; N(9) = '6.4.C'
    F(10) = 'DP.FOR.DR.CODE' ; N(10) = '3.1.C'
    F(11) = 'DEPO.SUSP.ACC' ; N(11) = '10.4'
    F(12) = 'SECURITY.SUFFIX' ; N(12) = '3.1.C'
    F(13) = 'COMMISSION.LEVEL' ; N(13) = '05.0'
    F(14) = 'COMM.HIGHER.RATE' ; N(14) = '05.0'
    F(15) = 'COMM.LOWER.RATE' ; N(15) = '05.0'
    F(16) = 'CL.CHG.CATEGORY' ; N(16) = '6.4.C'
    F(17) = 'CL.CHG.CR.CODE' ; N(17) = '3.1.C'
    F(18) = 'DP.CHG.CATEGORY' ; N(18) = '6.4.C'
    F(19) = 'DP.CHG.DR.CODE' ; N(19) = '3.1.C'
    F(20) = 'EXCHANGE.PL.CAT' ; N(20) = '6.4.C'
    F(21) = 'EXCHANGE.PL.CR.CD' ; N(21) = '3.1.C'
    F(22) = 'EXCHANGE.PL.DB.CD' ; N(22) = '3.1.C'

* GB9600459 New fields specified here

    Z = 22

*

    Z += 1 ; F(Z) = 'FGN.CHG.TAX.CODE' ; N(Z) = '16..C' ; T(Z) = 'TAX'
*
* GB9600525 Add three fields for reallwance parameters
*
    Z+=1 ; F(Z) = "REALLOWANCE.PL.CAT" ; N(Z) = "5.1.C" ; T(Z) = ''
    CHECKFILE(Z) = 'CATEGORY' : FM : EB.CAT.DESCRIPTION : FM : 'L.A'
    Z+=1 ; F(Z) = "REALLOWANCE.PL.CR" ; N(Z) = "3.1" ; T(Z) = ""
    CHECKFILE(Z) = 'TRANSACTION' : FM : AC.TRA.NARRATIVE : FM : 'L'
    Z+=1 ; F(Z) = "REALLOWANCE.PL.DB" ; N(Z) = "3.1" ; T(Z) = ""
    CHECKFILE(Z) = 'TRANSACTION' : FM : AC.TRA.NARRATIVE : FM : 'L'
*
    Z += 1 ; F(Z) = "DEALER.BOOK" ; N(Z) = "1" ; T(Z) = "":FM:"Y" ; T(Z)<3> = ""
    Z += 1 ; F(Z) = "RESERVED.8" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.7" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.6" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.5" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.4" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.3" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.2" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.1" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"

*
    T(1)<1> = 'S'
    T(2)<1> = 'S'
    T(3)<1> = 'S'
    T(4)<1> = 'S'
    T(5)<1> = 'S'
    T(6)<1> = 'S'
    T(7)<1> = '' ; T(7)<4> = 'R##-###'
    T(8)<1> = 'S'
    T(9)<1> = '' ; T(9)<4> = 'R##-###'
    T(11)<1> = 'AAA'
    T(10)<1> = 'S'
    T(13)<1> = 'R'
    T(14)<1> = 'R'
    T(15)<1> = 'R'
    T(16)<1> = '' ; T(16)<4> = 'R##-###'
    T(17)<1> = 'S'
    T(18)<1> = '' ; T(18)<4> = 'R##-###'
    T(19)<1> = 'S'
    T(20)<1> = '' ; T(20)<4> = 'R##-###'
*
    CHECKFILE(1) = "REDEMPTION.TYPE":FM:SC.RED.DESCRIPTION:FM:'L..S'
    CHECKFILE(2) = "REDEMPTION.TYPE":FM:SC.RED.DESCRIPTION:FM:'L..S'
    CHECKFILE(3) = "NOMINEE.CODE":FM:SC.NOM.SHORT.DESCR:FM:'L..S'
    CHECKFILE(4) = "SC.DEL.INSTR":FM:SC.DLI.SHORT.DESCR:FM:'L..S'
    CHECKFILE(5) = "SC.TRANS.NAME":FM:SC.TNM.SHORT.NAME:FM:'L..S'
    CHECKFILE(6) = "SC.TRANS.NAME":FM:SC.TNM.SHORT.NAME:FM:'L..S'
    CHECKFILE(7) = "CATEGORY":FM:EB.CAT.SHORT.NAME:FM:'L..S'
    CHECKFILE(8) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
    CHECKFILE(9) = "CATEGORY":FM:EB.CAT.SHORT.NAME:FM:'L..S'
    CHECKFILE(10) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
    CHECKFILE(11) = "ACCOUNT.CLASS":FM:AC.CLS.CATEGORY:FM:'L..S'
    CHECKFILE(16) = "CATEGORY":FM:EB.CAT.SHORT.NAME:FM:'L..S'
    CHECKFILE(17) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
    CHECKFILE(18) = "CATEGORY":FM:EB.CAT.SHORT.NAME:FM:'L..S'
    CHECKFILE(19) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
    CHECKFILE(20) = "CATEGORY":FM:EB.CAT.SHORT.NAME:FM:'L..S'
    CHECKFILE(21) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
    CHECKFILE(22) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L..S'
*
    V = Z + 9       ;* number of fields
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        RETURN
    END
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
    FN.SC.PARAMETER = 'F.SC.PARAMETER'
    F.SC.PARAMETER = ''
    CALL OPF(FN.SC.PARAMETER,F.SC.PARAMETER)

    SECURITY.FORMAT = ''
    R.SC.PARAMETER = '' ; PARAM.ERR = ''
    CALL EB.READ.PARAMETER(FN.SC.PARAMETER,'N','',R.SC.PARAMETER,'',F.SC.PARAMETER,PARAM.ERR)
    SECURITY.FORMAT = R.SC.PARAMETER<SC.PARAM.SECURITY.FORMAT>
    IF SECURITY.FORMAT THEN
        SUFFIX.LEN = LEN(FIELD(SECURITY.FORMAT,'-',2))
    END ELSE
        SUFFIX.LEN = 3
    END
    IF SUFFIX.LEN THEN
        N(12) = SUFFIX.LEN:".1.C"
    END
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
        IF V$FUNCTION = "V" OR V$FUNCTION = "R" THEN
            E = "SC.SSB.NO.FUNT.APP" ; V$FUNCTION = ""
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
    IF COMI # ID.COMPANY THEN
        E ='SC.SSB.ID.NOT.EQ.COMP'
        GOTO ID.ERROR
    END
*
    PL.CAT.LOW = 50000 ; PL.CAT.HIGH = 59999
    ENRIX = "" ; DR.CODE="" ; CR.CODE="" ; TRANS.KEY="" ; CR.DR.CODE=""
*
    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN
        GOTO ID.INPUT
    END
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================

* GB9600459 Set the enrichment for the TAX field if needed.

    AF = SC.SBR.FGN.CHG.TAX.CODE
    COMI = R.NEW(AF)
    IF COMI THEN
        CALL IN2TAX("16", "TAX")
        LOCATE AF IN T.FIELDNO<1> SETTING POS THEN
            T.ENRI<AF> = COMI.ENRI
        END
    END

FIELD.DISPLAY.OR.INPUT:
    BEGIN CASE
    CASE SCREEN.MODE = "MULTI"
        IF FILE.TYPE = "I" THEN
            CALL FIELD.MULTI.INPUT
        END ELSE
            CALL FIELD.MULTI.DISPLAY
        END
    CASE FILE.TYPE = "I"
        CALL FIELD.INPUT
    CASE OTHERWISE
        CALL FIELD.DISPLAY
    END CASE
*------------------------------------------------------------------------
HANDLE.MESSAGE:
    BEGIN CASE
    CASE MESSAGE = ""
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
        BEGIN CASE
*
* GB9600525 Must be a PL category
*
        CASE AF = SC.SBR.REALLOWANCE.PL.CAT
            IF COMI THEN
                IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                    E ='SC.SSB.RG.50000.59999'
                    T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
                END
            END
*
* GB9600459 Must be a valid TAX or TAX.TYPE.CONDITION record.
*

        CASE AF = SC.SBR.FGN.CHG.TAX.CODE
            IF COMI THEN
                CALL IN2TAX("16", "TAX")
                LOCATE AF IN T.FIELDNO<1> SETTING POS THEN
                    T.ENRI<AF> = COMI.ENRI
                END
            END


        CASE AF=SC.SBR.PRE.ADVICE.TYPE
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.PRE.ADVICE.RUN:FM:"S",COMI,ENRIX)
            IF ETEXT > "" THEN
                E=ETEXT ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            IF ENRIX <> "Y" THEN
                E="SC.SSB.PREADVICE.TYPE"
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.FINAL.REDEMPTION:FM:".A",COMI,ENRIX)
            IF ETEXT > "" THEN
                E=ETEXT ; T.SEQU = "IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            IF ENRIX # "Y" THEN
                E = "SC.SSB.FINAL.REDEMPTION.FLG.NO"
                T.SEQU = "IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.ADVICE.TYPE
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.PRE.ADVICE.RUN:FM:"S",COMI,ENRIX)
            IF ETEXT > "" THEN
                E=ETEXT ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            IF ENRIX <> "NO" THEN
                E="SC.SSB.AN.ADVICE.TYPE"
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.FINAL.REDEMPTION:FM:".A",COMI,ENRIX)
            IF ETEXT > '' THEN
                E=ETEXT ; T.SEQU = "IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            IF ENRIX # 'Y' THEN
                E = "SC.SSB.FINAL.REDEMPTION.FLG.NO"
                T.SEQU = "IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.CL.FOR.CATEGORY
            IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                E="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.DP.FOR.CATEGORY
            IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                E="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.SEC.DR.TRANS.CODE
            CALL DBR("SC.TRA.CODE":FM:"1":FM:".A",COMI,TRANS.KEY)
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.DR.CODE:FM:".A",TRANS.KEY,CR.DR.CODE)
            IF ETEXT > "" OR COMI<> CR.DR.CODE THEN
                E="SC.SSB.INCORRECT.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.DEP.CR.TRANS.CODE
            CALL DBR("SC.TRA.CODE":FM:"1":FM:".A",COMI,TRANS.KEY)
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.CR.CODE:FM:".A",TRANS.KEY,CR.DR.CODE)
            IF ETEXT > "" OR COMI<> CR.DR.CODE THEN
                E="SC.SSB.INCORRECT.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
            VALID.CODE = ''
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.DR.CODE:FM:".A",TRANS.KEY,VALID.CODE)
            IF VALID.CODE <> R.NEW(SC.SBR.SEC.DR.TRANS.CODE) THEN
                E = 'SC.SSB.TRANSACTION.CODES.MISMATCH' ; T.SEQU = 'IFLD' ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.CL.FOR.CR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                E="SC.SSB.INVALID.CR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.DP.FOR.DR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                E="SC.SSB.INVALID.DR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.CL.CHG.CATEGORY
            IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                E="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.EXCHANGE.PL.CR.CD
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                E="SC.SSB.INVALID.CR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.EXCHANGE.PL.DB.CD
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                E="SC.SSB.INVALID.DR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.EXCHANGE.PL.CAT
            IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                E="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF=SC.SBR.DP.CHG.CATEGORY
            IF COMI < PL.CAT.LOW OR COMI > PL.CAT.HIGH THEN
                E="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.CL.CHG.CR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                E="SC.SSB.INVALID.CR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        CASE AF = SC.SBR.DP.CHG.DR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,COMI,REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                E="SC.SSB.INVALID.DR.CODE" ; T.SEQU="IFLD" ; CALL ERR ; GOTO FIELD.DISPLAY.OR.INPUT
            END
        END CASE
*========================================================================
        IF T.SEQU <> "" THEN
            T.SEQU <-1> = A+1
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
            AF=SC.SBR.PRE.ADVICE.TYPE
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.PRE.ADVICE.RUN:FM:"S",R.NEW(AF),ENRIX)
            IF ETEXT > "" THEN
                CALL STORE.END.ERROR
            END
            IF ENRIX <> "Y" THEN
                ETEXT="SC.SSB.PREADVICE.TYPE"
                CALL STORE.END.ERROR
            END
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.FINAL.REDEMPTION:FM:".A",R.NEW(AF),ENRIX)
            IF ETEXT > '' THEN
                CALL STORE.END.ERROR
            END
            IF ENRIX # 'Y' THEN
                ETEXT = "SC.SSB.FINAL.REDEMPTION.FLG.NO"
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.ADVICE.TYPE
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.PRE.ADVICE.RUN:FM:"S",R.NEW(AF),ENRIX)
            IF ETEXT > "" THEN
                CALL STORE.END.ERROR
            END
            IF ENRIX <> "NO" THEN
                ETEXT="SC.SSB.AN.ADVICE.TYPE"
                CALL STORE.END.ERROR
            END
            CALL DBR("REDEMPTION.TYPE":FM:SC.RED.FINAL.REDEMPTION:FM:".A",R.NEW(AF),ENRIX)
            IF ETEXT > '' THEN
                CALL STORE.END.ERROR
            END
            IF ENRIX # 'Y' THEN
                ETEXT = "SC.SSB.FINAL.REDEMPTION.FLG.NO"
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.CL.FOR.CATEGORY
            IF R.NEW(AF) < PL.CAT.LOW OR R.NEW(AF) > PL.CAT.HIGH THEN
                ETEXT="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.DP.FOR.CATEGORY
            IF R.NEW(AF) < PL.CAT.LOW OR R.NEW(AF) > PL.CAT.HIGH THEN
                ETEXT="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.SEC.DR.TRANS.CODE
            CALL DBR("SC.TRA.CODE":FM:"1":FM:".A",R.NEW(AF),TRANS.KEY)
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.DR.CODE:FM:".A",TRANS.KEY,CR.DR.CODE)
            IF ETEXT > "" OR R.NEW(AF)<> CR.DR.CODE THEN
                ETEXT ="SC.SSB.INCORRECT.CODE"
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.DEP.CR.TRANS.CODE
            CALL DBR("SC.TRA.CODE":FM:"1":FM:".A",R.NEW(AF),TRANS.KEY)
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.CR.CODE:FM:".A",TRANS.KEY,CR.DR.CODE)
            IF ETEXT > "" OR R.NEW(AF)<> CR.DR.CODE THEN
                ETEXT ="SC.SSB.INCORRECT.CODE"
                CALL STORE.END.ERROR
            END
            CALL DBR("SC.TRANS.TYPE":FM:SC.TRN.SECURITY.DR.CODE:FM:".A",TRANS.KEY,VALID.CODE)
            IF VALID.CODE <> R.NEW(SC.SBR.SEC.DR.TRANS.CODE) THEN
                ETEXT ='SC.SSB.TRANSACTION.CODES.MISMATCH'
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.CL.FOR.CR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                ETEXT ="SC.SSB.INVALID.CR.CODE"
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.DP.FOR.DR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                ETEXT ="SC.SSB.INVALID.DR.CODE"
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.EXCHANGE.PL.CR.CD
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                ETEXT ="SC.SSB.INVALID.CR.CODE"
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.EXCHANGE.PL.DB.CD
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                ETEXT ="SC.SSB.INVALID.DR.CODE"
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.CL.CHG.CATEGORY
            IF R.NEW(AF) < PL.CAT.LOW OR R.NEW(AF) > PL.CAT.HIGH THEN
                ETEXT="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.EXCHANGE.PL.CAT
            IF R.NEW(AF) < PL.CAT.LOW OR R.NEW(AF) > PL.CAT.HIGH THEN
                ETEXT="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                CALL STORE.END.ERROR
            END
            AF=SC.SBR.DP.CHG.CATEGORY
            IF R.NEW(AF) < PL.CAT.LOW OR R.NEW(AF) > PL.CAT.HIGH THEN
                ETEXT="SC.SSB.BETWEEN":FM:PL.CAT.LOW:VM:' - '
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.CL.CHG.CR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'CREDIT' THEN
                ETEXT="SC.SSB.INVALID.CR.CODE"
                CALL STORE.END.ERROR
            END
            AF = SC.SBR.DP.CHG.DR.CODE
            REPLY = ''
            CALL DBR('TRANSACTION':FM:AC.TRA.DEBIT.CREDIT.IND,R.NEW(AF),REPLY)
            IF ETEXT > "" OR REPLY # 'DEBIT' THEN
                ETEXT="SC.SSB.INVALID.DR.CODE"
                CALL STORE.END.ERROR
            END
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
        CALL AUTH.RECORD.WRITE
        IF MESSAGE = "ERROR" THEN
            GOTO FIELD.DISPLAY.OR.INPUT
        END
    END CASE
    GOTO ID.INPUT
*************************************************************************
END
