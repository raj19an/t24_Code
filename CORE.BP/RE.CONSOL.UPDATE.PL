*-----------------------------------------------------------------------------
* <Rating>41</Rating>
*-----------------------------------------------------------------------------
* Version 9 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
* Version 1 released on 11/02/86
*
**************************************************************************
*
    SUBROUTINE RE.CONSOL.UPDATE.PL(YPARAMS.CON)
*
**************************************************************************

*
* Modifications
* 03/03/03 - BG_100003789
*            Do not update link
* 03/04/03 - EN_10001669
*            Update the link if RE.CONSOL.PROFIT is not updated at a
*            detail level
*24/07/03 - EN_10001906
*           READ statement is changed to READU in order to lock
*           records
* 20/12/06 - EN_10003112
*            PL.CLOSE.OUT Improvement, the following check is done:
*            If running PL.CLOSE.OUT, then
*               If Last Update.date is not eq to Processing date in PL.CLOSE.PARAMETER then
*                    update balance and movements and set the last update date as processing date.
*               Otherwise
*                    Update movements only
*               end
*            Otherwise
*              Current processing
*            end
* 23/04/07 - BG_100013447
*            Change of field name
*
*************************************************************************
*
*
    $INSERT I_EQUATE
    $INSERT I_COMMON
    $INSERT I_F.CONSOLIDATE.PRFT.LOSS
    $INSERT I_F.PL.CLOSE.PARAMETER

*
**************************************************************************
*
* This subroutine will update the 'CONSOLIDATION.PRFT.LOSS' file
* the update parameters are passed in 'YPARAMS.CON'
*
    GOSUB INITIALISE

    GOSUB UPDATE.CONSOLIDATE.PL

    IF YPARAMS.CON<7> THEN
        GOSUB UPDATE.LINK.FILE
    END

    RETURN
*
**************************************************************************
*
INITIALISE:
*
    YTYPE = YPARAMS.CON<2>
    YCOUNT = ''
    YTEMP.FLD = ''
    MAX.FIELDS = 200
*
    YFILE = "F.CONSOLIDATE.PRFT.LOSS" ; YF.CON = ""
    CALL OPF(YFILE,YF.CON)
*
    YFILE.CONSOL = "F.RE.CONSOL.PROFIT" ; YF.RE.CONSOL = ""
    CALL OPF(YFILE.CONSOL,YF.RE.CONSOL)


    R.PLC.PARAM = ""
    ERR.MSG = ""
    CALL RE.GET.PL.CLOSE.PARAMETER(ID.COMPANY,R.PLC.PARAM,ERR.MSG)

    PL.CLOSE.RUN = R.PLC.PARAM<PL.PAR.CLOSE.OUT.RUN>
    IF PL.CLOSE.RUN EQ 'Y' THEN
        YID.DATE = R.PLC.PARAM<PL.PAR.PROCESSING.DATE>
    END ELSE
        YID.DATE = TODAY
    END
    RETURN
*
**************************************************************************
*
UPDATE.CONSOLIDATE.PL:
*
* Check if record already exists for key passed, initialise
* record if not found.
*
    YKEY.CON = YPARAMS.CON<1>

* READ YR.CON FROM YF.CON,YKEY.CON ELSE YR.CON = ""
*EN_10001906 S
    READU YR.CON FROM YF.CON,YKEY.CON ELSE
        YR.CON = ""
    END
*EN_10001906 E

    IF YR.CON = "" THEN
        YR.CON<RE.PTL.DATE.LAST.UPDATE> = YID.DATE
        Y.TEMP.KEY.CON = YKEY.CON
        CONVERT '.' TO FM IN Y.TEMP.KEY.CON

        FOR Y.KEY.FIELD.NO = 1 TO 13
            YR.CON<Y.KEY.FIELD.NO> = Y.TEMP.KEY.CON<Y.KEY.FIELD.NO>
        NEXT Y.KEY.FIELD.NO

    END

    IF YR.CON<RE.PTL.DATE.LAST.UPDATE> <> YID.DATE THEN
*
* Accumulate balances for old last movement date
*
        YAV = 1
        LOOP UNTIL YR.CON<RE.PTL.CURRENCY,YAV> = "" DO
            IF YR.CON<RE.PTL.CURRENCY> <> LCCY THEN
                YR.CON<RE.PTL.CCY.BALANCE,YAV> = YR.CON<RE.PTL.CCY.BALANCE,YAV> + YR.CON<RE.PTL.CCY.DEBIT.MVE,YAV> + YR.CON<RE.PTL.CCY.CREDT.MVE,YAV>
                YR.CON<RE.PTL.CCY.DEBIT.MVE,YAV> = ""
                YR.CON<RE.PTL.CCY.CREDT.MVE,YAV> = ""
            END
            YR.CON<RE.PTL.BALANCE,YAV> = YR.CON<RE.PTL.BALANCE,YAV> + YR.CON<RE.PTL.DEBIT.MOVEMENT,YAV> + YR.CON<RE.PTL.CREDIT.MOVEMENT,YAV>
            YR.CON<RE.PTL.DEBIT.MOVEMENT,YAV> = ""
            YR.CON<RE.PTL.CREDIT.MOVEMENT,YAV> = ""
            YAV = YAV + 1
        REPEAT
        YR.CON<RE.PTL.DATE.LAST.UPDATE> = YID.DATE
    END
*************************************************************************
****  Add this movement's amounts according to currency code         ****
*************************************************************************
    LOCATE YPARAMS.CON<2> IN YR.CON<RE.PTL.CURRENCY,1> BY "AL" SETTING YLOC.CON ELSE
        YR.CON = INSERT(YR.CON,RE.PTL.CURRENCY,YLOC.CON,0,YPARAMS.CON<2>)

        FOR YAF = RE.PTL.BALANCE TO RE.PTL.CCY.BALANCE.YTD
            YR.CON = INSERT(YR.CON,YAF,YLOC.CON,0,"")
        NEXT YAF

        CALL RE.UPDT.PRFT.LINE.CONT(YKEY.CON,YPARAMS.CON<2>,"")
    END
    YR.CON<RE.PTL.DEBIT.MOVEMENT,YLOC.CON> = YR.CON<RE.PTL.DEBIT.MOVEMENT,YLOC.CON> + YPARAMS.CON<3>
    YR.CON<RE.PTL.CREDIT.MOVEMENT,YLOC.CON> = YR.CON<RE.PTL.CREDIT.MOVEMENT,YLOC.CON> + YPARAMS.CON<4>
    YR.CON<RE.PTL.CCY.DEBIT.MVE,YLOC.CON> = YR.CON<RE.PTL.CCY.DEBIT.MVE,YLOC.CON> + YPARAMS.CON<5>
    YR.CON<RE.PTL.CCY.CREDT.MVE,YLOC.CON> = YR.CON<RE.PTL.CCY.CREDT.MVE,YLOC.CON> + YPARAMS.CON<6>

    FOR YAF = RE.PTL.BALANCE TO RE.PTL.CCY.BALANCE.YTD
        IF YR.CON<YAF,YLOC.CON> = 0 THEN YR.CON<YAF,YLOC.CON> = ""
    NEXT YAF



    WRITE YR.CON ON YF.CON,YKEY.CON

    RETURN
*
*
**************************************************************************
*
UPDATE.LINK.FILE:
*
* Update Profit & Loss link file, first
* check for existence of sequence record
*
    YID.CONSOL.MAIN = YKEY.CON:'.':YPARAMS.CON<2>:'.':YID.DATE
    YID.CONSOL = YID.CONSOL.MAIN

    TEMP.FLD = YPARAMS.CON<7>
    CONVERT VM TO FM IN TEMP.FLD
    SEQUENCE.NO = 0

    LOOP

        GOSUB READ.CONS.REC

        IF NOT(SEQUENCE.NO) THEN
            ORIG.SEQ.NO = YREC.CONSOL<1>
            SEQUENCE.NO = ORIG.SEQ.NO
            IF NOT(SEQUENCE.NO) THEN
                SEQUENCE.NO = 1
            END
        END ELSE
            SEQUENCE.NO += 1
        END

        NEW.ENTS = COUNT(TEMP.FLD,FM) + 1
        CURR.ENTS = COUNT(YREC.CONSOL,FM) + 1

        IF (NEW.ENTS + CURR.ENTS) < MAX.FIELDS THEN
            IF YREC.CONSOL THEN
                YREC.CONSOL := FM:TEMP.FLD
            END ELSE
                YREC.CONSOL = '0':FM:TEMP.FLD
            END
            TEMP.FLD = ''
        END ELSE
            CNT = COUNT(YREC.CONSOL,FM)
            FOR I = CNT TO MAX.FIELDS
                YREC.CONSOL = INSERT(YREC.CONSOL,1,0,0,TEMP.FLD<1>)
                TEMP.FLD = DELETE(TEMP.FLD,1,0,0)
            NEXT I
        END

        WRITE YREC.CONSOL ON YF.RE.CONSOL, YID.CONSOL

    UNTIL NOT(TEMP.FLD)
        YID.CONSOL = YID.CONSOL.MAIN:';':SEQUENCE.NO
    REPEAT
*
* If gone over two hundread fields then write back new sequence number
* to first sequence record( ie. record without sequence number).
*
    SEQUENCE.NO -= 1
    IF SEQUENCE.NO NE ORIG.SEQ.NO THEN
        YID.CONSOL = YID.CONSOL.MAIN
        GOSUB READ.CONS.REC
        YREC.CONSOL<1> = SEQUENCE.NO
        WRITE YREC.CONSOL TO YF.RE.CONSOL, YID.CONSOL.MAIN
    END

    RETURN
*
*************************************************************************
*
READ.CONS.REC:
*
    LOOP
        READU YREC.CONSOL FROM YF.RE.CONSOL, YID.CONSOL LOCKED
            V$LOCK = 1
            TEXT = 'FILE ':YFILE.CONSOL:' ID = ':YID.CONSOL
            CALL LCK

        END THEN
            V$LOCK = ''
        END ELSE
            YREC.CONSOL = ''
            V$LOCK = ''
        END
    UNTIL NOT(V$LOCK)
    REPEAT

    RETURN
*
**************************************************************************
*
FATAL.ERROR:
*
    TEXT = E ; CALL FATAL.ERROR("RE.CONSOL.UPDATE")
*
*************************************************************************
*
END
