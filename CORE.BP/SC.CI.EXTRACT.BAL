* Version 24 22/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>906</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.CI.EXTRACT.BAL
*
* PIF GB9200967; Changed Average Price calculation to calculate for
* "NEW.SECURITY" Capital Increase records as well as "WITH.RIGHTS".
* (Pete 09/11/92)
*
*------------------------------------------------------------------------
*
* THIE FUNCTION OF THIS PROGRAM IS TO ESTABLISH THE SECURITY BALANCES
* OF ALL CLIENTS HOLDING THE SECURITY PRIOR TO THE DATE SUBSCRIPTION
* FROM.
* THE ESTABLISHED BALANCES WILL BE OUTPUT TO THE CAPITAL INCREASE
* DETAILS FILE ALONG WITH OTHER EXTRACTED INFORMATION. THIS FILE
* IS FURTHER PROCESSED BY PROGRAM CI5300
*
*-----------------------------------------------------------------------
*29/02/20000 - GB0000217
*              Removes Validation which checks for 3 decimals ,
*              replaced with IN2NOMAMT which takes care upto 6
*              decimals.
*
*06/04/2001  - GB0100879
*             Varible SUBSCRIBE.NO spelt wrongly at two places.
*
*28/02/2001 - GB0100224
*             Add the sub account as the 7th element of the
*             key of CAPTL.INCREASE.CUS
*
* 23/09/02 - EN_10001214
*            Conversion of error messages to error codes.
*
* 22/01/03 - CI_10006346
*            Check on dealer book field in SC.STD.STOCK.DIV to see
*            if CAPTL.INCREASE.CUS has to be generated
*            only for dealer book or not.
*
* 24/12/04 - EN_10002382
*            SC Phase I Non stop Processing.
*
* 21/04/05 - GLOBUS_EN_10002479
*            Remove pos.con.sec
*
* 10/05/06 - GLOBUS_EN_10002900
*            SC Parameter records to be read using EB.READ.PARAMETER
*
* 22/08/06 - GLOBUS_EN_10003050
*            Removal of -777 & -999 SECURITY.POSITION records
*
* 22/02/07 - EN_10003206
*            Securities DAS Phase II (Product: SC)
*            Call(s) to SC.GET.SECURITY.POSITION.LIST
*            replaced by DAS() calls in core routines
*
* 11/12/07 - BG_100016267
*            Crash while authorising CAPTL INCREASE DET
*
* 20/07/10 - 68871: Amend SC routines to use the Customer Service API's
*
* 31/01/11 - Task 126521
*            Change the call to service operation exists to checkExists.
*
*********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.CAPTL.INCREASE.DET
    $INSERT I_F.NOMINEE.CODE
    $INSERT I_F.COMPANY
    $INSERT I_F.CAPTL.INCREASE.TYP
    $INSERT I_F.CAPTL.INCREASE.CUS
    $INSERT I_F.USER
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.PRICE.TYPE
    $INSERT I_F.SC.TRANS.TYPE
    $INSERT I_F.SECURITY.TRANS
    $INSERT I_F.SECURITY.POSITION
    $INSERT I_F.SC.STD.CAPTL.INCR
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.SECURITY.POSITION
    $INSERT I_CustomerService_Exists    
***************************************************************
    GOSUB OPEN.FILE
    GOSUB READ.REC
    GOSUB PROCESS
    RETURN
*--------
READ.REC:
*--------
*****************************************
* FIND SECURITY NO. & DEPOSITORY NO.
*****************************************
    SEC.NO = FIELD(ID.NEW,".",1)
    DEP.NO = FIELD(ID.NEW,".",2)
    REQ.TYPE = FIELD(ID.NEW,".",3)
    DATE.FROM = FIELD(ID.NEW,".",4)
    DETAILS.CREATED = 0
*****************************************
* READ CAPITAL INCREASE REQUEST TYPE RECORD
*****************************************
    READ CITREC FROM F.CIT, REQ.TYPE ELSE
        E = "SC.RTN.REC.NO.FOUND.ON.FILE.CAPTL.INCREASE.TYP":FM:REQ.TYPE:VM:"CAPTL.INCREASE.TYP"
        GOSUB BRK
    END
*****************************************
* READ SECURITY MASTER RECORD
*****************************************
    READ SMREC FROM F.SECM, SEC.NO ELSE
        E = "SC.RTN.REC.NOT.FOUND.ON.FILE.SECURITY.MASTER":FM:SEC.NO:VM:"SECURITY.MASTER"
        GOSUB BRK
    END
*********************
* GET SECURITY.POSITION KEYS
*********************

   RETURNED.LIST    = dasSecurityPositionCustomerSecurity ; * EN_10003206 S
   THE.ARGS         = ID.COMPANY
   THE.ARGS<2>      = SEC.NO
   DAS.TABLE.SUFFIX = ""

   CALL DAS('SECURITY.POSITION', RETURNED.LIST, THE.ARGS, DAS.TABLE.SUFFIX)
   IF E THEN
     RETURNED.LIST = ""
   END                                                    ; * EN_10003206 E

   IF RETURNED.LIST = '' THEN          ;* EN_10002479
        E = "SC-NO.SECURITY.POSITION.SELECTED":FM:'SECURITY':VM:SEC.NO ; * EN_10003206 S/E
        GOSUB BRK
    END
    RETURN
*------------------------------------------------------------------------------
PROCESS:
*-------
*****************************************
* FOR ALL KEYS ON INDEX RECORD
*****************************************
    LOOP  ;* EN_10002479 s
        REMOVE SPCODE FROM RETURNED.LIST SETTING MORE.IDS
    WHILE SPCODE:MORE.IDS     ;* EN_10002479 e
        SECACC = FIELD(SPCODE,".",1)
        DEPNUM = FIELD(SPCODE,".",3)
        SUB.ACCOUNT = FIELD(SPCODE,'.',7)         ;*GB0100224
        IF DEP.NO <> "" AND DEP.NO <> DEPNUM THEN
            CONTINUE
        END
        GOSUB READ.SP.SAM

*CI_10006346 - S
        IF PROCESS.POSITION THEN
*CI_10006346 - E
*****************************************
* CHECK BANK MANAGED SECURITY POSITION
*****************************************
            IF SPREC<SC.SCP.NOMINEE.CODE> <> "" THEN
                REPLY = "" ; R.NOMINEE.CODE = '' ; YERR = ''
                CALL F.READ('F.NOMINEE.CODE',SPREC<SC.SCP.NOMINEE.CODE>,R.NOMINEE.CODE,'',YERR)
                REPLY = R.NOMINEE.CODE<SC.NOM.BANK.SUPERVISED>
                IF YERR <> "" THEN
                    E = YERR
                    GOSUB BRK
                END
                IF REPLY = "NO" THEN
                    CONTINUE
                END
            END
*****************************************
* READ SECURITY TRANSACTION HISTORY FILE
*****************************************

            CALL SC.READ.TRN.CON.DATE(SPCODE,HTLIST,READ.ERROR)
            IF READ.ERROR THEN
                GOTO OUTPUT.DET.RECS
            END

            LOOP    ;* EN_10002479 s
                REMOVE HOLDCODE FROM HTLIST SETTING MORE.HT
            WHILE HOLDCODE:MORE.HT      ;* EN_10002479 e
                DOT.POS = COUNT(HOLDCODE,'.')
                HTCODE = FIELD(HOLDCODE,".",DOT.POS,2)
                READ HTREC FROM F.TR$HIS, HTCODE ELSE
                    E = "SC.RTN.REC.NOT.FOUND.ON.FILE.F.SECURITY.TRANS":FM:HTCODE:VM:"F.SECURITY.TRANS"
                    GOSUB BRK
                END
*********************
* IGNORE REVERSALS
*********************
                IF HTREC<SC.SCT.REVERSAL.DATE> THEN
                    CONTINUE
                END
                GOSUB DR.CR.CODE
            REPEAT  ;* EN_10002479
*
            IF ETEXT THEN
                E = ETEXT ; GOSUB BRK
            END
*****************************************
* WRITE A CAPITAL INCREASE DETAIL RECORD
*****************************************
*--------------------
OUTPUT.DET.RECS:
*--------------------
*****************************************
* IF CALCULATED BALANCE IS 0 THEN IGNORE
*****************************************
            IF CLOSE.BAL = 0 THEN
                CONTINUE
            END
            IF CITREC<SC.CIT.CREDIT.SHORT> = 'Y' THEN
                IF CLOSE.BAL+0 GT 0 THEN
                    CONTINUE
                END
            END ELSE
                IF CLOSE.BAL+0 <= 0 THEN
                    CONTINUE
                END
            END
            IF CITREC<SC.CIT.CREDIT.SHORT> = 'Y' THEN
                CLOSE.BAL = CLOSE.BAL * (-1)
            END
            GOSUB GET.CUS.RATE
            GOSUB AVEG.PRICE
            GOSUB READ.PRICE.TYPE
            GOSUB CALC.SUSBCRIPTION
            GOSUB INSERT.FIELDS
*CI_10006346 - S
        END
*CI_10006346 - E

    REPEAT          ;* EN_10002479
    IF NOT(DETAILS.CREATED) THEN
        E ='SC.RTN.NO.DETAIL.RECORDS.HAVE.CREATED'
        IF LOCAL1 THEN
            GOSUB WRITE.EXCEPTION.LOG
        END ELSE
            L = 22 ; CALL ERR
        END
    END
    RETURN
*************************************************************************
*   UPDATE THE CONCAT.FILES
*************************************************************************
*--------------------
CONCAT.FILE.UPDATE:
*--------------------
    CALL CONCAT.FILE.UPDATE ("F.DET.CON.REQ",YID,YFIELD,"I","AR")
    RETURN
*=======================================================================*
* SUBROUTINE - WRITE.EXCEPTION.LOG - SETS UP 'STANDARD' EXCEPTION
*                                    LOG FILE ARRAY AND WRITES RECORD
*=======================================================================*
*--------------------
WRITE.EXCEPTION.LOG:
*--------------------
    TYPE = 'S'
    APP = 'SC'
    ROUTINE = ''
    MODULE = 'SC.EOD.RERUN'
    CODE = '120'
    VALUE = ''
    CURR.NUMBER = V-7
    FNAME = 'F.CAPTL.INCREASE.DET'
    FKEY = ID.NEW
    DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
    MESS = E
    CALL EXCEPTION.LOG(TYPE,APP,ROUTINE,MODULE,CODE,VALUE,FNAME,FKEY,CURR.NUMBER,MESS,DEPT)
    RETURN

*-----------------------------------------------------------------------------------------------------
********************
READ.SEC.POSITION:
********************

    REV1 = ''
    REV2 = ''
    REV3 = ''
    REV4 = ''
    READ.ERROR = ''
    SP.RECORD = ''
    SP.RECORD.ORG = ''

    CALL SC.READ.POSITION(SP.ID,LOCK.RECORD,PROCESS.MAIN.SP,REV1,REV2,SP.RECORD,SP.RECORD.ORG,READ.ERROR,REV3,REV4)

    RETURN
*********************
OPEN.FILE:
************
    FN.SECURITY.POSITION = 'F.SECURITY.POSITION'  ;* EN_10002479
    F.SEC.POS = ""
    CALL OPF(FN.SECURITY.POSITION,F.SEC.POS)      ;* EN_10002479
    F.CAP.REQ = ""
    CALL OPF("F.CAPTL.INCREASE.DET",F.CAP.REQ)
    F.CIT = ""
    CALL OPF("F.CAPTL.INCREASE.TYP",F.CIT)
    F.SECM = ""
    CALL OPF("F.SECURITY.MASTER",F.SECM)
    F.PTYP = ""
    CALL OPF ("F.PRICE.TYPE",F.PTYP)
    F.TR$HIS = ""
    CALL OPF("F.SECURITY.TRANS",F.TR$HIS)
    F.SEC.ACC = ""
    CALL OPF("F.SEC.ACC.MASTER",F.SEC.ACC)
    F.CONCAT = ""
    CALL OPF ("F.DET.CON.REQ",F.CONCAT)
    CCY.MKT = 1     ;* HARD CODE CURRENCY MARKET TO 1
    F.CI.DET = ""
    CALL OPF("F.CAPTL.INCREASE.CUS$NAU",F.CI.DET)
    F.PCJ = ""
    CALL OPF ("F.TRN.CON.DATE",F.PCJ)
*CI_10006346 - S
    F.SC.STD.CAPTL.INCR = ''
    CALL OPF('F.SC.STD.CAPTL.INCR',F.SC.STD.CAPTL.INCR)

    CAPTL.DEALER.BOOK = ''
    CALL EB.READ.PARAMETER('F.SC.STD.CAPTL.INCR','N','',R.SC.STD.CAPTL.INCR,'',F.SC.STD.CAPTL.INCR,ERR)
    CAPTL.DEALER.BOOK = R.SC.STD.CAPTL.INCR<SC.SCI.DEALER.BOOK>
*CI_10006346 - E
    RETURN
*------------------------------------------------------------------------------
READ.SP.SAM:
*-----------
*****************************************
* READ POSITION RECORD DEPOSITORY RECORD
*****************************************

    customerKey = DEPNUM
    exists = ''
    CALL CustomerService.checkExists(customerKey, exists) 
    IF NOT(exists<Exists.valid>) THEN
       E = "SC.RTN.REC.NOT.FOUND.ON.FILE.CU":FM:DEPNUM:VM:"CUSTOMER"
       GOSUB BRK
    END

*****************************************
* READ SECURITY POSITION RECORD
*****************************************
    SP.ID = SPCODE
    LOCK.RECORD = 0
    PROCESS.MAIN.SP = 0
    GOSUB READ.SEC.POSITION
    SPREC = SP.RECORD
    IF READ.ERROR THEN
        GOSUB BRK
    END
    CLOSE.BAL = SPREC<SC.SCP.CLOSING.BAL.NO.NOM>
    NOMINEE.CODE = FIELD(SPCODE,'.',4)
*****************************************
* READ SECURITY ACCOUNT MASTER RECORD
*****************************************
    READ SAREC FROM F.SEC.ACC, SECACC ELSE
        E = "SC.RTN.REC.NOT.FOUND.ON.FILE.SEC.ACC.MASTER":FM:SECACC:VM:"SEC.ACC.MASTER"
        GOSUB BRK
    END
*CI_10006346 - S
    PROCESS.POSITION = ""     ;* Set if to be processed
    IF CAPTL.DEALER.BOOK = 'Y' THEN
        IF SAREC<SC.SAM.DEALER.BOOK> THEN
            PROCESS.POSITION = 1
        END
    END ELSE
        PROCESS.POSITION = 1
    END
    RETURN
*------------------------------------------------------------------------------
DR.CR.CODE:
*----------
*****************************************
* CONVERT DATES  TO INTERNAL FOR COMPARISON
*****************************************
    I.TRDATE = HTREC<SC.SCT.TRADE.DATE>
    I.SFDATE = DATE.FROM
*****************************************
* OBTAIN TRANSACTION TYPE DR/CR CODES
*****************************************
    TRANS.KEY = '' ; CR.CODE = '' ; DR.CODE = '' ; R.TRA.CODE = '' ; YERR = ''
    CALL F.READ('F.SC.TRA.CODE',HTREC<SC.SCT.TRANS.TYPE>,R.TRA.CODE,'',YERR)
    TRANS.KEY = R.TRA.CODE<SC.TRN.SECURITY.DR.CODE>
    IF YERR THEN
        E = YERR ; GOSUB BRK
    END
    R.TRANS.TYPE = '' ; YERR1 = ''
    CALL F.READ('F.SC.TRANS.TYPE',TRANS.KEY,R.TRANS.TYPE,'',YERR1)
    DR.CODE = R.TRANS.TYPE<SC.TRN.SECURITY.DR.CODE>
    CR.CODE = R.TRANS.TYPE<SC.TRN.SECURITY.CR.CODE>
    IF YERR1 THEN
        E = YERR1 ; GOSUB BRK
    END
    BEGIN CASE
    CASE HTREC<SC.SCT.DATE.UPDATED> = ''
        IF HTREC<SC.SCT.TRANS.TYPE> = DR.CODE THEN
            CLOSE.BAL = CLOSE.BAL + HTREC<SC.SCT.NO.NOMINAL.TOTAL>    ;* SUBTRACT TRANSACTION NO/NOM TOTAL
        END ELSE
            CLOSE.BAL = CLOSE.BAL - HTREC<SC.SCT.NO.NOMINAL.TOTAL>    ;* ADD TRANSACTION NO/NOM TOTAL
        END
    CASE I.TRDATE > I.SFDATE AND HTREC<SC.SCT.TRANS.TYPE> = DR.CODE
*********************
* DEBIT TRANSACTION
*********************
        CLOSE.BAL = CLOSE.BAL + HTREC<SC.SCT.NO.NOMINAL.TOTAL>        ;* SUBTRACT TRANSACTION NO/NOM TOTAL
    CASE I.TRDATE > I.SFDATE AND HTREC<SC.SCT.TRANS.TYPE> = CR.CODE
*********************
* CREDIT TRANSACTION
*********************
        CLOSE.BAL = CLOSE.BAL - HTREC<SC.SCT.NO.NOMINAL.TOTAL>        ;* ADD TRANSACTION NO/NOM TOTAL
    END CASE
    RETURN
*------------------------------------------------------------------------------
GET.CUS.RATE:
*------------
*********************
* GET CUSTOMER NUMBER
*********************
    REC = ""
    REC = REPLACE(REC,1,0,0,R.NEW(SC.CIR.SEC.SHORT.NAME))
    REC = REPLACE(REC,2,0,0,DEPNUM)
    REC = REPLACE(REC,3,0,0,SAREC<SC.SAM.REFERENCE.CURRENCY>)
*****************************************
* GET BASE/REFERENCE EXCHANGERATE
*****************************************
    IF SAREC<SC.SAM.REFERENCE.CURRENCY> <> R.COMPANY(EB.COM.LOCAL.CURRENCY) THEN
        D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
        TMP.AMT = 100
        CALL EXCHRATE (CCY.MKT,SAREC<SC.SAM.REFERENCE.CURRENCY>,TMP.AMT,R.COMPANY(EB.COM.LOCAL.CURRENCY),TMP,D1,D2,D3,D4,RET.CODE)
        IF ETEXT <> "" THEN
            E = ETEXT
            GOSUB BRK
        END
        IF RET.CODE<2> <> "" THEN
            E ="SC.RTN.RATE.OUT.TOL.1"
            GOSUB BRK
        END
    END ELSE
        D2 = 1
    END
    REC = REPLACE(REC,SC.CID.REF.BASE.EXCH.RATE,0,0,D2)
    REC = REPLACE(REC,SC.CID.SECURITIES.ACCOUNT,0,0,SECACC)
    REC = REPLACE(REC,SC.CID.SECURITY.BALANCE,0,0,CLOSE.BAL)
    REC = REPLACE(REC,SC.CID.NUMBER.RIGHTS,0,0,"0")
    REC = REPLACE(REC,SC.CID.SUBSCRIBE.NUMBER,0,0,"0")
    REC = REPLACE(REC,SC.CID.ROUNDED.UP.NUMBER,0,0,"0")
    REC = REPLACE(REC,SC.CID.PURCHASE.NUMBER,0,0,"0")
    REC = REPLACE(REC,SC.CID.ROUNDED.DOWN.NUMB.,0,0,"0")
    REC = REPLACE(REC,SC.CID.SELL.NUMBER,0,0,"0")
    REC = REPLACE(REC,SC.CID.SELL.INDICATOR,0,0,"Y")
    REC = REPLACE(REC,SC.CID.ADVICE.PRINT.FLAG,0,0,CITREC<SC.CIT.ADVICE>)
    REC = REPLACE(REC,SC.CID.REQUEST.DEPOSITORY,0,0,DEP.NO)
    DID = FIELD(ID.NEW,".",1):".":DEPNUM:".":FIELD(ID.NEW,".",3,2):".":SECACC:".":NOMINEE.CODE
    DID := '.':SUB.ACCOUNT    ;*GB0100224
    RETURN
*------------------------------------------------------------------------------
AVEG.PRICE:
*---------
*****************************************
* CALCULATE AVERAGE PRICE
*****************************************
    IF R.NEW(SC.CIR.RATIO.NEW.SHARES) AND R.NEW(SC.CIR.RATIO.OLD.SHARES) THEN
        NEW.OLD.RATIO = CLOSE.BAL * R.NEW(SC.CIR.RATIO.NEW.SHARES) / R.NEW(SC.CIR.RATIO.OLD.SHARES)
    END ELSE
        NEW.OLD.RATIO = 0
    END
    IF R.NEW(SC.CIR.NUMBER.RIGHTS) AND R.NEW(SC.CIR.NUMBER.OLD.SHARES) THEN
        RIGHTS.OLD.RATIO = CLOSE.BAL * R.NEW(SC.CIR.NUMBER.RIGHTS) / R.NEW(SC.CIR.NUMBER.OLD.SHARES)
    END ELSE
        RIGHTS.OLD.RATIO = 0
    END
    BEGIN CASE
    CASE CITREC<SC.CIT.WITH.RIGHTS> = 'NO' AND CITREC<SC.CIT.DEFAULT.TO.SEC.NO> = 'Y'     ;* NEW.SECURITY
        NET.POSN = CLOSE.BAL + ABS(NEW.OLD.RATIO-RIGHTS.OLD.RATIO)
        AVG.PRICE = SPREC<SC.SCP.COST.INVST.SEC.CCY> / NET.POSN
    CASE 1
        AVG.PRICE = 0
    END CASE
    RETURN
*------------------------------------------------------------------------------
READ.PRICE.TYPE:
*---------------
*****************************************
* READ PRICE TYPE RECORD
*****************************************
    READ PTYPREC FROM F.PTYP, SMREC<SC.SCM.PRICE.TYPE> ELSE
        E = "SC.RTN.REC.NOT.FOUND.ON.FILE.PRICE.TYPE":FM:SMREC<SC.SCM.PRICE.TYPE>:VM:"PRICE.TYPE"
        GOSUB BRK
    END
    IF PTYPREC<SC.PRT.PERCENTAGE> = "Y" THEN
        AVG.PRICE = AVG.PRICE * 100
    END
*
    IF ETEXT THEN
        E = ETEXT ; GOSUB BRK
    END
    REC<SC.CID.AVERAGE.PRICE> = AVG.PRICE
    RETURN
*------------------------------------------------------------------------------
CALC.SUSBCRIPTION:
*------------------
*************************************************************
* CI5300 - CALCULATE CAPITAL INCREASE SUBSCRIPTION DETAILS
*************************************************************
*
* THE FUNCTION OF THIS PROGRAM IS TO CALCULATE THE SUBSCRIPTION DETAILS
* - THE RIGHTS DUE TO EACH CLIENT.
*
* CHECK CALCULATE SUBSCRIPTION DETAILS INDICATOR
* GB0000217(START)
    IF CITREC<SC.CIT.CALC.SUBS.DETAILS> = "Y" THEN
        SUBSCRIBE.NO = (CLOSE.BAL * R.NEW(SC.CIR.RATIO.NEW.SHARES))/R.NEW(SC.CIR.RATIO.OLD.SHARES)
        IF SMREC<SC.SCM.TRADING.UNITS> THEN
            TRADING.DECS = LEN(FIELD(SMREC<SC.SCM.TRADING.UNITS>,'.',2))
            IF TRADING.DECS THEN
                DEC.CONV ='MD':TRADING.DECS
                SUBSCRIBE.NO = OCONV(ICONV(SUBSCRIBE.NO,DEC.CONV),DEC.CONV)     ;* GB0100879
            END ELSE
                DEC.CONV = 'MD0'
                SUBSCRIBE.NO = OCONV(ICONV(SUBSCRIBE.NO,'MD6'),'MD6') ;* GB0100879
            END
        END ELSE
            SUBSCRIBE.NO = OCONV(ICONV(SUBSCRIBE.NO,'MD6'),'MD6')
        END
*GB0000217(END)
*****************************************
* CHECK WITH RIGHTS INDICATOR
*****************************************
        IF CITREC<SC.CIT.WITH.RIGHTS> = "Y" THEN
            NUMBER.RIGHTS = (CLOSE.BAL * R.NEW(SC.CIR.NUMBER.RIGHTS)) / R.NEW(SC.CIR.NUMBER.OLD.SHARES)
            RIGHT.UNITS = '' ; R.SECURITY.MASTER = '' ; YERR2 = ''
            CALL F.READ('F.SECURITY.MASTER',R.NEW(SC.CIR.RIGHT.NO),R.SECURITY.MASTER,'',YERR2)
            RIGHTS.UNITS = R.SECURITY.MASTER<SC.SCM.TRADING.UNITS>
            IF RIGHT.UNITS THEN
                NUMBER.RIGHTS = FMT(NUMBER.RIGHTS,'R0')
                X = NUMBER.RIGHTS / RIGHT.UNITS
                Y = FMT(X,'R0')
                NUMBER.RIGHTS = ABS(RIGHT.UNITS * Y)
            END ELSE
                NUMBER.RIGHTS = OCONV(ICONV(NUMBER.RIGHTS,'MD6'),'MD6')
            END
            IF RIGHT.UNITS THEN
                DC = 'MD2'
                NUMBER.RIGHTS = OCONV(ICONV(NUMBER.RIGHTS,DC),DC)
            END ELSE
                NUMBER.RIGHTS = OCONV(ICONV(NUMBER.RIGHTS,'MD6'),'MD6')
            END
            REC<SC.CID.NUMBER.RIGHTS> = NUMBER.RIGHTS
*************************************************************
* CHECK SUBSCRIBE NUMBER HAS FRACTIONAL DIGITS
*************************************************************
            IF (FIELD(REC<SC.CID.SUBSCRIBE.NUMBER>,".",2)+0) > 0 THEN
                REC<SC.CID.ROUNDED.UP.NUMBER> = FIELD(REC<SC.CID.SUBSCRIBE.NUMBER>,".",1) + 1
*
                A = REC<SC.CID.ROUNDED.UP.NUMBER> * (R.NEW(SC.CIR.RATIO.OLD.SHARES)/ R.NEW(SC.CIR.RATIO.NEW.SHARES))
                B = A - REC<SC.CID.SECURITY.BALANCE>
                IF B > 0 AND B < 1 THEN
                    B = 1
                END
*
                PURCHASE.NUMBER = ABS(OCONV(ICONV(B,'MD0'),'MD0'))
                REC<SC.CID.PURCHASE.NUMBER> = PURCHASE.NUMBER
                REC<SC.CID.ROUNDED.DOWN.NUMB.> = FIELD(REC<SC.CID.SUBSCRIBE.NUMBER>,".",1)
*
                A = REC<SC.CID.ROUNDED.DOWN.NUMB.> * (R.NEW(SC.CIR.RATIO.OLD.SHARES)/ R.NEW(SC.CIR.RATIO.NEW.SHARES))
                B = REC<SC.CID.SECURITY.BALANCE> - A
                IF B > 0 AND B < 1 THEN
                    B = 1
                END
*
                SELL.NUMBER = ABS(OCONV(ICONV(B,'MD0'),'MD0'))
                REC<SC.CID.SELL.NUMBER> = SELL.NUMBER
            END
        END
** GB9500176
** New Cost of Position must be the same as original Security Cost of Posn
*
        IF CITREC<SC.CIT.CALC.SUBS.DETAILS> = "Y" THEN
            IF CITREC<SC.CIT.CALCULATE.RIGHT> = 'Y' THEN
                NOMINAL = REC<SC.CID.NUMBER.RIGHTS>
            END ELSE
                NOMINAL = REC<SC.CID.SUBSCRIBE.NUMBER>
            END
        END ELSE
            IF CITREC<SC.CIT.CALCULATE.RIGHT> = 'Y' THEN
                NOMINAL = REC<SC.CID.NUMBER.RIGHTS>
            END ELSE
                NOMINAL = REC<SC.CID.SECURITY.BALANCE>
            END
        END
        IF CITREC<SC.CIT.WITH.RIGHTS> = 'NO' AND CITREC<SC.CIT.DEFAULT.TO.SEC.NO> = 'Y' THEN        ;* NEW.SECURITY
            IF NOMINAL THEN
                AVG.PRICE = SPREC<SC.SCP.COST.INVST.SEC.CCY> / NOMINAL
            END ELSE
                AVG.PRICE = 0
            END
            IF PTYPREC<SC.PRT.PERCENTAGE> = "Y" THEN
                AVG.PRICE = AVG.PRICE * 100
            END
            REC<SC.CID.AVERAGE.PRICE> = AVG.PRICE
        END
** End of GB9500176 Patch
*
    END
    RETURN
*------------------------------------------------------------------------------
INSERT.FIELDS:
*-------------
*************************************************************
* INSERT HERE CODE TO PUT DIETER RECORD STATUS 9 ATTRIBUTES
*************************************************************
    REC = REPLACE(REC,SC.CID.RECORD.STATUS,0,0,"INAU")
    REC = REPLACE(REC,SC.CID.CURR.NO,0,0,"1")
    REC = REPLACE(REC,SC.CID.INPUTTER,0,0,TEXT)
    TIME.STAMP = TIMEDATE()
    X = R.DATES(1)[3,6]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
    REC = REPLACE(REC,SC.CID.DATE.TIME,0,0,X)
    REC = REPLACE(REC,SC.CID.AUTHORISER,0,0,"")
    REC = REPLACE(REC,SC.CID.CO.CODE,0,0,ID.COMPANY)
    REC = REPLACE(REC,SC.CID.DEPT.CODE,0,0,R.USER<EB.USE.DEPARTMENT.CODE>)
    CALL F.WRITE("F.CAPTL.INCREASE.CUS$NAU",DID,REC)
    DETAILS.CREATED = 1
    YID = ID.NEW:"$NAU"
    YFIELD = DID
    GOSUB CONCAT.FILE.UPDATE
    RETURN
*------------------------------------------------------------------------------
*--------------------
BRK:
*--------------------
    TEXT = E
    IF LOCAL1 THEN
        BATCH.DETAILS<2> = '3'
        BATCH.DETAILS<3> = TEXT
    END ELSE
        CALL ERR
    END
    CALL FATAL.ERROR('SC.CI.EXTRACT.BAL')         ;* EN_10002479
*********************
* END OF CODING.
*********************

END

