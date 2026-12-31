*-----------------------------------------------------------------------------
* <Rating>-233</Rating>
*-----------------------------------------------------------------------------
* Version 13 25/05/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.1.0A released on 29/09/89
    SUBROUTINE JLMT.BAL.MOVE(LIM.KEY)
*------------------------------------------------------------------------
*
*         This module updates the consolidation base for movements in
*         LIMIT line nos.
*            Following movements are taken care of :
*                - line movements
*                - utilisation movements
*         Process changes in limit details that are part of
*         consolidation conditions
*
* 03/03/92 - HY9200669
*            Replace READLIST with call to EB.READLIST
*
* 13/03/93 - GB9300367
*            Use TIME BAND flag as DP rather than hard coded references
*
* 11/05/93 - GB9300796
*            Non-numeric errors  when extracting LIMIT.REF.CHECK from YLIMIT.KEY
*
* 09/06/93 - GB9301036
*            Mismatches caused by Reversal of Limits and Customer Static
*            Changes
*
* GB9301180 - 12/07/93
*             Correct wrong select list name for matured limits
*
* 12/10/93 - GB9301425
*            Take the first value in the LIMIT field only
*
* 07/01/94 - GB9400010
*            Ignore records missing from the LIVE and History files
*
* 14/08/02 - EN_10000855
*               Multi threading of RE.LI.BAL.MOVE batch job.This job is
*               renamed as JLMT.BAL.MOVE as a part of Multi threading.
*               This is the Record routine which builds up all the details
*               for building the CONSOLIDATE.ASSET.LIAB file and write it
*               to a work file. And gets updated in the .POST routine.
*
* 22/10/02 - BG_100002514
*            Removed $INSERT I_RE.INIT.CON from .common file and added the
*            codes of if in it. Also  YR.LOCAL.FILE is declared here.
* 22/11/02 - CI_10004844
*          - Inlcuded the insert of STANDARD.SELECTION & DAO
*06/01/2003 - I_RE.INIT.CON insert routine is made obsolete
*             and call is made to RE.INIT.CONso common file is also included
*
* 30/04/07 - CI_10048751
*            In case of FX the TOTAL.OS may have positive amount if there is
*            currency rate change, the positive amount in TOTAL.OS  due to currency rate
*            changes will be nullified if the Limit is revalued. Since for FX limits
*            revaluation happens only on the specified frequency the amount is shown
*            till the revaluation.
*            Since running revaluation for everyday will be a performance problem,
*            do not pick up utilisation if the amount in positive.
*
* 09/08/07 - CI_10050809
*             Fatal error in JLMT.BAL.MOVE during COB.
*
* 24/09/07 - EN_10003499
*            LI to update ECB.Static change processing now handled by generic job
*            re.static.change.Static.change.today id updated accordingly.
*
* 26/11/07 - BG_100016025
*            Mismatch in expired limits. Update of consol.rec array is updated
*            properly for expired and reversed limits.
*
* 28/11/07 - BG_100016088 / REF:TTS0709057
*            Balancing entries raised from EB.BALANCE.ENTRIES since Asset type
*            passed with CCY market in the Entry.
*
*28/11/07  - BG_100016090
*            CRF.TYPE is passed while backing out amounts on expiry of LIMIT.
*
* 02/12/08 - CI_10059231(CSS REF:HD0829156)
*            While doing backout of previously posted amounts for a reversed limit
*            YR.MULTI.STMT variable is reinitialised after  call to EB.ACCOUTING.
*
* 10/02/09 - BG_100022058
*            For Scheduled changes (SCH) no need to update OLD.CONSOL.KEY.
*            While STATIC.TYPE is APP, APP.CHANGES flag is used to determine this.
*            But when STATIC.TYPE is CUS, this is not checked.
*
* 10/6/09 -  CI_10064453
*            Change made to prevent additional entries when LIMIT record is reversed.
*
* 20/08/09 - BG_100024930
*            Routine format problem.
*
* 03/09/09 - CI_10065827
*             Positive outstanding amounts due to revaluation are not posted to CRF.
*
* 04/09/09 - EN_10004280
*            Changes done to updating the EB.CONTRACT.BALANCES record,
*            instead of raising entries when CONSOLIDATE.COND is set.
*
* 25/03/10 - 24603 / 30713
*            Changes done to retain the LIMIT.ID in the RE.CONSOL.CONTRACT File when the
*            expiring limits has TOTAL.OS, ACCOUNT, SUB.ALLOC and COMMT.AMT.AVAIL
*
*
* 30/07/10 - 69942
*            Changes done to clear the consol key from the corresponding ECB record
*            while removing the RE.CONSOL.CONTRACT concat file for expired limits
*
*------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.LIMIT
    $INSERT I_F.CUSTOMER
    $INSERT I_F.CONSOLIDATE.COND
    $INSERT I_F.CATEG.ENTRY
    $INSERT I_F.DATES
    $INSERT I_F.USER
    $INSERT I_JLMT.BAL.MOVE.COMMON
    $INSERT I_BATCH.FILES
    $INSERT I_F.STANDARD.SELECTION
    $INSERT I_F.DEPT.ACCT.OFFICER
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.STATIC.CHANGE.TODAY
    $INSERT I_ACCT.COMMON

    YLIMIT.KEY = FIELD(LIM.KEY,'*',1)

    YPROCESS.TYPE = FIELD(LIM.KEY,'*',2)

    GOSUB INITIALISE

    GOSUB PROCESS.LIMIT.RECORD

    BATCH.DETAILS<1> = 2

    RETURN          ;* end of program
*----------------------
INITIALISE:
*--------------

* Process Initialisation

    Y.LIMIT.CCY.MARKET = "1"  ;*Always 1 for limits
    Y.LINE.TYPE = "LINE"
    Y.UTIL.TYPE = "UTIL"
    YR.MULTI.STMT = ''
    YEXCHANGE.RATE = ""
    Y.CURRENCY = ''
    ACCT.TYPE = 'SAO'
    OLD.CONSOL.KEY = ''
    Y.AMOUNT = 0
    YKEY = YLIMIT.KEY

    BATCH.DETAILS<1> = 3

    RETURN
*-----------------------
CHECK.LIMIT.HIST:
*-----------------

* check if limit record is present in LIMIT$HIS and move it to YR.LIMIT.REC

    YREVERSED.LIMIT = 1
    YLIMIT.FOUND = 1
    YLIMIT.HIST.KEY = YLIMIT.KEY
    YREC = "" ; YERR = ""
    CALL EB.READ.HISTORY.REC(F.LIMIT$HIS, YLIMIT.HIST.KEY, YREC, YERR)
    IF YERR THEN
        MAT Y.LI.REC = ""
        YREVERSED.LIMIT = ""
        YLIMIT.FOUND = ""
    END ELSE
        MATPARSE Y.LI.REC FROM YREC
    END

    RETURN

*------------------
CHECK.LIMIT.LIVE:
*------------------
* check if limit record is present in LIMIT and move it to YR.LIMIT.REC

    YLIMIT.FOUND = 1
    MATREAD Y.LI.REC FROM F.LIMIT,YLIMIT.KEY
    ELSE
        MAT Y.LI.REC = ""
        YLIMIT.FOUND = ""
    END

    RETURN

*-----------------------
PROCESS.LIMIT.RECORD:
*--------------------
* Process the limit record. Obtain the image from Yesterday and
* the current live version, and the History version if required

    YREVERSED.LIMIT = ""      ;* Set if reversed
    YSTATIC.CHANGE = ""       ;* Set if Key change
    OLD.CONSOL.KEY = ''
    CUS.CHANGES = ''

    GOSUB READ.ECB.REC
    GOSUB CHECK.LIMIT.LIVE

    IF NOT(YLIMIT.FOUND) THEN
        GOSUB CHECK.LIMIT.HIST          ;* Check for reversal
    END

    IF YLIMIT.FOUND THEN      ;* Only if record
        Y.CURRENCY = Y.LI.REC(LI.LIMIT.CURRENCY)

        IF YREVERSED.LIMIT OR YPROCESS.TYPE = "EXPIRED" THEN
            GOSUB BACK.OUT.OLD.AMOUNT
            IF YLIMIT.FOUND THEN
                GOSUB CHECK.LIMIT.TO.PROCESS

            END
        END ELSE

* Update static.change.today here for cus and consol.key changes.

            IF YPROCESS.TYPE = "CUSTOMER" THEN
                STATIC.TYPE = 'CUS'
                CRF.TYPE = 'CUS'
                CUS.CHANGES = 1
                GOSUB UPDATE.SCT

            END ELSE

                STATIC.TYPE = 'APP'
                CRF.TYPE = 'APP'
                APP.CHANGES = 1
                GOSUB UPDATE.SCT
            END

            APP.CHANGES = ''  ;*Since LI uses same TXN.CODE for key and MAT changes
            CUS.CHANGES = ''
            CRF.TYPE = 'SCH'
            GOSUB UPDATE.SCT

            IF YPROCESS.TYPE = "MOVEMENT" THEN
                GOSUB PROCESS.LIMIT.MOVEMENT
            END

        END

        IF (R.CONTRACT.BALANCES NE '') AND (Y.CURRENCY NE R.CONTRACT.BALANCES<ECB.CURRENCY>) THEN
            GOSUB UPDATE.ECB.REC
        END
    END

    RETURN
*---------------------
CHECK.LIMIT.TO.PROCESS:
*---------------------
* Check whether the Limit record has TOTAL.OS, ACCOUNT, SUB.ALLOC or COMMT.AMT.AVAIL, if so
* need not update the Link file

    YCHILDREN.OK = 1
    IF Y.LI.REC(LI.ADM.EXTENSION.DATE) >= YEND.DATE THEN
        YCHILDREN.OK = 0
    END

    IF Y.LI.REC(LI.TOTAL.OS)<1,1> OR Y.LI.REC(LI.ACCOUNT) THEN
        YCHILDREN.OK = 0
    END

    IF  Y.LI.REC(LI.NO.OF.SUB.ALLOCS) OR Y.LI.REC(LI.COMMT.AMT.AVAIL)<1,1> THEN
        YCHILDREN.OK = 0
    END

    IF YCHILDREN.OK THEN
        GOSUB UPDATE.LINK.FILE
    END

    RETURN
*---------------------

BACK.OUT.OLD.AMOUNT:
*-------------------

* Pass the previous amounts to the crf to backout

    IF YPREV.LINE.AMOUNT THEN
        YTYPE = "LINE"
        Y.AMOUNT = YPREV.LINE.AMOUNT
        Y.AMOUNT = Y.AMOUNT * -1
        GOSUB GET.SPL.ENT.TXN.CODE
        GOSUB UPDATE.CONSOL
    END

    IF YPREV.UTIL.AMOUNT THEN
        YTYPE = "UTIL"
        Y.AMOUNT = YPREV.UTIL.AMOUNT
        Y.AMOUNT = Y.AMOUNT * -1
        GOSUB GET.SPL.ENT.TXN.CODE
        GOSUB UPDATE.CONSOL
    END

    GOSUB CALL.EB.ACC

    RETURN
*----------------------
PROCESS.LIMIT.MOVEMENT:
*----------------------

* Process the difference between todays limit record value and the
* proevious days

    YCHECK.LINE.AMOUNT = Y.LI.REC(LINE.AMT.FLD)<1,1> * -1
    IF Y.LI.REC(LI.EXPIRY.DATE) LE YEND.DATE THEN
        YCHECK.LINE.AMOUNT = 0
    END

    YTYPE = "LINE"
    Y.AMOUNT = YCHECK.LINE.AMOUNT - YPREV.LINE.AMOUNT

    IF Y.AMOUNT THEN
        GOSUB GET.SPL.ENT.TXN.CODE
        GOSUB UPDATE.CONSOL
    END

    GOSUB GET.UTIL.AMOUNT     ;* Utilisation
    YCHECK.UTIL.AMOUNT = YCHECK.UTIL.AMOUNT * -1

    IF ABS(YCHECK.LINE.AMOUNT) LT YCHECK.UTIL.AMOUNT THEN
        YCHECK.UTIL.AMOUNT = YCHECK.LINE.AMOUNT * -1        ;* Cannot exceed line
    END

    YTYPE = "UTIL"
    Y.AMOUNT = YCHECK.UTIL.AMOUNT - YPREV.UTIL.AMOUNT

    IF Y.AMOUNT THEN
        GOSUB GET.SPL.ENT.TXN.CODE
        GOSUB UPDATE.CONSOL
    END

    GOSUB CALL.EB.ACC

    RETURN
*------------------
GET.UTIL.AMOUNT:
*---------------

* obtain utilized amount from total.os and account balances if any

    YCHECK.UTIL.AMOUNT = Y.LI.REC(LI.TOTAL.OS)<1,1>

    YACC.TOT.AMOUNT = 0
    IF Y.LI.REC(LI.ACCOUNT) THEN
        CALL LIMIT.GET.ACC.BALS(MAT Y.LI.REC, "", "", YACC.TOT.AMOUNT)
    END
    YCHECK.UTIL.AMOUNT += YACC.TOT.AMOUNT

*
*When contracts in foreign currency hit limits in local currency, upon revaluation
*TOTAL.OS does not net to zero upon maturity of contracts. Positive utilisation amounts
*are not posted to CRF.

    IF YCHECK.UTIL.AMOUNT GE 0 THEN
        YCHECK.UTIL.AMOUNT = 0
    END

    RETURN

*-------------------
READ.ECB.REC:
*---------------

* read previous days image of current limit record to obtain prev.days info

    YPREV.LINE.AMOUNT = 0
    YPREV.UTIL.AMOUNT = 0

    R.CONTRACT.BALANCES = ''
    Y.ERR = ''

    CALL F.READ(FN.EB.CONTRACT.BALANCES, YLIMIT.KEY, R.CONTRACT.BALANCES,F.EB.CONTRACT.BALANCES,Y.ERR)

    OLD.CONSOL.KEY = R.CONTRACT.BALANCES<ECB.CONSOL.KEY>

    IF NOT(OLD.CONSOL.KEY) THEN
        RETURN
    END

    Y.GET.AMOUNT = '' ; Y.ERR = ''
    YTYPE = 'LINE'

    CALL RE.EXTRACT.APP.INFO(YKEY, YTYPE, OLD.CONSOL.KEY, Y.GET.AMOUNT, '', '', '', '', '', Y.ERR)
    YPREV.LINE.AMOUNT = Y.GET.AMOUNT<1>

    YTYPE = 'UTIL'
    Y.GET.AMOUNT = '' ; Y.ERR = ''

    CALL RE.EXTRACT.APP.INFO(YKEY, YTYPE, OLD.CONSOL.KEY, Y.GET.AMOUNT, '', '', '', '', '', Y.ERR)
    YPREV.UTIL.AMOUNT = Y.GET.AMOUNT<1>

    RETURN

*----------------------
GET.SPL.ENT.TXN.CODE:
*--------------------

* routine to obtain spl.entry txn.code for the limit application
* routine depends on check.amounts and prev.amounts and the static change
* flags to do the same.

    CRF.TYPE = ""

    BEGIN CASE

    CASE YPROCESS.TYPE = "EXPIRED"
        CRF.TYPE = 'MAT'      ;* for expired limits
        IF YCLEAR.CONSOL.LI THEN
            CRF.TYPE = 'CAN'  ;* for CANcelling limits from CRF
        END

    CASE YREVERSED.LIMIT
        CRF.TYPE = 'REV'      ;* for REVersed limits

    CASE YTYPE = "LINE"
        BEGIN CASE
        CASE NOT(YPREV.LINE.AMOUNT)
            CRF.TYPE = 'NEW'  ;* for NEW credit lines
        CASE Y.AMOUNT GE 0
            CRF.TYPE = 'DEC'  ;* for DECremented line amounts
        CASE 1
            CRF.TYPE = 'INC'  ;* for INCremented line amounts
        END CASE

    CASE YTYPE = "UTIL"
        BEGIN CASE
        CASE NOT(YPREV.UTIL.AMOUNT)
            CRF.TYPE = 'NEW'  ;* for NEW credit lines
        CASE Y.AMOUNT < 0
            CRF.TYPE = 'REP'  ;* for REPayment of utilization
        CASE 1
            CRF.TYPE = 'INC'  ;* for INCremented line amounts
        END CASE

    END CASE

    RETURN

*----------------------
CHECK.LCY.AMOUNT:
*--------------
    IF Y.AMOUNT <> 0 AND Y.AMOUNT <> "" THEN
        IF Y.CURRENCY NE LCCY THEN
            Y.LOCAL.EQ.AMT = ""
            YEXCHANGE.RATE = ""
            CALL MIDDLE.RATE.CONV.CHECK(Y.AMOUNT,Y.CURRENCY,YEXCHANGE.RATE,Y.LIMIT.CCY.MARKET,Y.LOCAL.EQ.AMT,"","")
            IF ETEXT <> "" THEN
                E = Y.AMOUNT:" CCY CONV ERR ":ETEXT
                GOSUB FATAL.ERROR
            END
        END ELSE
            Y.LOCAL.EQ.AMT = Y.AMOUNT
            YEXCHANGE.RATE = ''
            Y.AMOUNT = ''
        END
    END

    RETURN
*----------------
UPDATE.CONSOL:
*-------------
* for each type stored in memory updates the consolidation data base

    BASE.ENTRY = ''
    BASE.ENTRY<AC.STE.SYSTEM.ID> = 'LI'
    BASE.ENTRY<AC.STE.TRANS.REFERENCE> = YLIMIT.KEY

    IF Y.CURRENCY NE LCCY THEN
        BASE.ENTRY<AC.STE.AMOUNT.FCY> = Y.AMOUNT
        GOSUB CHECK.LCY.AMOUNT
        BASE.ENTRY<AC.STE.AMOUNT.LCY> = Y.LOCAL.EQ.AMT
        BASE.ENTRY<AC.STE.EXCHANGE.RATE> =  YEXCHANGE.RATE
    END ELSE
        BASE.ENTRY<AC.STE.AMOUNT.LCY> = Y.AMOUNT
    END

    GOSUB GET.CRF.MAT.DATE

    BASE.ENTRY<AC.STE.CRF.MAT.DATE> = YMAT.DATE
    BASE.ENTRY<AC.STE.CURRENCY.MARKET> = Y.LIMIT.CCY.MARKET
    BASE.ENTRY<AC.STE.CURRENCY> = Y.CURRENCY
    BASE.ENTRY<AC.STE.CRF.TXN.CODE> = CRF.TYPE
    BASE.ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    BASE.ENTRY<AC.STE.CRF.TYPE> = YTYPE
    BASE.ENTRY<AC.STE.TRANSACTION.CODE> = CRF.TYPE
    BASE.ENTRY<AC.STE.POSITION.TYPE> = 'TR'
    BASE.ENTRY<AC.STE.BOOKING.DATE> = TODAY
    BASE.ENTRY<AC.STE.OUR.REFERENCE> = YLIMIT.KEY

*------Load entries

    YR.MULTI.STMT<-1> = LOWER(BASE.ENTRY)

    RETURN

*------------
CALL.EB.ACC:
*----------

    IF YR.MULTI.STMT THEN

        BEGIN CASE
        CASE UPDATE.ECB.ONLY EQ "ECB" 
* Initialise neccessary variables fo calling EB.CONTRACT.BALANCE.UPDATE to update the ECB.
*
            ENTRY.TYPE = 'R'
            CONTRACT.BAL.ID =  YLIMIT.KEY
            CONSOL.KEY = ""
            ECB.UPD.APPLICATION = "LIMIT":FM:"LI":FM:ID.COMPANY

            ENT.POS = 1
            LOOP
                ENTRY = YR.MULTI.STMT<ENT.POS>
            WHILE ENTRY
                ENT.POS += 1
                ENTRY.REC = RAISE(ENTRY)
                ENTRY.REC<AC.STE.CONTRACT.BAL.ID> = YLIMIT.KEY
                ASSET.TYPE = ENTRY.REC<AC.STE.CRF.TYPE>
                MAT.DATE = ENTRY.REC<AC.STE.CRF.MAT.DATE>
                CALL EB.CONTRACT.BALANCES.BUILD("","","",Y.CURRENCY,"",ENTRY.TYPE,"",ENTRY.REC,CONTRACT.BAL.ID,CONSOL.KEY,ASSET.TYPE,ECB.UPD.APPLICATION,"",MAT.DATE,"1","")
            REPEAT

        CASE OTHERWISE
            CALL EB.ACCOUNTING('LI', ACCT.TYPE, YR.MULTI.STMT, '')
            YR.MULTI.STMT = ''
        END CASE
    END

    RETURN

*----------------
UPDATE.SCT:
*-------------

    CUS.KEY = FIELD(YLIMIT.KEY,'.',1)

    R.SCT = ''
    R.SCT<RE.SCT.SYSTEM.ID> = 'LI':'*':CRF.TYPE
    R.SCT<RE.SCT.CURRENCY> =  Y.CURRENCY
    R.SCT<RE.SCT.CURRENCY.MARKET> = Y.LIMIT.CCY.MARKET
    R.SCT<RE.SCT.CUSTOMER> =  CUS.KEY
    R.SCT<RE.SCT.CRF.TXN.CODE> = CRF.TYPE
    R.SCT<RE.SCT.TXN.REF> = YLIMIT.KEY
    R.SCT<RE.SCT.PRODUCT> = 'LI'

    BEGIN CASE

    CASE STATIC.TYPE = 'APP'

        IF APP.CHANGES THEN
            R.SCT<RE.SCT.OLD.CONSOL.KEY> = OLD.CONSOL.KEY
            R.SCT<RE.SCT.NEW.CONSOL.KEY> = ""
        END ELSE

*--         Add -M to indicate that this multi-value set of STATIC.CHANGE.TODAY for maturity date changes,
*--         since LI uses APP txn code for both application changes and maturity date changes.
            R.SCT<RE.SCT.SYSTEM.ID> = 'LI':'*':CRF.TYPE
            R.SCT<RE.SCT.OLD.DATE> = TODAY
            R.SCT<RE.SCT.NEW.DATE> = ''
        END

    CASE STATIC.TYPE = 'CUS'
        IF CUS.CHANGES THEN
            R.SCT<RE.SCT.OLD.CONSOL.KEY> = OLD.CONSOL.KEY
            R.SCT<RE.SCT.NEW.CONSOL.KEY> = ""
        END ELSE
            R.SCT<RE.SCT.OLD.DATE> = TODAY
            R.SCT<RE.SCT.NEW.DATE> = ''
        END

    END CASE

    YKEY = YLIMIT.KEY

    OLD.CONSOL.KEY = R.SCT<RE.SCT.OLD.CONSOL.KEY>
    NEW.CONSOL.KEY = R.SCT<RE.SCT.NEW.CONSOL.KEY>
    CALL UPDATE.STATIC.CHANGE.TODAY(YKEY, OLD.CONSOL.KEY, NEW.CONSOL.KEY, R.SCT)

    RETURN
*--------------------
GET.CRF.MAT.DATE:
*--------------------

    YMAT.DATE = ''
    CALL EB.DETERMINE.MAT.DATE('LI', YLIMIT.KEY, R.CONTRACT.BALANCES, CRF.TYPE, YMAT.DATE)

    IF YMAT.DATE = '' THEN
        YMAT.DATE = Y.LI.REC(LI.EXPIRY.DATE)
    END

    RETURN
*--------------------
UPDATE.ECB.REC:
*----------------
* Update ECB for currency change and while deleting the concat file

    R.CONTRACT.BALANCES = ''
    Y.ERR = ''

    CALL F.READU(FN.EB.CONTRACT.BALANCES, YLIMIT.KEY, R.CONTRACT.BALANCES,F.EB.CONTRACT.BALANCES,Y.ERR,'')
    R.CONTRACT.BALANCES<ECB.CURRENCY> = Y.CURRENCY

* When ever the limit expires, delete the reference from concat file also clears the CONSOL.KEY from the
* corresponging ECB record.

    IF YTYPE<2> EQ 'REMOVE' THEN
        R.CONTRACT.BALANCES<ECB.CONSOL.KEY> = ''
    END
    CALL F.WRITE(FN.EB.CONTRACT.BALANCES,YLIMIT.KEY,R.CONTRACT.BALANCES)

    RETURN
*------------------
UPDATE.LINK.FILE:
*-----------------

    IF OLD.CONSOL.KEY THEN
        LINK.CRF = OLD.CONSOL.KEY:FM:YLIMIT.KEY
        YTYPE = '':FM:'REMOVE'
        GOSUB UPDATE.ECB.REC
        CALL RE.UPDATE.LINK.FILE(LINK.CRF, YTYPE)
    END

    RETURN
*--------------
FATAL.ERROR:
*-----------
    TEXT = E ; CALL FATAL.ERROR("JLMT.BAL.MOVE")
*
END
