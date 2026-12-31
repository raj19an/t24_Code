*-----------------------------------------------------------------------------
* <Rating>-155</Rating>
*-----------------------------------------------------------------------------
* Version 4 21/06/01  GLOBUS Release No. G13.2.00 12/02/03
*     GLOBUS Release No G6   =  11-05-95

    SUBROUTINE AL.RE.BAL.MOVE(RE.POS.ID)
*---------------------------------------------------------
*
* This routine will raise CRF entries based on positions and update the
* file RE.POSITION.BALANCE with the extract.
* Entries are only raised if the filed POSITION.ENTRY in CONSOLIDATE.ASST.LIAB
* record ASSET&LIAB is not sete to NONE
*
*---------------------------------------------------------------------------------
*               M O D I F I C A T I O N
*---------------------------------------------------------------------------------
* 12/04/01 - GB0101056
*            Exchange rate missing for FORWARDPOS types in transaction Journal
*            after moving batch job AL.POSTION.MERGE to run before AL.RE.BAL.MOVE
*            in SYSTEM.END.OF.DAY5. This is caused by CURRENCY, CURRENCY.MARKET,
*            POSITION.TYPE not been set when processing RE.POS.BAL records with no
*            corresponding position record.
*
* 30/08/01 - CI-10000014
*            Mismatch in FORWARDPOS key
*
* 30/08/01 - CI-10000026
*            Mismatch in LIVEPOS key
*
* 05/06/02 - CI_10002199
*            To incorporate certain changes which were not done fully
*            in the CD - GB0101056. This is with relation to the
*            AL.RE.BAL.MOVE mismatch.
*
* 10/12/97 - GB9701430
*            Changes to enhance revaluation.
* 21/11/02 - CI_10004844
*          - Included the insert of STANDARD.SELECTION & DAO
*
* 28/06/03 - EB_10001870
*            Update CRB only with position details that were authorised
*            and raised during the day or before
*
* 29/04/04 - CI_10019203 (BG_100006510,6566,6583)
*            Restructure the AL.RE.BAL.MOVE job. Build the RE.POSITION.BALANCE.WORK
*            with the same key as RE.POSITION.BALANCE with the list of current position ids.
*            The .LIST file will hold the list of ids from RE.POSITION.BALANCE and
*            RE.POSITION.BALANCE.WORK.
*            Ensure not to upate RE.POSITION.BALANCE twice if there is a
*            duplicated key in the .LIST
*            To check from the correct company list and not to write
*            RE.POSITION.BALANCE if POSITION is zero.
*
* 04/05/04 - BG_100006626
*            Wrong CONSOL.KEY in the RE.POSITION.BALANCE
*
* 04/02/05 - CI_10026963
*            Change was done to use PERIOD.END, instead of TODAY.
*
* 01/08/05 - BG_100009198
*            To check TODAY instead of PERIOD.END.DATE. The System.date
*            should either contain 'UNAUTH' or the date, the Position
*            record is being updated. It can never be a non-working day.
*
* 29/05/07 - EN_10003338 / SAR-2007-03-09-0001
*            AL to update EB.CONTRACT.BALANCES instead of updating
*            RE.POSITION.BALANCE.
*
* 12/10/07 - BG_100015420
*            Code changes done to call EB.ENTRY.REC.UPDATE with proper entry record
*            to raise balancing entry.
*
* 05/12/07 - BG_100016177
*            Because of Revaluation the FCY.AMOUNTS will have no changes for certain entries when processed through
*            the PROCESS.ADJUSTMENT para and the EXCH.RATE calculated by CALC.ERATE.LOCAL will be Null.
*            Therefore exchange rate is determined from amounts in today's position.
*
*22/10/08 - BG_100020425
*            While raising entries to reflect movement amounts posted to
*           EB.CONTRACT.BALANCES, For foreign currency CAL keys, Local currency
*           equivalent is calculated from exchange rate at which positions were updated.
*           For static change entries, Local currency amount should not be re-calculated.
* 21/09/09 - CI_10066248
*             Unassigned variable for OLD.CONSOL.KEY
*
* 26/03/10 - Task 34228
*            Difference in the local equivalent amount (LCY) is not matched
*            with the current EXCHANGE rate and FCY amount in the RE.CONSOL.SPEC.ENTRY
*            (raised as an adjustment entry).
*
* 06/10/10 - Task : 94987
*            When local amount is less than zero TXN.CODE should be DEC
*
* 06/06/11 - Defect 221209 / Task 222329
*            AL consol key and ECB record are updated with Lead company id instead of branch company
*            in a MultiBook setup.
*----------------------------------------------------------------------
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.COMPANY
    $INSERT I_F.POSITION
    $INSERT I_F.DEALER.DESK
    $INSERT I_RE.PARAMS.CON
    $INSERT I_F.SPF
    $INSERT I_AL.RE.BAL.MOVE.COMMON
    $INSERT I_RE.INIT.COMMON
    $INSERT I_F.RE.POSITION.BALANCE
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_F.STATIC.CHANGE.TODAY
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.CONSOLIDATE.COND

********************************************************************************

    GOSUB INITIALISE

* If RE.POSITION.BALANCE record exist, then accumulate the position balance from RE.POSITION.BALANCE.WORK
* and raise CRF entries for the difference.

    CALL F.READ(FN.RE.POSITION.BALANCE,RE.POS.ID,RE.POS.BAL.REC,F.RE.POSITION.BALANCE,READ.ERR)
    IF RE.POS.BAL.REC<POS.BAL.LAST.UPDATE> EQ TODAY OR RET.FLAG = 'YES' THEN
        RETURN      ;* If already updated then don't bother
    END

    CALL F.READ(FN.RE.POSITION.BALANCE.WORK,RE.POS.ID,RE.POS.REC.WORK,F.RE.POSITION.BALANCE.WORK,READ.ERR)

* Company Id is already taken from position Id which is unique per record.
* So based on that load company to avoid wrong update of company code in
* AL consol key and ECB record.
    IF COMP.ID NE ID.COMPANY THEN
        CALL LOAD.COMPANY(COMP.ID)
    END

    IF RE.POS.BAL.REC THEN
        * If there is a corresponding record in the work file then raise entries for the difference,
        * otherwise remove the RE.POSITION.BALANCE record.
        IF RE.POS.REC.WORK THEN
            GOSUB ACCUM.POS.BALANCE
            GOSUB PROCESS.ADJUSTMENT
        END ELSE
            PROCESS.REVERSAL = 1
            GOSUB RAISE.ADJUSTMENT.ENTRIES
        END
    END ELSE
        GOSUB ACCUM.POS.BALANCE
        GOSUB PROCESS.NEW
    END

    CALL F.DELETE("F.RE.POSITION.BALANCE.WORK",RE.POS.ID)
*
    RETURN
*********************************************************************************
INITIALISE:
*----------*
*
    PROCESS.REVERSAL = 0
    CURRENT.BAL = 0
    FORWARD.BAL = 0
    LOC.EQUIV = 0
    FWD.LOC.EQUIV = 0
    POS.KEYS = ""
    FWD.POS.KEYS= ""
    PRV.FWD = 0
    PRV.CURR = 0
    PRV.FWD.LOC.BAL = 0
    PRV.CURR.LOC.BAL = 0
    TXN.CODE = ""   ;* CRF TXN code
    BALANCE = 0
    RET.FLAG = ''
    LOCAL.EQUIV = 0
    LOC.AMT = ''
    FWD.LOC.AMT = ''
    YLCL.AMT =''
    R.STATIC = ''
    YEXCH.RATE = ''
    FWD.BAL = ''
    CURR.BAL = ''
    CURR.LOC.AMT = ''
* If POSITION.ID is not from company list for which COB is running then ignore.

    IF LEN(RE.POS.ID) GT 11 THEN
        LOCATE RE.POS.ID[1,9] IN C$COMP.EOD.LIST<1,1> SETTING POS ELSE
            RET.FLAG = 'YES'
        END
        CCY.MKT = RE.POS.ID[10,1]
        POS.TYPE = RE.POS.ID[11,2]
        DL.DSK.ID = RE.POS.ID[13,2]
        CCY = RE.POS.ID[15,3]
        CCY2 = RE.POS.ID[18,3]
        COMP.ID = RE.POS.ID[1,9]
    END ELSE
        CCY.MKT = RE.POS.ID[1,1]
        POS.TYPE = RE.POS.ID[2,2]
        DL.DSK.ID = RE.POS.ID[4,2]
        CCY = RE.POS.ID[6,3]
        CCY2 = RE.POS.ID[9,3]
        COMP.ID = ID.COMPANY
    END
    CALL F.READ("F.DEALER.DESK",DL.DSK.ID,DL.DSK.REC,F.DEALER.DESK,READ.ERR)
*
    RETURN
********************************************************************************
ACCUM.POS.BALANCE:
*-----------------*
* If the Re.Pos.Bal id does not change increment the current or forward
* balances other process the Re.Pos.Bal record.
* Note that the amount stored must always be the OPPOSITE
* of the position amount, in order to ensure that the
* positions balance the currency equivalents of the
* applications


* Loop through each position record and accumulates the currrent and forward balance

    LOOP
        REMOVE K.POSITION FROM RE.POS.REC.WORK SETTING K.POS
    WHILE K.POSITION:K.POS
        CALL F.READ(FN.POSITION,K.POSITION,POSITION.REC,F.POSITION,READ.ERR)
        BALANCE = 0
        LOCAL.EQUIV = 0
        IND = 0

        LOOP
            IND += 1
            SYS.DATE = POSITION.REC<CCY.POS.SYSTEM.DATE,IND>
        WHILE SYS.DATE
            IF SYS.DATE NE "UNAUTH" AND SYS.DATE <= TODAY THEN        ;* Ignore unauth and forward system dated positions
                BALANCE += (POSITION.REC<CCY.POS.SD.AMOUNT.1,IND> * -1)
                LOCAL.EQUIV += (POSITION.REC<CCY.POS.SD.LCY.AMOUNT,IND> * -1)
            END
        REPEAT

        IF K.POSITION [21,8] <= R.DATES(EB.DAT.PERIOD.END) THEN
            CURRENT.BAL+= BALANCE
            LOC.EQUIV+= LOCAL.EQUIV
            POS.KEYS<1,-1> = K.POSITION
        END ELSE
            FORWARD.BAL += BALANCE
            FWD.LOC.EQUIV += LOCAL.EQUIV
            FWD.POS.KEYS<1,-1> = K.POSITION
        END

    REPEAT
*
    RETURN

********************************************************************************
PROCESS.ADJUSTMENT:
*-----------------*
* Compares total of current POSITION with the previous RE.POSITION.BALANCE and raise
* adjustment entries.

    RAISE.ENTRIES = 0
    GOSUB RAISE.ADJUSTMENT.ENTRIES
    IF RAISE.ENTRIES THEN
        GOSUB RAISE.ADJUSTMENT.ENTRIES
    END
    CALL F.READ("F.DEALER.DESK.ACT",DL.DSK.ID,DL.DSK.ACT.REC,F.DEALER.DESK.ACT,DD.ACT.ERR)
    IF NOT(DD.ACT.ERR) THEN
        IF (FWD.BAL OR FWD.LOC.AMT) OR (CURR.BAL OR CURR.LOC.AMT) THEN

            * Populate the static changes record as below for static change processing.
            R.STATIC<RE.SCT.TXN.REF> = RE.POS.ID
            R.STATIC<RE.SCT.PRODUCT> = 'AL'
            R.STATIC<RE.SCT.CURRENCY> = CCY
            R.STATIC<RE.SCT.CURRENCY.MARKET> = CCY.MKT
            R.STATIC<RE.SCT.SYSTEM.ID> = 'AL':'*':"APP"
            OLD.CONSOL.KEY = R.EB.CONTRACT.BAL<ECB.CONSOL.KEY>        ;* needs to be set first
            R.STATIC<RE.SCT.OLD.CONSOL.KEY> = OLD.CONSOL.KEY
            R.STATIC<RE.SCT.CRF.TXN.CODE> = "APP"
            NEW.CONSOL.KEY = ''
            YKEY = RE.POS.ID
            CALL UPDATE.STATIC.CHANGE.TODAY(YKEY, OLD.CONSOL.KEY, NEW.CONSOL.KEY, R.STATIC)
        END
    END

    RE.POS.BAL.REC<POS.BAL.DEPARTMENT>= DL.DSK.REC<FX.DD.DEPT>
    GOSUB WRITE.RE.POS.BAL

    RETURN

********************************************************************************************
RAISE.ADJUSTMENT.ENTRIES:
*------------------------*
    CALL F.READ(FN.EB.CONTRACT.BALANCES,RE.POS.ID,R.EB.CONTRACT.BAL,F.EB.CONTRACT.BALANCES,READ.ERR)
    CNT = DCOUNT(R.EB.CONTRACT.BAL<ECB.CURR.ASSET.TYPE>,VM)
    PRV.CURR = 0
    PRV.CURR.LOC.BAL = 0
    PRV.FWD = 0
    PRV.FWD.LOC.BAL = 0
    FOR I = 1 TO CNT

        IF R.EB.CONTRACT.BAL<ECB.CURR.ASSET.TYPE,I> = 'LIVEPOS' THEN
            PRV.CURR + = SUM(R.EB.CONTRACT.BAL<ECB.OPEN.BALANCE,I>) + SUM(R.EB.CONTRACT.BAL<ECB.CREDIT.MVMT,I>) + SUM(R.EB.CONTRACT.BAL<ECB.DEBIT.MVMT,I>)
            PRV.CURR.LOC.BAL + = SUM(R.EB.CONTRACT.BAL<ECB.OPEN.BAL.LCL,I>) + SUM(R.EB.CONTRACT.BAL<ECB.CR.MVMT.LCL,I>) + SUM(R.EB.CONTRACT.BAL<ECB.DB.MVMT.LCL,I>)
        END

        IF R.EB.CONTRACT.BAL<ECB.CURR.ASSET.TYPE,I> = 'FORWARDPOS' THEN
            PRV.FWD + = SUM(R.EB.CONTRACT.BAL<ECB.OPEN.BALANCE,I>) + SUM(R.EB.CONTRACT.BAL<ECB.CREDIT.MVMT,I>) + SUM(R.EB.CONTRACT.BAL<ECB.DEBIT.MVMT,I>)
            PRV.FWD.LOC.BAL + = SUM(R.EB.CONTRACT.BAL<ECB.OPEN.BAL.LCL,I>) + SUM(R.EB.CONTRACT.BAL<ECB.CR.MVMT.LCL,I>) + SUM(R.EB.CONTRACT.BAL<ECB.DB.MVMT.LCL,I>)
        END

    NEXT I

* Compares the balance from POSITION with the existing EB.CONTRACT.BALANCES
    IF NOT(PROCESS.REVERSAL) THEN
        CURR.BAL = CURRENT.BAL - PRV.CURR
        FWD.BAL = FORWARD.BAL - PRV.FWD
        IF RAISE.ENTRIES THEN
            CURR.LOC.AMT = LOC.EQUIV - PRV.CURR.LOC.BAL
            FWD.LOC.AMT = FWD.LOC.EQUIV - PRV.FWD.LOC.BAL
        END
    END ELSE
        * Reverse the previous EB.CONTRACT.BALANCES, no POSITION record
        CURR.BAL = PRV.CURR * -1
        CURR.LOC.AMT  = PRV.CURR.LOC.BAL * -1
        FWD.BAL = PRV.FWD * -1
        FWD.LOC.AMT  = PRV.FWD.LOC.BAL * -1
    END
    GOSUB DAILY.MVMT
    IF PROCESS.REVERSAL THEN
        CALL F.DELETE("F.RE.POSITION.BALANCE",RE.POS.ID)
    END
    IF CCY NE LCCY THEN
        RAISE.ENTRIES = 1
    END
*
    RETURN

********************************************************************************
PROCESS.NEW:
*----------*
* New position records

    CURR.BAL = CURRENT.BAL
    CURR.LOC.AMT = LOC.EQUIV
    FWD.BAL = FORWARD.BAL
    FWD.LOC.AMT = FWD.LOC.EQUIV

    IF CURR.BAL OR FWD.BAL THEN
        RE.POS.BAL.REC <POS.BAL.CURRENCY.MKT> = CCY.MKT
        RE.POS.BAL.REC <POS.BAL.POSITION.TYPE> = POS.TYPE
        RE.POS.BAL.REC <POS.BAL.CURRENCY1> = CCY
        RE.POS.BAL.REC <POS.BAL.CURRENCY2> = CCY2
        RE.POS.BAL.REC <POS.BAL.DEPARTMENT> = DL.DSK.REC<FX.DD.DEPT>
        TXN.CODE = "NEW"
        GOSUB WRITE.RE.POS.BAL
        GOSUB DAILY.MVMT
    END
*
    RETURN
********************************************************************************
DAILY.MVMT:
*---------*
* Adds the daily movement to the Consol record.
* First check the currnt then forward amunts
* Load the correct company

    IF LEN(RE.POS.ID) GT 11 THEN
        CALL LOAD.COMPANY(RE.POS.ID[1,9])
    END ELSE
        BEGIN CASE
            CASE POS.KEYS
                CALL LOAD.COMPANY(POS.KEYS<1>[1,9])
            CASE FWD.POS.KEYS
                CALL LOAD.COMPANY(FWD.POS.KEYS<1>[1,9])
        END CASE
    END

    BAL = CURR.BAL
    LOC.AMT = CURR.LOC.AMT

    IF BAL OR LOC.AMT THEN
        TYPE = "LIVEPOS"
        BEGIN CASE  ;* Decide on TXN code
            CASE TXN.CODE NE ""   ;* Leave
            CASE POS.KEYS = ""    ;* Matruing
                TXN.CODE = "MAT"
            CASE BAL < 0 OR LOC.AMT < 0       ;* Remember amount has opposite sign
                TXN.CODE = "DEC"
            CASE 1
                TXN.CODE = "INC"
        END CASE
        GOSUB RAISE.CRF
    END   ;* CI-10000026 E
*
    BAL = FWD.BAL
    LOC.AMT = FWD.LOC.AMT
    IF BAL OR LOC.AMT THEN
        TYPE = "FORWARDPOS"
        BEGIN CASE  ;* Decide on TXN code
            CASE TXN.CODE NE ""   ;* Leave
            CASE FWD.POS.KEYS = ""          ;* Matruing
                TXN.CODE = "FRP"
            CASE BAL < 0 OR LOC.AMT < 0     ;* Remember amount has opposite sign
                TXN.CODE = "FDC"
            CASE 1
                TXN.CODE = "FIN"
        END CASE
        GOSUB RAISE.CRF
    END   ;* CI-10000014 E
*
    RETURN
*********************************************************************************
RAISE.CRF:
*--------*
* Form the entries as given below and call EB.ENTRY.REC.UPDATE to update EB.CONTRACT.BALANCES.
    IF NOT(BAL) AND NOT(LOC.AMT) THEN
        RETURN
    END

    YDIF.AMT = ""
    YDIF.PCT = ""
    ENTRY.REC = ""
    ENTRY.REC<AC.STE.COMPANY.CODE> = COMP.ID
    ENTRY.REC<AC.STE.OUR.REFERENCE> = RE.POS.ID
    ENTRY.REC<AC.STE.SYSTEM.ID> = "AL"
    ENTRY.REC<AC.STE.CURRENCY.MARKET> = CCY.MKT
    ENTRY.REC<AC.STE.CURRENCY> = CCY
    ENTRY.REC<AC.STE.CRF.TXN.CODE> = TXN.CODE
    ENTRY.REC<AC.STE.BOOKING.DATE>    = TODAY
    ENTRY.REC<AC.STE.POSITION.TYPE> = POS.TYPE

    IF CCY <> LCCY THEN
        IF NOT(RAISE.ENTRIES) THEN
            YEXCH.RATE = ""
            LOCAL.AMOUNT = ""
            IF BAL AND LOC.AMT THEN
                LOCAL.AMOUNT = LOC.AMT
            END

            CALL MIDDLE.RATE.CONV.CHECK(BAL,CCY,YEXCH.RATE,CCY.MKT,LOCAL.AMOUNT,"","")
            LOC.AMT = LOCAL.AMOUNT
            ENTRY.REC<AC.STE.EXCHANGE.RATE> = YEXCH.RATE
            ENTRY.REC<AC.STE.AMOUNT.FCY> = BAL
        END
        ENTRY.REC<AC.STE.AMOUNT.LCY> = LOC.AMT

    END ELSE
        ENTRY.REC<AC.STE.AMOUNT.LCY> = BAL
    END
    ENTRY.REC<AC.STE.CRF.TYPE> =  TYPE

    GOSUB CALL.EB.ENTRY.REC.UPDATE

    IF SELF.BALANCING.REQ EQ 'Y' THEN
        IF CCY <> LCCY THEN
            IF NOT(RAISE.ENTRIES) THEN
                ENTRY.REC<AC.STE.AMOUNT.FCY> = - BAL
            END
            ENTRY.REC<AC.STE.AMOUNT.LCY> = - LOC.AMT
        END ELSE
            ENTRY.REC<AC.STE.AMOUNT.LCY> = - BAL
        END
        ENTRY.REC<AC.STE.CRF.TYPE> =  TYPE:'BL'
        GOSUB CALL.EB.ENTRY.REC.UPDATE
    END

*
    RETURN
********************************************************************************
CALL.EB.ENTRY.REC.UPDATE:
*------------------------*
    ENTRY.REC<AC.STE.INPUTTER> = "AL.RE.BAL.MOVE"
    CURRTIME = ""
    TDATE = DATE()
    CALL ALLOCATE.UNIQUE.TIME(CURRTIME)
    UNIQUE.ID = TDATE:CURRTIME

    CURR.ENTRY.REC = ENTRY.REC

    CALL EB.ENTRY.REC.UPDATE(UNIQUE.ID, ENTRY.REC, "R")

    ENTRY.REC = CURR.ENTRY.REC

*
    RETURN

********************************************************************************
WRITE.RE.POS.BAL:
*---------------*

    RE.POS.BAL.REC<POS.BAL.LAST.UPDATE> = TODAY
    RE.POS.BAL.REC <POS.BAL.CURR.POS.IDS> = POS.KEYS
    RE.POS.BAL.REC <POS.BAL.FWD.POS.IDS> = FWD.POS.KEYS

    CALL F.WRITE("F.RE.POSITION.BALANCE",RE.POS.ID,RE.POS.BAL.REC)

    RETURN

********************************************************************************
FATAL.ERROR:
*----------*

    CALL FATAL.ERROR('AL.RE.BAL.MOVE')
*
    RETURN
*--------------------------------------------------------------------------------
    END

