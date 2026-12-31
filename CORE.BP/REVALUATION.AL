*-----------------------------------------------------------------------------
* <Rating>-89</Rating>
*-----------------------------------------------------------------------------
* Version n dd/mm/yy  GLOBUS Release No. G15.2.00 03/02/05

    SUBROUTINE REVALUATION.AL(ID.LIST)

*------------------------------------------------------------------------
*
*             REVALUATION OF ASSETS & LIABLITIES
*
*             AUTHOR   :-    C PIUMARTA
*              DATE    :-    01 OCT 1986
*              VERSION :-    01
*             SPEC REF :-    NONE
*
* 18/05/93 - GB9300871
*            Pass position key to exception log.
*
* 19/04/95 - GB9500507
*            Split revaluation by categories depending on DR or CR
*
* 21/04/97 - GB9700339
*            EB.ACCOUNTING must be called instead of EOD.ACCOUNTING
*
* 10/12/97 - GB9701430
*            Changes for revaluation enhancements.
*
* 11/03/98 - GB9800235
*            Profits must always be posted in the case of asset & liab
*
* 17/03/98 - GB9800273
*            If revaluation parameters do not exist for Asset & Liab
*            the program must abort.
*
* 28/01/99 - GB9900113
*            Read the new REVAL.RATE for the currency market from CURRENCY
*            and pass it to MIDDLE.RATE.CONV.CHECK
*
* 25/01/00 - GB0000048
*            For the Asset and Liability Revaluation if the
*            Position records for a particular currecny net to
*            zero, there is no processing to check that the
*            Local equivalents also net to zero. Thusif there
*            is no Consolidate.Asst.Liab records then an out of
*            balance situation can occur.
*
* 13/03/01 - GB0001217
*            Changes has been done to see that the position file is
*            updated correctly when the reval rate is captured and
*            neither ccy is local.
*
* 18/06/01 - GB0101832
*            The change in GB0000048 has led to an Eod crash when the
*            last Id is nul. In this case revert to the old method of
*            finding Dealer Desk
*
* 07/12/01 - CI-10000465
*            Even when the entire position is a loss
*            the system posts it as a debit to the profit code
*            for A/L revaluation
*
* 09/08/02 - EN_10000937
*            Multi-Threading of REVALUATION.AL
*            This is the MAIN routine of the Multi-Threaded job
*
* 23/10/02 - GLOBUS_EN_10001427
*            Conversion Of all Error Messages to Error Codes
*
* 26/11/02 - CI_10004392
*            Account Officer in the categ entry is wrongly reported
*            so changes were included so that account officer for each
*            dealerdesk should be reporteedinthe categ.entry insted of
*            the account officer given inthe default DealerDesk
*
* 30/06/03 - EN_1001870
*            Ignore unauthorised and future transctions from the
*            revaluation for t24
* 15/07/03 - BG_100004804
*            Make sure we handle the correct company for multi book
*
* 26/08/03 - BG_100005038
*            modification description included for the CI_10004392
* 12/09/03 - BG_100005144
*            Assign variable before use
* 27/10/03 - BG_100005514
*            Set the correct amount to SD.AMT1
*
* 11/12/03 - EN_10002090
*            Company level parameters in a MB environment.
*            Moved the reading of REVALUATION.PARAMETER  file from LOAD routine to this RECORD routine
*
* 22/01/04 - GLOBUS_CI_10016769
*            Incorrect/Superflous CATEG.ENTRY raised during Asset Revaluation.
*            This is bcos LCY.AMOUNT is not correctly extracted from POSITION record
*
*  9/02/03 - GLOBUS_CI_10017184
*            Reval Reports are not getting generated properly due to (EB.TRANS)
*            transaction mgmt at EOD
* 04/05/04 - GLOBUS_CI_10019121
*            OLD.LCY is not assigned, as a result, the column LAST.REVALUATION
*            is not populated in the report REVALUATION.ASS.
*
* 19/05/04 - EN_10002275
*            Determine POS for AL.AI POSITION.TYPE as well as for AI and use
*            the relevant position index for subsequent processing for IAS39
*            Dual Accounting
*
* 28/07/04 - BG_100007020
*            get teh position type from the correct place
*
* 23/08/04 - BG_10007128
*            Revaluation of the position amount should include an
*            overall revaluation of the total amount to ensure that
*            no rounding errors are introduced
*
* 29/10/04 - CI_10024319
*            Categ entries must be raised only if BUY.AMT or LCY.AMT
*            is available.
*
* 03/02/05 - BG_100079813
*            For non-stop rate processing we need to use the currency update routine
*            to read the currency record
*
* 23/08/05 - CI_10033789
*            Adjust the Postion if Net FCY is 0 and
*            Net LCY is not 0.
*
* 15/02/06 - CI_10038954
*            Journal reval difference due to rounding off of position
*            if system date in multi valued.
*
* 21/02/06 - BG_100010357
*            The report file is being overwritten by the next record.
*            Don't convert the original list that is sent by BJC.
*
* 04/12/06 - BG_100012513
*            Not able to find LCY equiv upon calling EXCHRATE routine
*            when there is REVAL.RATE and neither ccy is local.
*            This results in booking of huge re-valuation P&L equiv to deal amt.
*
* 20/02/07 - CI_10047331
*            Update DEALER.DESK, POSITION.TYPE, CURRENCY.MARKET and SYSTEM.ID
*            fields on the CATEG.ENTRY
*
* 19/08/07 - EN_10003461
*            Position Accounting- Generation of accounting
*            1) Revalue the FCY position account and compare with LCY postion account.
*            2) Raise the set of entries (Stmt to LCY a/c and categ) for the revaluation amt.
*            3) Adjust the LCY account's difference to the last LCY a/c processed.
*            Ref : SAR-2007-03-14-0005
*
* 07/09/07 - BG_100015125
*            1)SUB account processing for Position accounts
*            2)Update the POS.CRF Work file even the revaluation amt is zero
*
* 03/10/07 - BG_100015318
*            The Position account should not be revalued twice , before merging the
*            Position.
*
* 25/10/07 - BG_100015562
*            The sum of local accounts after revaluation should be checked
*
* 27/11/07 - BG_100016070
*            The NNNN part needs to be made up of Dealer.desk and seq no.
*
* 04/12/07 - BG_100016162
*            Double revalution entries raised when using Position Account
*            Check if dealer deak has already been processed, if not then
*            revalue Position Account else skip revalue.
*
* 07/12/07 - BG_100016221
*            If an alpha char dealer deak has been used, then take the
*            first 2 char of the DEPT.FOR.REVAL to using in the Position
*            account
*
* 26/02/08 - CI_10053880
*            For IA, the Pos Type was just added to AL rather then adding
*            . position type.
*
* 08/03/08 - BG_100017536
*            Changes done to load the company correctly if books' positions
*            are revalued.
*
* 10/03/08 - BG_100017564
*            Changes done to check with previous position accts to avoid
*            the revaluation twice, in case non-numeric dealer desks with
*            same department.
*
* 07/08/08 - CI_10057156
*            Changes have been done to resolve the problem in updating the work
*            file REVAL.REPORT.
* 05/11/08 - CI_10058641
*            Lock POS.CRF.WORK before updating record.
*
* 25/11/08 - BG_100021009
*            Incorrect dealer desk on categ entry when default dealer desk 00
*            is used to find the CATEG code for revaluation. Save original DD
*            before calling READ.DEALER.DESK and reset after call.
*
* 10/01/09 - CI_10059991
*            REVALUATION.AL job hangs due to locking while reading POS.CRF.WORK
*            with null id.
*
* 27/07/11 - Defect-248294/ Task 251290
*            Perfomance issue. Instead of building batch build list with position ids
*            the ids were written into work file.
*
* 28/09/11 - DEFECT 276567 / 283617
*            Cob crash in REVALUATION.AL job when the ECB record read and Lock with the ID as Null.
*            Fix done to get the first available ECB record and its CAL Key to lock the file
*            FXXX.POS.CRF.WORK to avoid the Locking timeout.
*
* 05/09/2011 - DEFECT 230676 / TASK 270907
*              Changes done to take the CURR.ASSET.TYPE in ECB when OPEN.ASSET.TYPE is NILOPEN
*
*------------------------------------------------------------------------
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.POSITION
    $INSERT I_F.REVAL.REPORT
    $INSERT I_F.COMPANY
    $INSERT I_F.DATES
    $INSERT I_F.CURRENCY
    $INSERT I_F.DEALER.DESK
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.REVALUATION.PARAMETER
    $INSERT I_REVALUATION.AL.COMMON
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_F.ACCOUNT
    $INSERT I_F.EB.POSITION.PARAMETER
*
*------------------------------------------------------------------------
*
    GOSUB INITIALISE
    LOOP
        REMOVE POSITION.ID FROM POS.ID.LIST SETTING YD
    WHILE POSITION.ID:YD
        MKT.TYP.DSK.CCY = POSITION.ID[1,17]       ;* include company code
        GOSUB PROCESS
        LAST.REVAL.ID = POSITION.ID     ;* CI_10033789
    REPEAT
    GOSUB WRITE.REP ;* Update the reval report file
    IF NOT(PROCESS.ACCOUNT) THEN
        GOSUB RAISE.ACCOUNTING
    END
*
    GOSUB CHECK.TOTAL.POSITION          ;*Check Total net lcy position is Zero

    IF ID.COMPANY NE SAVE.ID.COMPANY THEN
        CALL LOAD.COMPANY(SAVE.ID.COMPANY)
    END

    RETURN
*
*---------------------------------------------------------------------
RAISE.ACCOUNTING:
*=================
** Raise the reval entries for the P&L calculated
*
    TOT.DLR.DESKS = DCOUNT(DEALER.DESKS,FM)
    FOR I = 1 TO TOT.DLR.DESKS
        POST.PROFIT = PROFIT.AMT<I>
        DEALER.DESK.ID = DEALER.DESKS<I>
        GOSUB DO.ACCOUNTING
    NEXT I

    RETURN
*
***********************************************************************
*
*** <region name= CHECK.TOTAL.POSITION>
CHECK.TOTAL.POSITION:
*** <desc>Check Total net lcy position is Zero </desc>
*** <desc>Check for total position Zero </desc>
** Check to see if the total position is zero
** in this case we must ensure that the total local equiv and
** reval is also zero. If we don't you could have no CAL records
** and therefore the system would be out of balance. Adjust the
** 00 desk
*
    BEGIN CASE
        CASE PROCESS.ACCOUNT
            IF CHECK.AC.AMT = 0 THEN
                IF CHECK.AC.LCY.AMT <> 0 THEN
                    POST.PROFIT = CHECK.AC.LCY.AMT
                    DEALER.DESK.ID = '00'
                    CHECK.LCY = CHECK.AC.LCY.AMT
                    IF STORED.POS.ID = '' THEN
                        STORED.POS.ID = LAST.REVAL.ID
                    END
                    GOSUB UPDATE.POSITION
                    OUR.REF = FCY.ACC.ID
                    GOSUB DO.ACCOUNTING
                END
            END
        CASE OTHERWISE
            IF CHECK.AMT1 = 0 THEN
                IF CHECK.LCY <> 0 THEN
                    POST.PROFIT = CHECK.LCY
                    DEALER.DESK.ID = '00'
                    IF STORED.POS.ID = '' THEN
                        STORED.POS.ID = LAST.REVAL.ID
                    END
                    GOSUB UPDATE.POSITION
                    GOSUB DO.ACCOUNTING
                END
            END
    END CASE

    RETURN
*** </region>
*-----------------------------------------------------------------------------
INITIALISE:
*
** Dimension arrays
*
    EQUATE DEPARTMENT.CODE TO ACCOUNT.OFFICER
    SAVE.ID.COMPANY = ID.COMPANY
*
** A list of position keys is supplied separated by a _ convert
** this to field marks
*
    GOSUB GET.ID.LIST
*
    CO.CODE = POS.ID.LIST[1,9]          ;* All positions will be the same company
    POS.CCY = POS.ID.LIST[15,3]         ;* All positions are same currency
    POS.MKT = POS.ID.LIST[10,1]         ;* All have the same market
    POS.TYPE = POS.ID.LIST[11,2]        ;* All have the same position type
    POS.GRP.ID = POS.ID.LIST[1,12]:POS.CCY        ;* Common part of key
    REP.KEY = POS.GRP.ID:"-AL"          ;* Key fpr revaluation report file

    IF CO.CODE NE ID.COMPANY THEN
        CALL LOAD.COMPANY(CO.CODE)
    END
*
** Set up company specific data
*
    LOCAL.CCY = ''  ;* Local Ccy for company
    PERIOD.END = '' ;* Company period end
    LOCAL.DECS = '' ;* Local ccy decimals
    CALL EB.CO.BATCH.SETUP(CO.CODE, LOCAL.CCY, PERIOD.END, LOCAL.DECS, "LOAD", "")
*
** Read the currency record for the position currency
*
    R.CURRENCY = ''
    ERR.MSG = ''
    CALL GET.CURRENCY.RECORD("", POS.CCY, R.CURRENCY, ERR.MSG)
    LOCATE POS.MKT IN R.CURRENCY<EB.CUR.CURRENCY.MARKET,1> SETTING POS THEN
        RATE.TO.USE = R.CURRENCY<EB.CUR.REVAL.RATE,POS>
    END ELSE
        RATE.TO.USE = ''
    END
*
** Define variables
*
    MULTI.STMT = ""
    MKT.TYP.DSK.CCY = ''
    REP.REC = ''
    POST.PROFIT = 0
    PROFIT.AMT = ''
    DEALER.DESKS = ''         ;* List of dealer desks revalued
    PREVIOUS.POS.ACCTS = ''
    CHECK.AMT1 = 0
    CHECK.LCY = 0
    CHECK.AC.AMT = 0
    CHECK.AC.LCY.AMT = 0
    JDATE = R.DATES(EB.DAT.JULIAN.DATE)[3,5]
    LOCAL.FORMAT = 'MD':LOCAL.DECS
    LAST.REVAL.ID = ''        ;* CI_10033789
    STORED.POS.ID = ''        ;* CI_10033789
*
    Y.REVAL.PARAM.ID = ''
    Y.ERR = ''
    R.REVALUATION.PARAMETER = ''
    CALL EB.READ.PARAMETER(FN.REVALUATION.PARAMETER,'N','',R.REVALUATION.PARAMETER,Y.REVAL.PARAM.ID,FV.REVALUATION.PARAMETER,Y.ERR)

* Locate the position for Asset & Liab multi-value set
*
    IF POS.TYPE = "TR" THEN
        CHK.TYPE = "AL"
    END ELSE
        CHK.TYPE = "AL.":POS.TYPE
    END
    LOCATE CHK.TYPE IN R.REVALUATION.PARAMETER<REVAL.P.APPLIC.ID,1> SETTING APPLIC.POS ELSE
        E ="FX.RTN.REVAL.PARAMS.ASSET.LIAB.DO.NOT.EXIST"
        GOTO FATAL.ERROR
    END
*
    IF PROCESS.ACCOUNT THEN
        MKT.TYPE = POS.MKT:POS.TYPE
        LOCATE MKT.TYPE IN R.EB.POSITION.PARAMETER<EB.POS.CCYMKT.POSTYPE,1> SETTING POS.VAL THEN
            ACCT.CATEG = R.EB.POSITION.PARAMETER<EB.POS.AL.CATEG,POS.VAL>
        END
    END

    RETURN
*
***********************************************************************
GET.ID.LIST:
***********
    CALL F.READ(FN.REVALUATION.AL.WRK,ID.LIST,POS.ID.LIST,FV.REVALUATION.AL.WRK,ERR)
    RETURN
************************************************************************
*
PROCESS:
*
    POS.REC = ''
    CALL F.READU("F.POSITION", POSITION.ID, POS.REC, FV.POSITION, "", "")
    IF PROCESS.ACCOUNT THEN
        PROFIT = ''
        GOSUB PROCESS.ACCOUNTS          ;*Process and revalue the position accounts
        PROFIT += POST.PROFIT
        POST.PROFIT = 0
    END
    GOSUB CALCULATE.PROFIT.LOSS
    CALL F.WRITE("F.POSITION", POSITION.ID, POS.REC)
*
* If the currency market, position type, dealer desk or currency has changed
* then generate a category entry for the profit/loss created, if any.
* Entries should be raised Dealer.Desk wise so the Dealer.Desks are collected into a Dealer.Desks array and
* profit for the corresponding Dealer.Desk are collected into the Profit.Amt array
*
    DEALER.DESK.ID = POSITION.ID[13,2]
    LOCATE DEALER.DESK.ID IN DEALER.DESKS<1> SETTING DPOS ELSE
        DEALER.DESKS<DPOS> = DEALER.DESK.ID
    END
    PROFIT.AMT<DPOS> += PROFIT

* CI_10033789 S
* If there is an adjustment and it a real position record
    IF PROFIT AND REAL.POS THEN
        IF POSITION.ID > STORED.POS.ID THEN
            STORED.POS.ID= POSITION.ID
        END

    END
* CI_10033789 E
*
* Accumulate revaluation amounts. For reports
*
    REP.REC<EB.REVREP.FOR.AMT> += AMT1
    REP.REC<EB.REVREP.BEF.LCY> += OLD.LCY
    REP.REC<EB.REVREP.AFT.LCY> += NEW.LCY
    REP.REC<EB.REVREP.EXCHPL> += PROFIT
    POST.PROFIT += PROFIT

    CHECK.AMT1 += AMT1
    CHECK.LCY += NEW.LCY
*
    RETURN
*
*-----------------------------------------------------------------------------

*** <region name= PROCESS.ACCOUNTS>
PROCESS.ACCOUNTS:
*** <desc>Process and revalue the position accounts </desc>
    POST.PROFIT = 0
    GOSUB GET.POSITION.ACCOUNTS         ;* Form the Account Number
    MAIN.ACC.ID = FCY.ACC.ID
    IF NOT(ACC.PROCESSED) THEN
        ACCT.ID = MAIN.ACC.ID
        GOSUB READ.ACCOUNT
        IF R.ACC AND NOT(R.ACC<AC.CONTINGENT.INT>) THEN
            YTOT.BAL = ''
            R.FCY.AC.SUB.ACC = ''
            GOSUB GET.SUB.ACCOUNTS      ;* Get All the sub accounts
            IF R.AC.SUB.ACCOUNT THEN
                R.FCY.AC.SUB.ACC = R.AC.SUB.ACCOUNT
            END
            GOSUB PROCESS.SUB.ACCOUNTS  ;* Process All the sub accounts and accumulate the balances
            SD.OLD.AMT1  = YTOT.BAL
            CHECK.AC.AMT += SD.OLD.AMT1 ;* Keep a total for all the FCY postion accounts
            RATE = RATE.TO.USE
            CCY.2 = POSITION.ID[18,3]
            GOSUB PERFORM.REVAL         ;* Used to revalue the CCY POS A/c Balance
            * Now Process the LCY position accounts
            MAIN.ACC.ID = LCY.ACC.ID
            GOSUB GET.SUB.ACCOUNTS
            YTOT.BAL = ''
            GOSUB PROCESS.SUB.ACCOUNTS
            OLD.LCY.BAL = YTOT.BAL
            CHECK.AC.LCY.AMT += SD.NEW.LCY        ;* Keep a total for all the LCY position accounts
            POST.PROFIT = SD.NEW.LCY  - (OLD.LCY.BAL * -1)  ;*compare with the LCY POS A/c Balance
            OUR.REF = FCY.ACC.ID
            GOSUB AL.REVAL.RATE
            GOSUB UPDATE.CRF.WORK       ;*Update the work file with id as CRF key used in EOD.RE.REVALUATION
            IF POST.PROFIT THEN
                GOSUB DO.ACCOUNTING
            END
        END
    END
    RETURN
*** </region>
*-----------------------------------------------------------------------------

*** <region name= GET.SUBDIV.CODE>
GET.POSITION.ACCOUNTS:
*** <desc>Get the Subdivision code </desc>
    DEALER.DESK.ID = POSITION.ID[13,2]
    CALL CACHE.READ('F.DEALER.DESK',DEALER.DESK.ID,R.DEALER.DESK,YERR)
    DEPT.FOR.REVAL = R.DEALER.DESK<FX.DD.DEPT>
    IF NUM(DEALER.DESK.ID) THEN
        SUBDIV = DEALER.DESK.ID:'01'
    END ELSE
        SUBDIV = FMT(DEPT.FOR.REVAL,"4'0'R")[1,2]:'01'
    END
*
    FCY.ACC.ID = POS.CCY:LCCY:ACCT.CATEG:SUBDIV
    LCY.ACC.ID = LCCY:POS.CCY:ACCT.CATEG:SUBDIV
*
    IF C$MULTI.BOOK THEN
        FCY.ACC.ID:= R.COMPANY(EB.COM.SUB.DIVISION.CODE)    ;* Sub-division code check this
        LCY.ACC.ID:= R.COMPANY(EB.COM.SUB.DIVISION.CODE)    ;* Sub-division code check this
    END
    ACC.PROCESSED = 0
    LOCATE DEALER.DESK.ID IN DEALER.DESKS<1> SETTING NOTHING THEN
        ACC.PROCESSED = 1
    END
    LOCATE FCY.ACC.ID IN PREVIOUS.POS.ACCTS<1> SETTING AC.POS THEN
        ACC.PROCESSED = 1
    END ELSE
        PREVIOUS.POS.ACCTS<AC.POS> = FCY.ACC.ID
    END
*
    RETURN
*** </region>
*-----------------------------------------------------------------------------

*** <region name= READ.ACCOUNT>
READ.ACCOUNT:
*** <desc>Read and get the Position account record </desc>
    CALL F.READ(FN.ACCOUNT,ACCT.ID,R.ACC,FV.ACCOUNT,AC.ER)
    RETURN
*** </region>
***********************************************************************
*
CALCULATE.PROFIT.LOSS:
*
    IF NOT(PROCESS.ACCOUNT) THEN
        PROFIT = ''
    END
    CCY.2 = POSITION.ID[18,3]
    OLD.REVAL.AMT = POS.REC<CCY.POS.FWD.REVAL.POSTED>
*
** Ignore unauhtorised and forward updates
*
    PROFIT.CCY = '' ; LAST.MV = '' ; NO.SPLITS = 0
    OLD.AMT1 = '' ; OLD.AMT2 = '' ; OLD.LCY = ''
    AMT1 = '' ; AMT2 = '' ; NEW.LCY = '' ; IND = ''
*
    REAL.POS = ''   ;* CI_10033789
    LOOP
        IND +=1
    WHILE POS.REC<CCY.POS.SYSTEM.DATE,IND>
        IF POS.REC<CCY.POS.SYSTEM.DATE,IND> NE 'UNAUTH' AND POS.REC<CCY.POS.SYSTEM.DATE,IND> <= TODAY THEN
            REAL.POS = 1      ;* CI_10033789
            LAST.MV = IND     ;* Used for possible adjustment at the end
            NO.SPLITS += 1    ;* Number of position amount splits
            RATE = RATE.TO.USE          ;* Ensure we don't lose the reval rate
            SD.OLD.AMT1 = POS.REC<CCY.POS.SD.AMOUNT.1,IND>
            SD.OLD.AMT2 = POS.REC<CCY.POS.SD.AMOUNT.2,IND>
            SD.OLD.LCY = POS.REC<CCY.POS.SD.LCY.AMOUNT,IND>
            *
            GOSUB PERFORM.REVAL

            SD.AMT2 = SD.AMT2 * (-1)
            IF NOT(PROCESS.ACCOUNT) THEN
                PROFIT += SD.OLD.LCY - SD.NEW.LCY
                PROFIT.CCY += SD.AMT2 - SD.OLD.AMT2
            END
            POS.REC<CCY.POS.SD.AMOUNT.2,IND> = SD.AMT2
            POS.REC<CCY.POS.SD.LCY.AMOUNT,IND> = SD.NEW.LCY
            *
            ** Keep an a total for the whole position
            *
            AMT1 += SD.AMT1
            AMT2 += SD.AMT2
            NEW.LCY += SD.NEW.LCY
            OLD.LCY += SD.OLD.LCY
            *
        END
    REPEAT
*
** As we are now revaluing each individual component of the position it's
** possible that this could introduce a rounding difference when compared
** to a single reval of the total position. So we'll do a reval on the
** total amount and adjust the last multi-value position if a difference
** is found
*
    IF LAST.MV AND NO.SPLITS GT 1 THEN  ;* Only check is there is more than one m/v
        RATE = RATE.TO.USE
        SD.OLD.AMT1 = AMT1    ;* Total Fgn amount
        GOSUB PERFORM.REVAL
        ADJUSTMENT = SD.NEW.LCY - NEW.LCY         ;* Difference between total and sum of revalued total
        POS.REC<CCY.POS.SD.LCY.AMOUNT,LAST.MV> += ADJUSTMENT          ;* Adjust the last figure
        IF NOT(PROCESS.ACCOUNT) THEN
            PROFIT -= ADJUSTMENT        ;* And the P&L to be posted
        END
    END
*
** The new position value should be the sum of the amount2 and
** the local equiv both of which should have been recalculated
*
    POS.REC<CCY.POS.AMOUNT.2> = SUM(POS.REC<CCY.POS.SD.AMOUNT.2>)
    POS.REC<CCY.POS.LCY.AMOUNT> = SUM(POS.REC<CCY.POS.SD.LCY.AMOUNT>)
*
    RETURN
*
*--------------------------------------------------------------------------------------
PERFORM.REVAL:
*=============
** Calculate the local equivalent based on the rate supplied (if present)
** Where a rate is supplied and the 2 currencies are not local do this in 2 stages
*
    SD.AMT1 = SD.OLD.AMT1     ;* BG_100005514
    SD.AMT2 = ""
    BASE = ""
    DIFF = ""
    SD.NEW.LCY = ""
    RETURN.CODE = ''
    IF RATE AND POS.CCY NE LCCY AND CCY.2 NE LCCY THEN
        *
        * there is a reval rate and neither ccy is local
        * first call to calculate NEW.LCY amount at reval rate for ccy.1 and lccy
        *
        NUL.SD.AMT2 = ""
        CALL EXCHRATE(POS.MKT,POS.CCY,SD.AMT1,LCCY,NUL.SD.AMT2,BASE,RATE,DIFF,SD.NEW.LCY,RETURN.CODE)
        *
        * second call to calculate AMT2 at mid cross rate
        *
        RATE = "" ; BASE = "" ; NULL.LCY = ""
        CALL EXCHRATE(POS.MKT,POS.CCY,SD.AMT1,CCY.2,SD.AMT2,BASE,RATE,DIFF,NULL.LCY,RETURN.CODE)
    END ELSE
        CALL EXCHRATE(POS.MKT,POS.CCY,SD.AMT1,CCY.2,SD.AMT2,
        BASE,RATE,DIFF,SD.NEW.LCY,RETURN.CODE)
    END
*
    RETURN
*
***********************************************************************
DO.ACCOUNTING:
** This doesn't actually do accounting now, it writes the P&L entries
** to a work file to be posted in the Post routine
*
    GOSUB READ.DEALER.DESK
    ACCOUNT.OFFICER = R.DEALER.DESK<FX.DD.DEPT>
*
    LCY.AMT = OCONV(ICONV(POST.PROFIT,LOCAL.FORMAT),LOCAL.FORMAT)
*
    BUY.AMT = ""    ;* Convert the local amount back into ccy at reval rate
    CALL EXCHRATE(POS.MKT,POS.CCY,BUY.AMT,LCCY,POST.PROFIT,'',REVAL.RATE,'','','')
*
    IF POST.PROFIT GT 0 THEN
        TRANSACTION.CODE = R.REVALUATION.PARAMETER<REVAL.P.PRFT.CR.TXN.CD,APPLIC.POS>
    END ELSE
        TRANSACTION.CODE = R.REVALUATION.PARAMETER<REVAL.P.PRFT.DB.TXN.CD,APPLIC.POS>
    END
* Allow translation:
    IF PROCESS.ACCOUNT THEN
        NARR = 'Revaluation For '
        CALL TXT(NARR)
        NARR := OUR.REF
    END ELSE
        NARR = 'A/L REVALUATION FOR '
        CALL TXT(NARR)
        NARR := POS.CCY
    END
*
*     Fetch CATEGORY CODE from DEALER.DESK.
*     If the dealer desk record for the desk being revalued does not
*     contain the code for the market in question then fetch the code
*     on dealer desk "00".
*
    LOCATE POS.MKT IN R.DEALER.DESK<FX.DD.CURRENCY.MARKET,1> SETTING MKT.POS ELSE
        SAVE.DD = DEALER.DESK.ID
        DEALER.DESK.ID = '00'
        GOSUB READ.DEALER.DESK
        DEALER.DESK.ID = SAVE.DD
        LOCATE POS.MKT IN R.DEALER.DESK<FX.DD.CURRENCY.MARKET,1> SETTING MKT.POS ELSE
            LOCATE "1" IN R.DEALER.DESK<FX.DD.CURRENCY.MARKET,1> SETTING MKT.POS ELSE
                MKT.POS = ''
            END
        END
    END
*
    IF MKT.POS THEN
        IF POST.PROFIT > 0 THEN         ;* CREDIT
            CATEG.FOR.REVAL = R.DEALER.DESK<FX.DD.CR.REVAL.CATEG,MKT.POS>
        END ELSE    ;* DEBIT
            CATEG.FOR.REVAL = R.DEALER.DESK<FX.DD.DR.REVAL.CATEG,MKT.POS>
        END
        *
    END ELSE
        IF POST.PROFIT > 0 THEN
            CATEG.FOR.REVAL = R.REVALUATION.PARAMETER<REVAL.P.PRFT.CATEG, APPLIC.POS>
        END ELSE
            CATEG.FOR.REVAL = R.REVALUATION.PARAMETER<REVAL.P.LOSS.CATEG, APPLIC.POS>
        END
    END
    BEGIN CASE
        CASE (BUY.AMT OR LCY.AMT) AND PROCESS.ACCOUNT
            GOSUB CATEG.ENTRIES
            GOSUB STMT.ENTRIES    ;*Raise Stmt entries for the position accounts
            *GOSUB UPDATE.CRF.WORK ;*Update the work file with id as CRF key used in EOD.RE.REVALUATION
        CASE BUY.AMT OR LCY.AMT   ;* Only for Position
            OUR.REF = 'AL':JDATE:'00000'
            GOSUB CATEG.ENTRIES
    END CASE
    CALL F.WRITE('F.CATEG.ENTRY.WRK',POS.GRP.ID,MULTI.STMT)
*
*
    RETURN
*
**********************************************************************
*
CATEG.ENTRIES:
*
    STD.ENTRY = ""
    STD.ENTRY<AC.STE.COMPANY.CODE> = CO.CODE      ;* company from position record
    STD.ENTRY<AC.STE.AMOUNT.LCY> = LCY.AMT
    STD.ENTRY<AC.STE.TRANSACTION.CODE> = TRANSACTION.CODE
    STD.ENTRY<AC.STE.NARRATIVE> = NARR
    STD.ENTRY<AC.STE.PL.CATEGORY> = CATEG.FOR.REVAL
    STD.ENTRY<AC.STE.ACCOUNT.OFFICER> = ACCOUNT.OFFICER
    STD.ENTRY<AC.STE.PRODUCT.CATEGORY> = R.REVALUATION.PARAMETER<REVAL.P.PRFT.PROD.CATEG,APPLIC.POS>
    STD.ENTRY<AC.STE.CURRENCY> = POS.CCY
    STD.ENTRY<AC.STE.AMOUNT.FCY> = BUY.AMT
    STD.ENTRY<AC.STE.EXCHANGE.RATE> = REVAL.RATE
    STD.ENTRY<AC.STE.OUR.REFERENCE> = OUR.REF
    STD.ENTRY<AC.STE.DEPARTMENT.CODE> = DEPARTMENT.CODE
    STD.ENTRY<AC.STE.BOOKING.DATE> = TODAY
    STD.ENTRY<AC.STE.DEALER.DESK> = DEALER.DESK.ID
    STD.ENTRY<AC.STE.CURRENCY.MARKET> = POS.MKT
    STD.ENTRY<AC.STE.POSITION.TYPE> = POS.TYPE
    STD.ENTRY<AC.STE.SYSTEM.ID> = 'RV'
    MULTI.STMT<-1> = LOWER(STD.ENTRY)
    CALL F.WRITE('F.CATEG.ENTRY.WRK',POS.GRP.ID,MULTI.STMT)
    RETURN
*
**********************************************************************
*** <region name= STMT.ENTRIES>
STMT.ENTRIES:
*** <desc>Raise Stmt entries for the position accounts </desc>
    ENTRY.REC = ''
    GOSUB BUILD.BASE.ENTRY    ;*Build the Base entry
    ENTRY.REC = BASE.ENTRY
    ENTRY.REC<AC.STE.ACCOUNT.NUMBER> = LCY.ACC.ID
    ENTRY.REC<AC.STE.PRODUCT.CATEGORY> = ACCT.CATEG
    ENTRY.REC<AC.STE.CURRENCY> = LCCY
    ENTRY.REC<AC.STE.AMOUNT.LCY> = LCY.AMT * -1
    ENTRY.REC<AC.STE.NARRATIVE> = NARR
    ENTRY.REC<AC.STE.OUR.REFERENCE> = OUR.REF
    ENTRY.REC<AC.STE.TRANS.REFERENCE> = OUR.REF
    ENTRY.REC<AC.STE.TRANSACTION.CODE> = TRANSACTION.CODE
    ENTRY.REC<AC.STE.VALUE.DATE> = TODAY
    MULTI.STMT<-1> = LOWER(ENTRY.REC)
    RETURN
*** </region>
*
*** <region name= BUILD.BASE.ENTRY>
BUILD.BASE.ENTRY:
*** <desc>Build the Base entry </desc>
    BASE.ENTRY = ""
    BASE.ENTRY<AC.STE.COMPANY.CODE> = CO.CODE
    BASE.ENTRY<AC.STE.SYSTEM.ID> = 'RV' ;*Should be a special SYSTEM.ID
    BASE.ENTRY<AC.STE.BOOKING.DATE> = TODAY
    BASE.ENTRY<AC.STE.POSITION.TYPE> = POS.TYPE
    BASE.ENTRY<AC.STE.DEPARTMENT.CODE> = DEPARTMENT.CODE
    BASE.ENTRY<AC.STE.CURRENCY.MARKET> = POS.MKT
    RETURN
*** </region>
*** <region name= UPDATE.CRF.WORK>
UPDATE.CRF.WORK:
*** <desc>Update the work file with id as CRF key used in EOD.RE.REVALUATION </desc>
    GOSUB GET.CONSOL.KEY      ;*Get Consol key from EB.CONTRACT.BALANCES
    ID.POS.CRF.WORK = CONSOL.KEY
    R.POS.CRF.WORK = ""
    RETRY = ''      ;* CI_10058641
    CALL F.READU(FN.POS.CRF.WORK,ID.POS.CRF.WORK,R.POS.CRF.WORK,FV.POS.CRF.WORK,"",RETRY) ;* CI_10058641
    LOCATE ASST.TYPE IN R.POS.CRF.WORK<1,1> SETTING AST.POS ELSE
        INS ASST.TYPE BEFORE R.POS.CRF.WORK<1,AST.POS>
        INS '' BEFORE R.POS.CRF.WORK<2,AST.POS>
        INS '' BEFORE R.POS.CRF.WORK<3,AST.POS>
        INS '' BEFORE R.POS.CRF.WORK<4,AST.POS>
        INS '' BEFORE R.POS.CRF.WORK<5,AST.POS>
    END
    LOCATE OUR.REF IN R.POS.CRF.WORK<2,AST.POS,1> SETTING AC.POS ELSE
        INS OUR.REF BEFORE R.POS.CRF.WORK<2,AST.POS,AC.POS>
        INS '0' BEFORE R.POS.CRF.WORK<3,AST.POS,AC.POS>
        INS '0' BEFORE R.POS.CRF.WORK<4,AST.POS,AC.POS>
        INS '0' BEFORE R.POS.CRF.WORK<5,AST.POS,AC.POS>
    END
    R.POS.CRF.WORK<3,AST.POS,AC.POS> = SD.OLD.AMT1
    R.POS.CRF.WORK<4,AST.POS,AC.POS> = OLD.LCY.BAL
    R.POS.CRF.WORK<5,AST.POS,AC.POS> + = POST.PROFIT

    CALL F.WRITE(FN.POS.CRF.WORK,ID.POS.CRF.WORK,R.POS.CRF.WORK)
    RETURN
*** </region>

*** <region name= GET.CONSOL.KEY>
GET.CONSOL.KEY:
*** <desc>Get Consol key from EB.CONTRACT.BALANCES </desc>
    R.EB.CONTRACT.BAL = '' ; YERR = ''
    ECB.ID = FCY.ACC.ID
    GOSUB READ.EB.CONTRACT.BALANCES
    IF YERR = '' THEN
        CONSOL.KEY = R.EB.CONTRACT.BAL<ECB.CONSOL.KEY>
        ASST.TYPE  = R.EB.CONTRACT.BAL<ECB.OPEN.ASSET.TYPE>
    END ELSE
        IF R.FCY.AC.SUB.ACC THEN
            GOSUB  READ.ECB.AVAIL.SUB.ACCT
            CONSOL.KEY = R.EB.CONTRACT.BAL<ECB.CONSOL.KEY>
            ASST.TYPE  = R.EB.CONTRACT.BAL<ECB.OPEN.ASSET.TYPE>
        END
    END
    IF ASST.TYPE EQ 'NILOPEN' THEN
        ASST.TYPE = FIELD(R.EB.CONTRACT.BAL<ECB.CURR.ASSET.TYPE>,VM,1) ;* Take the CURRENT ASST TYPE
    END
    RETURN
*** </region>
************************************************************************
READ.ECB.AVAIL.SUB.ACCT:
************************
* when the Sub account created manually for the Position account and
* there is no transaction for the First sub account.
    SUB.ACCT.COUNT = ''
    SUB.ACT.ID = ''
    SUB.ACCT.COUNT =  DCOUNT(R.FCY.AC.SUB.ACC,FM)
    FOR SUB.ACT.ID =1  TO SUB.ACCT.COUNT
        R.EB.CONTRACT.BAL = ''
        ECB.ID = R.FCY.AC.SUB.ACC<SUB.ACT.ID>
        IF NOT(ECB.ID) THEN
            CONTINUE
        END
        GOSUB READ.EB.CONTRACT.BALANCES
        IF NOT(YERR) THEN
            RETURN
        END
    NEXT SUB.ACT.ID

    RETURN

READ.EB.CONTRACT.BALANCES:

    CALL F.READ('F.EB.CONTRACT.BALANCES',ECB.ID,R.EB.CONTRACT.BAL,F.EB.CONTRACT.BALANCES,YERR)

    RETURN
************************************************************************
READ.DEALER.DESK:
*
    R.DEALER.DESK = '' ; ERR.MSG = ''
    CALL CACHE.READ("F.DEALER.DESK", DEALER.DESK.ID, R.DEALER.DESK, ERR.MSG)
    IF ERR.MSG THEN
        TEXT = "MISSING DEALER.DESK RECORD &":DEALER.DESK.ID
        CALL FATAL.ERROR("REVALUATION.AL")
    END
    RETURN
*
**********************************************************************
WRITE.REP:
*
    FOR X = 1 TO 4
        IF INT(REP.REC<X>) = REP.REC<X> THEN
            IF NOT(COUNT(REP.REC<X>,'.')) THEN
                REP.REC<X> := ".00"
            END
        END
    NEXT X
    GOSUB AL.REVAL.RATE
    REP.REC<6> = REVAL.RATE
    CALL F.WRITE("F.REVAL.REPORT", REP.KEY, REP.REC)
*
    RETURN
*
*---------------------------------------------------------------------------
*
AL.REVAL.RATE:
*
* Get the mid rate.
*
    IF RATE.TO.USE THEN
        REVAL.RATE = RATE.TO.USE
    END ELSE
        LOCATE POS.MKT IN R.CURRENCY<EB.CUR.CURRENCY.MARKET,1> SETTING POS THEN
            REVAL.RATE = R.CURRENCY<EB.CUR.MID.REVAL.RATE,POS>
        END ELSE
            REVAL.RATE = ''
        END
    END

    RETURN
*
**********************************************************************
UPDATE.POSITION:
    POS.REC = ''
    CALL F.READU("F.POSITION", STORED.POS.ID, POS.REC, FV.POSITION, "", "")

    IND = ''
    DATE.POS = ''
    LOOP
        IND +=1
    WHILE POS.REC<CCY.POS.SYSTEM.DATE,IND>
        IF POS.REC<CCY.POS.SYSTEM.DATE,IND> NE 'UNAUTH' AND POS.REC<CCY.POS.SYSTEM.DATE,IND> <= TODAY THEN

            DATE.POS =1

            POS.REC<CCY.POS.SD.AMOUNT.2,IND> += CHECK.LCY
            POS.REC<CCY.POS.SD.LCY.AMOUNT,IND> -= CHECK.LCY
            EXIT
        END
    REPEAT

* If the Position Id used for adjustment has not been revalued or does not have any
* System date <= today, then insert update with today's date.

    IF DATE.POS = '' THEN

        LOCATE TODAY IN POS.REC<CCY.POS.SYSTEM.DATE,1> SETTING TOD.POS ELSE
            POS.REC<CCY.POS.SYSTEM.DATE,TOD.POS> = TODAY
        END

        POS.REC<CCY.POS.SD.AMOUNT.2,TOD.POS> += CHECK.LCY   ;* Different sign
        POS.REC<CCY.POS.SD.LCY.AMOUNT,TOD.POS> -= CHECK.LCY
    END

    POS.REC<CCY.POS.AMOUNT.2> = SUM(POS.REC<CCY.POS.SD.AMOUNT.2>)
    POS.REC<CCY.POS.LCY.AMOUNT> = SUM(POS.REC<CCY.POS.SD.LCY.AMOUNT>)
    CALL F.WRITE("F.POSITION", STORED.POS.ID, POS.REC)

    RETURN
*
***************************************************************************************************
GET.ACCOUNT.BALANCES:
* Get OPEN.ACTUAL.BAL using the core routine
    BALANCE.DATE = TODAY
    YBALANCE = ""
    CR.MVMT = ""
    DR.MVMT = ""
    ERR = ""
    CALL EB.GET.ACCT.BALANCE(ACCT.ID,R.ACC,"BOOKING",BALANCE.DATE,"",YBALANCE,CR.MVMT,DR.MVMT,ERR)
    RETURN
****************************************************************************************************

*
GET.SUB.ACCOUNTS:
*****************
    CALL F.READ(FN.AC.SUB.ACCOUNT,MAIN.ACC.ID,R.AC.SUB.ACCOUNT,FV.AC.SUB.ACCOUNT,AC.ER)
    IF R.AC.SUB.ACCOUNT THEN
        R.AC.SUB.ACCOUNT<-1> = MAIN.ACC.ID
    END ELSE
        R.AC.SUB.ACCOUNT = MAIN.ACC.ID
    END
    RETURN
*
PROCESS.SUB.ACCOUNTS:
*********************

    LOOP
        REMOVE ACCT.ID FROM R.AC.SUB.ACCOUNT SETTING YD
    WHILE ACCT.ID:YD
        GOSUB READ.ACCOUNT
        GOSUB GET.ACCOUNT.BALANCES      ;* Get the Open Actual Balance
        YTOT.BAL  += YBALANCE ;* Accumulated balance from all the sub accounts
    REPEAT
    RETURN
******************************************************************
*
FATAL.ERROR:
*
    TEXT = E ; CALL FATAL.ERROR('REVALUATION.AL')
*
    END
**********************************************************************

