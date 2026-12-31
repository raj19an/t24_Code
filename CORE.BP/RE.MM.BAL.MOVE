*-----------------------------------------------------------------------------
* <Rating>-368</Rating>
*-----------------------------------------------------------------------------
*
***********************************************************************
*
    SUBROUTINE RE.MM.BAL.MOVE(YKEY)
*
***********************************************************************
*
* This module processes the static changes for the MM application.
*
** All movements to the crf are now generated on-line in the accounting
** updates. The only processing here is that of :
** 1) Application STATIC changes
** 2) Customer STATIC changes
*
** 03/12/2002 - GLOBUS_EN_10001536
**              Re-write to be multi-threaded
*
* 28/01/2003 - BG_100003429
*             I_RE.INIT.CON insert routine is made obsolete
*             modifications are done to make a call to the routine
*             RE.INIT.CON
*
* 27/06/03 - GLOBUS_BG_100004676
*            Variable not initialised resulting in error msg during
*             EOD. Changes done accordingly.
*
* 18/10/03 - CI_10013774
*            While running the EOD, AC.CASH.POOL.MM crashed.
*
* 03/12/03 - BG_100005749
*            Changes made under the above-cd CI_10013774 has been revoked.
*
* 05/012/03- EN_10002097
*            For multi book accounting call EB.CONSOL.ACCOUNTING routine
*            instead of EB.UPDATE.CONSOL.ENTRY
*
* 04/03/04 - CI_10017823
*            MM Balance mismatch
*
* 09/03/04 - CI_10017960
*          - MM - Reversal - LMM.ACCOUNT.BALANCES - Not Deleted
*          - ACCBAL is written only for contracts which are not reversed
*          - Otherwise written in LMM.ACCOUNT.BALANCES.HIST
*
* 04/05/04 - BG_100006298
*            Transaction Management and Performance Fixes
*            Delete is performed on LMM.HISTORY.TODAY
*
* 26/05/04 - CI_10020154
*            MM Balance mismatch.
*
* 08/10/04 - CI_10023782
*            Extra SCH entries when static changes are processed.
*
* 13/10/04 - BG_100007497
*            Bug Fixes for G15.0.03 - Variable undefined problem
*
* 02/02/05 - CI_10026931
*            Problems in Money Market Non Stop processing
*            Removed the READ statement of LMM.HISTORY.TODAY
*
* 25/04/05 - BG_100008652
*            (Uploading the changes of CI_10025589)
*            Wrong updation of RE.LMM.BALANCES and FORWARD(SCH) spec ent
*
* 05/05/05 - EN_10002494
*            Removing the changes done in CI_10025589 in this routine.
*
* 30-12-05 - BG_100009950
*            Extraneous SCH entries generated for the periodic interest
*            schedule.
*
* 27/01/06 - BG_100010122
*            Raise Forward DB for loans and Forward CR for Deposits when
*            principal increase or decrease is made.
*
* 13/06/06 - EN_10002964
*            Changes done to update STATIC.CHANGE.TODAY instead of raising
*            Spec entries for generic static changes routine to process it.
*
* 22/06/06 - CI_10042072
*            Making MM field CURRENCY.MARKET as input field by
*            setting up MU.TXN.GRP.CCY.MKT makes EOD crash in
*            the job AC.CASH.POOL.MM
*
* 18/09/06 - EN_10002964 & BG_100012059
*            Changes done to remove below process,
*            a) Process of raising consol entries as it is now handled in
*               generic static change.
*            b) Updation of RE.LMM.BALANCES.
*
* 26/10/06 - BG_100012264
*            Updated the static.change.today record with product category
*            which will be used in raising spec entries for static changes.
*
* 22/11/06 - BG_100012467
*            Changes done to return from RE.MM.BAL.MOVE processing for
*            IHLD & INAU contracts.
*
* 29/12/06 - BG_100012675
*            Corrected a bug due to BG_100012467.
*
* 09/01/07 - BG_100012722
*            For reversed contract dont update static.change.today and
*            update link files only if consol.key is present.
*
* 23/01/07 - BG_100012819
*            Don't update.static.change.today if there is no EB.CONTRACT.BALANCE
*            record.
*
* 12/02/07 - BG_100012967
*            Dimensioned variable not used properly in IF condition.
*
* 12/10/07 - BG_100015417/ TTS0706015
*            The fix done through the cd BG_100013768 is reverted. And changes
*            are done not to update SCT for liquidated contracts.
*
* 19/09/08 - BG_100020044
*            Rating Reduction
*
* 13/11/08 - BG_100020820
*            New field CONTRACT.VALUE.DATE is introduced in STATIC.CHANGE.TODAY to update
*            Value date in EB.CONTRACT.BALANCES
*
* 10/02/09 - CI_10060503
*            INTEREST.RATE field in EB.CONTRACT.BALANCES is not updated for
*            Floating Rate MM.
*
* 28/05/09 - EN_10004064
*            Moving Link file update from Application process to Core.
*            Update STATIC.CHANGE.TODAY with txn.code as 'STA'
*
* 12/07/10 - Defect 52780 / Task 65727
*            Performance problem in LMM.STATIC.UPDATE such that
*            for all MM contracts STATIC.CHANGE.TODAY is updated
*
* 09/09/10 - Defect-81515/Task-85030
*            Fields INTEREST.RATE and INTEREST.BASIS in EB.CONTRACT.BALANCES file
*            not get updated for the Forward value dated MM contract.
*
***********************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.LMM.ACCOUNT.BALANCES
    $INSERT I_F.MM.MONEY.MARKET
    $INSERT I_F.LMM.EOD.LIST
    $INSERT I_F.LMM.HISTORY.LIST
    $INSERT I_F.LMM.INSTALL.CONDS
    $INSERT I_F.LMM.SCHEDULES.PAST
    $INSERT I_F.RE.LMM.INT.PAYMENT
    $INSERT I_F.CONSOLIDATE.COND
    $INSERT I_F.CATEG.ENTRY
    $INSERT I_F.RE.LMM.BALANCES
    $INSERT I_F.USER
    $INSERT I_F.DATES
    $INSERT I_F.LMM.SCHEDULES
    $INSERT I_F.CONSOL.ENT.TODAY
    $INSERT I_LMM.STATIC.UPDATE.COMMON
    $INSERT I_F.STANDARD.SELECTION
    $INSERT I_F.DEPT.ACCT.OFFICER
    $INSERT I_RE.INIT.COMMON
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_F.STATIC.CHANGE.TODAY
    $INSERT I_F.BASIC.INTEREST
    $INSERT I_F.BASIC.RATE.TEXT
*
*----------------------------------------------------------------------------------------
* Main Control
*
    GOSUB INITIALISE
    GOSUB READ.MM.FILES
*
    IF NOT(Y.MM.REC.FOUND) THEN
        RETURN
    END
* Check whether to process for static change
    GOSUB CHECK.STATIC.UPDATE
    IF PROCEED.STATIC.UPDATE THEN
        *
        * Decide on the type of process done
        *
        GOSUB DETERMINE.PROCESS.TYPE

        GOSUB PROCESS.STATIC.CHANGES
        GOSUB PROCESS.SCHEDULE.CHANGES
        IF NOT(REVERSED.CONTRACT OR Y.MM.REC(MM.STATUS) MATCHES "LIQ":VM:"MAT") AND Y.EBC.REC(ECB.CONSOL.KEY) THEN      ;* Don't update for reversed/liquidated contracts or contracts with no ECB.
            GOSUB CALL.UPDATE.STATIC.CHANGE.TODAY
        END
        GOSUB ACCUM.MOVEMENTS
        GOSUB UPDATE.LINK.FILE          ;* Break CRF link
        GOSUB DELETE.LMM.HISTORY.TODAY
    END
*
    RETURN
*
***********************************************************************
*
INITIALISE:
**********
    DIM Y.MM.REC(MM.AUDIT.DATE.TIME)
    DIM Y.EBC.REC(200)

    YHIST.PROCESS = ""
    YEXCHANGE.RATE = ""
    YY.LCLAMT = ""
    REVERSED.CONTRACT = ''
    YHIS.NO = 0
    R.STATIC =''
    OLD.CONSOL.KEY = ""

    CRF.PROD = "MM"  ;  CRF.TXN = ''
    CNT = 0
    PROCEED.STATIC.UPDATE = ""

    FN.BASIC.RATE.TEXT = 'F.BASIC.RATE.TEXT'
    F.BASIC.RATE.TEXT = ''
    CALL OPF(FN.BASIC.RATE.TEXT,F.BASIC.RATE.TEXT)

    RETURN
*
*******************
GET.CCY.MARKET.DET:
*******************
*--- Different interest market is not used so far and so removed
*    in the process of moving MM to ECB.Also EB.CONTRACT.BALANCE
*    does not hold interest consol key.

* Call routine to intialise common area used for future currency
* market calculations.
*
    Y.MVMT.ID = ""
    Y.CALL.TYPE = 1
    Y.TXN.CCY.MKT = ''
    GOSUB FIND.MARKET
*
** Find the currency market for Interest
*
    Y.CALL.TYPE = '4'
    Y.MVMT.ID = 'INTEREST'
    Y.TXN.CCY.MKT = YCCY.MKT
    GOSUB FIND.MARKET
    INTEREST.MKT = Y.CALL.CCY.MKT
*
    RETURN
*
************
FIND.MARKET:
************
*
    Y.APPL.ID = 'MM'
    Y.CALL.CCY.MKT = ''
    YERR.CODE = ''
    YERR.MSG = ''
*
    CALL FIND.CCY.MKT(Y.APPL.ID, Y.CALL.TYPE, Y.MVMT.ID, Y.CALL.CCY.MKT,
    Y.TXN.CCY.MKT, YERR.CODE, YERR.MSG)
*
    IF YERR.CODE THEN
        E = "MM.RTN..CCY.MKT.1":FM:YERR.MSG
        GOSUB FATAL.ERROR
    END
*
    RETURN

***********************************************************************
*
ACCUM.MOVEMENTS:
****************
* INTEREST Processing
*
    Y.INT.REC.READ = ""
*
* raise entries if liq flag  <> 'D'
*
    IF Y.MM.REC(MM.LIQ.DEFER.INTEREST) NE 'D' THEN
        *
        *  Do not process interest if contract is fiduciary
        *
        IF Y.FID.CONTRACT THEN
            NULL
        END ELSE
            IF Y.MM.BAL.REC<LD27.OUTS.OVER.DUE.INT> NE "" THEN
                GOSUB OVERDUE.INTEREST.PROCESS
            END
            *
            IF Y.MM.BAL.REC<LD27.INT.PAYABLE.UCL> NE "" THEN
                GOSUB INT.PAYABLE.UNCLAIMED.PROCESS
            END
        END
    END
*
*
* Process details held in LMM.SCHEDULES.PAST file
*
    IF Y.FID.CONTRACT THEN
        NULL
    END ELSE
        *
        *  Skip processing of schedules past for fiduciary contracts
        *
        GOSUB PROCESS.SCHEDULES.PAST
    END
*
* Write back or delete RE.LMM.INT.PAYMENT record
*
    IF Y.INT.REC.READ THEN
        Y.TEMP = Y.INT.PMNT.REC<RE.LIP.INTEREST.RECEIVE>
        Y.TEMP := Y.INT.PMNT.REC<RE.LIP.INTEREST.PAYABLE>
        Y.TEMP := Y.INT.PMNT.REC<RE.LIP.COMMISSION.RECVE>
        IF Y.TEMP <> "" THEN
            GOSUB WRITE.INT.PAYMENT
        END ELSE
            GOSUB DELETE.INT.PAYMENT
        END
    END

    RETURN
*
*
OVERDUE.INTEREST.PROCESS:
*************************
*
    IF Y.INT.REC.READ = "" THEN
        GOSUB READ.INT.PAYMENT
    END

    Y.INT.PMNT.REC<RE.LIP.INTEREST.RECEIVE> = Y.MM.BAL.REC<LD27.OUTS.OVER.DUE.INT>
    RETURN
*
*************************************************************************
*
INT.PAYABLE.UNCLAIMED.PROCESS:
******************************
*
    IF Y.INT.REC.READ = "" THEN
        GOSUB READ.INT.PAYMENT
    END

    Y.INT.PMNT.REC<RE.LIP.INTEREST.PAYABLE> = Y.MM.BAL.REC<LD27.INT.PAYABLE.UCL>
    RETURN
*
*************************************************************************
*
PROCESS.SCHEDULES.PAST:
***********************
*
    Y.PROCESS.DATE = 0
    LOOP
        Y.PROCESS.DATE += 1
    UNTIL Y.JULDATES<Y.PROCESS.DATE> = ""
        Y.SCHD.KEY = YKEY:Y.JULDATES<Y.PROCESS.DATE>:"00"
        GOSUB READ.SCHD.PAST
        IF Y.SCHD.PAST.REC <> "" THEN
            *
            * Record now identified
            *
            IF Y.SCHD.PAST.REC<LD28.INTEREST.REC.AMT> THEN
                GOSUB DECIDE.SCHD.INT.PROCESS
            END
            *
        END
    REPEAT

    RETURN
*
*************************************************************************
*
SCHD.INT.RECD.PROCESS:
**********************
*
    IF Y.SCHD.PAST.REC<LD28.INT.LIQ.DEFER> <> 'D' THEN
        IF Y.INT.REC.READ = "" THEN
            GOSUB READ.INT.PAYMENT
        END
        *
        Y.INT.PMNT.REC<RE.LIP.INTEREST.RECEIVE> = ""
    END

    RETURN
*
*************************************************************************
*
SCHD.INT.PMNT.PROCESS:
**********************
*
* check if liq is not deferred
*
    IF Y.SCHD.PAST.REC<LD28.INT.LIQ.DEFER> <> 'D' THEN
        IF Y.INT.REC.READ = "" THEN
            GOSUB READ.INT.PAYMENT
        END
        *
        Y.INT.PMNT.REC<RE.LIP.INTEREST.PAYABLE> = ""
    END

    RETURN
*
*************************************************************************
READ.MM.FILES:
**************
*
    Y.MM.REC.FOUND = 1
    MATREAD Y.MM.REC FROM F.MM.MONEY.MARKET,YKEY ELSE
    MAT Y.MM.REC = ""
    Y.MM.REC.FOUND = ""
    END
*
    MATREAD Y.EBC.REC FROM F.EB.CONTRACT.BALANCES,YKEY THEN
    OLD.CONSOL.KEY = Y.EBC.REC(ECB.CONSOL.KEY)
    END ELSE
    MAT Y.EBC.REC = ""
    END

    YKEY.BAL = YKEY:"00"
    READ Y.MM.BAL.REC FROM F.LMM.ACCOUNT.BALANCES,YKEY.BAL ELSE
        Y.MM.BAL.REC = ""
    END
    IF NOT(Y.MM.REC.FOUND) THEN
        * For MM contracts reversed on the same day
        GOSUB READ.MM.HIS.RECORD
    END
*
*  Identify whether the contract is fiduciary contract or not
*
    Y.FID.CONTRACT = 0
    YCHECK.CATEGORY = Y.MM.REC(MM.CATEGORY)
    IF (YCHECK.CATEGORY >= 21040 AND YCHECK.CATEGORY <= 21044) OR (YCHECK.CATEGORY >= 21085 AND YCHECK.CATEGORY <= 21089) THEN
        Y.FID.CONTRACT = 1
    END
    GOSUB CALL.CON.TYPE

*   Initialise currency market variable to be used for ccy mkt routine.

    CRF.CCY = Y.MM.REC(MM.CURRENCY)
    YCCY.MKT = Y.MM.REC(MM.CURRENCY.MARKET)
*
    RETURN
*
*************************************************************************
*
READ.MM.HIS.RECORD:
*******************
*
    Y.MM.TEMP.REC = ""
    YHIS.NO = 1
    YREC.INDIC = 1
*
* Search history records in steps of 10 history nos. to locate the range
*
    LOOP
        YHIS.SNO = YHIS.NO * 10
        YHIS.KEY = YKEY:";":YHIS.SNO
        READ Y.MM.TEMP.REC FROM F.MM.MONEY.MARKET$HIS, YHIS.KEY ELSE
            Y.MM.TEMP.REC = ""
            YREC.INDIC = ""
        END
    UNTIL YREC.INDIC = "" DO
        YHIS.NO += 1
    REPEAT
*
* Now locate and read the last history record
*
    LOOP
        YREC.INDIC = ""
        YHIS.KEY = YKEY:";":YHIS.SNO
        Y.MM.TEMP.REC = ""
        READ Y.MM.TEMP.REC FROM F.MM.MONEY.MARKET$HIS, YHIS.KEY ELSE
            YREC.INDIC = 1
        END
        YHIS.SNO -= 1
    UNTIL YREC.INDIC = "" OR YHIS.SNO = 0 DO
    REPEAT
*
    IF YREC.INDIC = "" THEN
        MATPARSE Y.MM.REC FROM Y.MM.TEMP.REC,FM
        Y.MM.REC.FOUND = 1
    END ELSE
        READ Y.MM.TEMP.REC FROM F.MM.MONEY.MARKET$NAU, YKEY THEN
            Y.MM.REC.FOUND = ""
            RETURN
        END ELSE
            E ="MM.RTN.CONTR.MISS.MM.MONEY.MARKET.FILE.1":FM:YKEY
            GOSUB FATAL.ERROR
        END
    END
*
    IF Y.MM.REC(MM.RECORD.STATUS) = 'REVE' THEN   ;* GB0001622 S
        REVERSED.CONTRACT = 1
    END   ;* GB0001622 E
*
    READ Y.MM.BAL.REC FROM F.LMM.ACCOUNT.BALANCES.HIST,YKEY.BAL ELSE
        Y.MM.BAL.REC = ""
    END
*
    RETURN
*
***********************************************************************
*
*
READ.INT.PAYMENT:
*
    READU Y.INT.PMNT.REC FROM F.RE.LMM.INT.PAYMENT,YKEY.BAL ELSE
    Y.INT.PMNT.REC = ""
    Y.INT.PMNT.REC<RE.LIP.CURRENCY> = Y.MM.BAL.REC<LD27.INT.CCY>
    END
    Y.INT.REC.READ = 1
    RETURN
*
*************************************************************************
*
READ.SCHD.PAST:
*
    READ Y.SCHD.PAST.REC FROM F.LMM.SCHEDULES.PAST,Y.SCHD.KEY ELSE
        Y.SCHD.PAST.REC = ""
    END
    RETURN
*
************************************************************************
*
WRITE.INT.PAYMENT:
*
    WRITE Y.INT.PMNT.REC TO F.RE.LMM.INT.PAYMENT,YKEY.BAL
    RETURN
*
*************************************************************************
*
DELETE.INT.PAYMENT:
*
    DELETE F.RE.LMM.INT.PAYMENT,YKEY.BAL
    RETURN

*************************************************************************
PROCESS.STATIC.CHANGES:
***********************

* Check for ey change.Update Old key field in STATIC.CHANGE.TODAY
* as an indicator to key change in generic static change.

    CRF.TXN = CRF.STATIC.CODE
    CRF.KEY = OLD.CONSOL.KEY  ;* Populate only the key as a trigger to key change.
    CRF.MAT.DATE = ''

    GOSUB POPULATE.STATIC.CHANGE.TODAY
    RETURN
*
**************************************************************
PROCESS.SCHEDULE.CHANGES:
************************
*  Pass an indicator in OLD.MAT date to trigger schedule changes
*  in generic static changes.

    CRF.KEY = ''  ;  CRF.TXN = 'SCH'
    CRF.MAT.DATE = TODAY      ;* Trigger for schedule change.

    GOSUB POPULATE.STATIC.CHANGE.TODAY

    RETURN
*
*************************************************************************
POPULATE.STATIC.CHANGE.TODAY:
*===========================

*--- Populate static details only in first Multi value.
    CNT += 1
    IF NOT(R.STATIC) THEN
        R.STATIC<RE.SCT.TXN.REF> = YKEY
        R.STATIC<RE.SCT.PRODUCT> = CRF.PROD
        R.STATIC<RE.SCT.CUSTOMER> = Y.MM.REC(MM.CUSTOMER.ID)
        R.STATIC<RE.SCT.CURRENCY> = CRF.CCY
        R.STATIC<RE.SCT.CURRENCY.MARKET> = YCCY.MKT
        R.STATIC<RE.SCT.OLD.PRODCAT> = Y.MM.REC(MM.CATEGORY)
        IF Y.MM.REC(MM.INT.RATE.TYPE) EQ '3' THEN
            * Floating type Contracts.
            GOSUB GET.INT.FOR.FLOAT
        END ELSE
            * Fixed type Contracts.
            R.STATIC<RE.SCT.INTEREST.RATE> = Y.MM.REC(MM.INTEREST.RATE)
        END
        R.STATIC<RE.SCT.INTEREST.KEY> = Y.MM.REC(MM.INTEREST.KEY)
        R.STATIC<RE.SCT.INTEREST.BASIS> = Y.MM.REC(MM.INTEREST.BASIS)
        R.STATIC<RE.SCT.CONTRACT.VALUE.DATE> = Y.MM.REC(MM.VALUE.DATE)
    END
    IF NOT(CRF.TXN) THEN
        CRF.TXN = 'CUS'
    END

    R.STATIC<RE.SCT.SYSTEM.ID,CNT> = CRF.PROD:'*':CRF.TXN
    R.STATIC<RE.SCT.OLD.CONSOL.KEY,CNT> = CRF.KEY ;* Trigger to key change
    R.STATIC<RE.SCT.OLD.DATE,CNT> = CRF.MAT.DATE  ;* Trigger to SCH change.
    R.STATIC<RE.SCT.CRF.TXN.CODE,CNT> = CRF.TXN

    RETURN
*
**************************************************************************
CALL.UPDATE.STATIC.CHANGE.TODAY:
********************************
* Update the work file STATIC.CHANGE.TODAY by calling the UPDATE.STATIC.CHANGE.TODAY

    NEW.CONSOL.KEY = ''

    CALL UPDATE.STATIC.CHANGE.TODAY(YKEY, OLD.CONSOL.KEY, NEW.CONSOL.KEY, R.STATIC)       ;* Log the change

    RETURN
*
*************************************************************************
UPDATE.LINK.FILE:
*===============
* Update link file only if contract is reversed or liquidated to remove the deal from the link
*
    IF (Y.MM.REC(MM.STATUS) = "LIQ" OR REVERSED.CONTRACT) AND OLD.CONSOL.KEY THEN         ;* Matured deal should be removed
        R.STATIC=''
        R.STATIC<RE.SCT.SYSTEM.ID> = CRF.PROD:'*':'STA'     ;*SYSTEM.ID
        R.STATIC<RE.SCT.TXN.REF> = YKEY           ;*trasaction reference
        R.STATIC<RE.SCT.PRODUCT> = CRF.PROD       ;*Product
        R.STATIC<RE.SCT.CRF.TXN.CODE> = 'STA'     ;*TXN.CODE for removing the key from link file
        GOSUB CALL.UPDATE.STATIC.CHANGE.TODAY     ;*Updates the STATIC.CHANGE.TODAY to remove the deal from the link
    END

*
    RETURN
*
*--------------------------------------------------------------------------
DETERMINE.PROCESS.TYPE:
*======================
** If there is a static change for the contract type is A
** if there is a customer static change type is C
** Otherwise it must be Schedule
*
    YHIST.PROCESS = ''  ;  CRF.STATIC.CODE = ''
    YHIST.KEY = YKEY:R.DATES(EB.DAT.TODAY)
    READ YR.HIST.REC FROM F.LMM.HISTORY.LIST, YHIST.KEY THEN
        YHIST.PROCESS = 1
        CRF.STATIC.CODE = YSPL.ENT.TXN.REF.APP
    END ELSE
        READ YR.CUST FROM F.CUSTOMER.ACT, Y.MM.REC(MM.CUSTOMER.ID) THEN
            YHIST.PROCESS = 1
            CRF.STATIC.CODE = YSPL.ENT.TXN.REF.CUS
        END
    END
*
    RETURN
*
*--------------------------------------------------------------------------
DELETE.LMM.HISTORY.TODAY:
*======================
** To delete the Contract ID from LMM.HISTORY.TODAY
    DELETE F.LMM.HISTORY.TODAY, YKEY
    RETURN
*
*************************************************************************
CALL.CON.TYPE:
*************
    LOAN.OR.DEPOSIT = ""
    LD.CON.TYPE = ""
    CALL MM.CONTYPE ( YCHECK.CATEGORY ,
    LOAN.OR.DEPOSIT ,
    LD.CON.TYPE ,
    "" , "" )
*
    RETURN
*
*************************************************************************
FATAL.ERROR:
*
    TEXT = E
    CALL FATAL.ERROR("RE.MM.BAL.MOVE")
*
    RETURN
*
*************************************************************************
*
DECIDE.SCHD.INT.PROCESS:

    IF Y.SCHD.PAST.REC<LD28.INTEREST.REC.AMT> < 0 THEN
        GOSUB SCHD.INT.RECD.PROCESS
    END ELSE
        IF Y.SCHD.PAST.REC<LD28.INTEREST.REC.AMT> > 0 THEN
            GOSUB SCHD.INT.PMNT.PROCESS
        END
    END
    RETURN


CHECK.STATIC.UPDATE:
*********************
* check whether any static changes are done for the contract

    GOSUB CHECK.HISTORY.TODAY
    GOSUB CHECK.LMM.CUSTOMER

    RETURN

CHECK.HISTORY.TODAY:
**********************
* Check for contract level static change

    CALL F.READ(YFN.LMM.HISTORY.TODAY,YKEY,HISTORY.REC,F.LMM.HISTORY.TODAY,HIST.ERR)
    IF HIST.ERR EQ "" THEN
        PROCEED.STATIC.UPDATE = "1"
    END

    RETURN


CHECK.LMM.CUSTOMER:
**********************
* Check for customer level static change
    CUSTOMER.ACT.REC = ''
    CUST.ERR = ''
    CALL F.READ(FN.CUSTOMER.ACT, Y.MM.REC(MM.CUSTOMER.ID), CUSTOMER.ACT.REC, F.CUSTOMER.ACT, CUST.ERR)
    IF CUST.ERR EQ "" THEN
        PROCEED.STATIC.UPDATE = "1"
    END

    RETURN

GET.INT.FOR.FLOAT:
******************

    Y.MM.INT.KEY = Y.MM.REC(MM.INTEREST.KEY)
    Y.MM.CCY.TO.USE = Y.MM.REC(MM.CURRENCY)
    IF Y.MM.REC(MM.INT.CCY) NE '' AND Y.MM.REC(MM.INT.CCY) NE Y.MM.REC(MM.CURRENCY) THEN
        Y.MM.CCY.TO.USE = Y.MM.REC(MM.INT.CCY)
    END
    Y.MM.VAL.DATE = Y.MM.BAL.REC<LD27.START.PERIOD.INT>
    Y.MM.INT.REC = ''
    Y.MM.RETURN.CODE = ''
*
    CALL MM.GET.INTEREST(Y.MM.INT.KEY,Y.MM.CCY.TO.USE,Y.MM.VAL.DATE,Y.MM.INT.REC,Y.MM.RETURN.CODE)
    IF Y.MM.INT.REC<EB.BIN.INTEREST.RATE> THEN
        Y.MM.INT.RATE = Y.MM.INT.REC<EB.BIN.INTEREST.RATE>
    END ELSE
        Y.MM.INT.RATE = Y.MM.INT.REC<EB.BIN.NEG.INT.RATE>
    END
*
    READ R.BRT FROM F.BASIC.RATE.TEXT, Y.MM.INT.KEY ELSE
        R.BRT = ""
    END
    IF R.BRT AND R.BRT<EB.BRT.MARGIN.ROUTINE> NE "" THEN
        MARGIN.RATE = ''
        LEN.MGN.RTN = LEN(R.BRT<EB.BRT.MARGIN.ROUTINE>)
        MARGIN.ROUTINE = R.BRT<EB.BRT.MARGIN.ROUTINE>[2,LEN.MGN.RTN]
        CALL @MARGIN.ROUTINE(R.BRT,MARGIN.RATE)
        Y.MM.INT.RATE += MARGIN.RATE
    END
*
    R.STATIC<RE.SCT.INTEREST.RATE> = Y.MM.INT.RATE + Y.MM.REC(MM.INTEREST.SPREAD.1)

    RETURN
**************************************************************************
    END

