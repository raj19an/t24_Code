*-----------------------------------------------------------------------------
* <Rating>-299</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.EOD.PROCESS.SCH(U.AC.ID)
************************************************************************
* This routine handles the following schedule processing in AZ,
* P, B, C, I, N, A (P, I/N).
* The credit card schedules i.e., CC and CI are not handled here.
*
* The idea of this job is that for a given date we first select all
* the az accounts that have a sch.
* Then they are processed in the following order,
* C
* I
* N
* P
* B
* 'A' (P & I/N) sch are also processed in the above said order only.
* If it is a grace end date then we first process the schedule with
* the grace and then the actual schedule.
* Currently we handle grace period for the following sch,
* C
* N
* P
*
* Note:
* There might be performance issues when we do the cap instead of
* IC. But functionaly there are issues because of which we might
* want to do the cap,
*
* Loan contracts need to be settled in the following order,
* C
* I
* N
* P
*
* But prior to this change the 'P' sch processing runs before
* IC and 'N' sch. Incase the repay account has been funded only
* for 'N' then we need to create PD/OD/FT for 'P' sch, but
* instead we would land up creating PD/OD/FT for the 'N' amount
* and partially the 'P' amount as 'P' sch processing would have
* swipped the funds from the repay account. We cannot run the 'P'
* sch after IC as we need to accrue or cap for the balance less
* the 'P' amount. Hence 'P' has to run before IC.
*
* We also need to collect the amount of interest that was capped
* by int.charge.enter in 'N' sch, rather than the amount
* calculated in the schedules. This was quite diffucult prior to
* this change.
*
* We also have a problem during split month ends. Currently
* during split month ends those accounts that have a cap date
* on the start of the month are actually capped by IC only
* during the first COB in the new month. Because of this we
* have problems in 'N' sch that fall in the start of the month.
* These 'N' sch also have to be run during the first COB only.
* We are handicapped here.

* SCHEDULES PROCESS
*
***********************************************************************
* DEPOSIT  *            LOANS                      DEPOSIT
***********************************************************************
*          * LAST DAY INCL(N)  * LAST DAY INCL(Y)
*          ************************************************************
*          * ANNUITY   OTHER   * ANNUITY   OTHER
***********************************************************************
*  C              I      I       Not         C (All charge except Charge calc base 'INTEREST')
*  P(B/P)         C      C       Appli-      P
*  I              N      N       caple       I
*  N              P      P                   C (Charge Calc Base 'INTEREST' only )
*                                            N
*
************************************************************************
* MODIFICATIONS:
* --------------
* 08/07/04  - EN_10002223 / EN_10002232 & EN_10002295
*             New routine.
*
* 19/08/04  - BG_10007101
*             Bug fixing of nullifing the ETEXT, TEXT variable
*             Remove unwanted PRINT statement
*
* 18/11/04 - CI_10024800
*            To avoid COB crash in EOD.ACCOUNTING 'V' is assigned to 20.
*
* 05/11/04 - BG_100007724
*            ADI updation handling in this routine Because AZ.ALL.IN.ONE.EOD job has been obsoleted.
*
* 16/12/04 - BG_100007787
*            Assign the Repayment Type value from AZ.ACCOUNT
*
* 27/01/05 - CI_10026726
*            For a user defined annuity amount P sch is not getting executed if the
*            user defined amount is equal to the interest amount. In this case TYPE.P
*            will be zero.
*
* 11/02/05 - CI_10027149
*            I sch is set, when LAST.DAY.INCL is yes and the PROCESS.DATE is the maturity.date
*
* 01/06/05 - EN_10002529
*            Enable T24 Non Stop functionality.
*            Should not process the NS contract during COB.
*
* 31/08/05 - EN_10002652
*            Enable the settlement priority during cob when set the COB.ASP field in ASP
*            Add three arguments in AZ.SETTLEMENT.ENGINE routine
*  1. AZ.ACCOUNT.ARRAY holding today proessing AZ.ACCOUNT number
*  2. AZ.AMOUNT.ARRAY holding today processing amount component for particular AZ.ACCOUNT
*  3. AZ.ACCOUNT.LAST.DAY.INCL array holding, last day incl details and Interest component detaile
*   (IN -> I & N sch, I -> I sch only, N -> N sch // only on same date )
*            All the schedule process handled in AZ settlement engine
*
* 08/09/05 - BG_100009353
*            Initialsie the PD related common variables
*
* 10/10/05 - CI_10035469
*            R.NEW and R.OLD is initialised here as this is causing memory leakage problems.
*            JSIB performance issue.
*
* 17/11/05 - CI_10036527
*            Performance changes.
*
* 29/12/05 - EN_10002745
*            Introduce GR.IN and GR.PR components in az settlement priority for grace amount settlement
*            Here AZ form the AZ.AMOUNT.ARRAY argument for grace amounts also and this will be handled
*            in AZ.SETTLE.BALANCES routine.
*
* 14/10/06 - CI_10044867
*            When zero interest rate is defined then I and N schedules are not getting cycled in the
*            contract.
*
* 11/11/06 - CI_10045444
*            When interest rate is defined as zero in BI table then Interest amount is not getting
*            updated properly in schedules record.
*
* 28/12/06 - CI_10046382
*            Variable undefined error
*
* 09/01/07 - CI_10046556
*            Wrongly remove the I & N schedule from multi deposit main contract during cob while
*            cycling the schedule frequency
*
* 24/04/07 - EN_10003299
*            AZ.ACCOUNT$HIS will be updated here for I&N schedules with interest rate is zero.
*
* 17/10/07 - CI_10052159
*            ADI record is not updated on maturity date for ACCT.SYNC 'YES' & updated for ACCT.SYNC ''
*            only if penalty rate is present.
*
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 02/11/07 - CI_10052327
*            Contracts which are closed online are not to be processed
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 07/06/10 - Ref: 51045
*            Performance improvement of AZ.EOD.PROCESS.SCH
*
* 28/10/10 - Defect - 102007 / Task - 102915
*            Revisiting CI_10068470. Automatic rollover of Fixed deposits does
*            not define schedules based on ROLL.INT.CAP.FQU or CR.INT.FQU.
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
*
    $INSERT I_AZ.EOD.PROCESS.SCH.COMMON
    $INSERT I_AZ.COMMON
    $INSERT I_BATCH.FILES
*
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.ACCOUNT       ;* EN_10002652 - S
    $INSERT I_F.STMT.ENTRY    ;* EN_10002652 - E
    $INSERT I_AZ.PD.COMMON    ;* BG_100009353 - S/E
    $INSERT I_F.DATES
    $INSERT I_AccountService_WorkingBalance
*
    NS.RESULT = ''  ;* EN_10002529 - S
    CALL AZ.NS.CHECK(U.AC.ID,'NS.CONTRACT',NS.RESULT)       ;* Should not process the NS contract during COB.
    IF NS.RESULT EQ 'YES' THEN
        RETURN      ;* EN_10002529 - E
    END

    GOSUB INITLIASE

    IF R.AZ.ACCOUNT<AZ.PRE.CLOSURE.IND> EQ 'Y' OR (CONTROL.LIST<1,1>[1,1] EQ 'D' AND U.LOAN.DEPOSIT EQ 'LOAN') THEN         ;*If the contract is closed online, no need to process
        RETURN
    END

    IF U.PROCESS.ASP.IN.COB THEN        ;* EN_10002652 - S
        GOSUB PROCESS.REPAY.ACCOUNT     ;* Settlement priority during cob
    END ELSE
        GOSUB GET.SCH.TO.PROCESS
        IF NOT(U.DATE.MV) AND NOT(U.GR.P.SCH) AND NOT(U.GR.N.SCH) AND NOT(U.GR.C.SCH) THEN
            RETURN  ;* If process date not found then skip the contract
        END
        GOSUB PROCESS.SCHEDULES         ;* Not enable settlement priority during cob
    END   ;* EN_10002652 - E
    IF NOT(U.I.SCH) OR NOT(U.N.SCH) THEN          ;* CI_10044867 - S
        GOSUB CHECK.FOR.INTEREST.SCH
    END   ;* CI_10044867 - E
*
    RETURN

INITLIASE:
**********
* CI_10024800 - S
* To avoid crash in EOD.ACCOUNTING where R.NEW(V-10) will be used to assign the stmt entry.
* Since V will be 0 EOD.ACCOUNTING crashes.
    EXIST.FLAG = '' ;* EN_10002652 - S/E
    V = 20          ;* CI_10024800 - E
    U.PROCESS.DATE = CONTROL.LIST<1,1>[8]         ;* EN_10002652 - S // Could be prefixed with 'L' / 'D' if ASP in COB, so take only the date part...
    IF CONTROL.LIST<1,1>[1,1] EQ 'L' THEN         ;* We need to process only the 'L'oan contracts through ASP, 'D'eposit contracts can be processed in the normal way as before...
        U.PROCESS.ASP.IN.COB = 1
    END ELSE
        U.PROCESS.ASP.IN.COB = 0
    END   ;* EN_10002652 - E
*
    U.APP.ID = ''
    U.APP.REC = ''
    R.AZ.SCHEDULES = ''
    U.ERR = ''
    U.DATE.MV = ''
    U.C.SCH = ''
    U.I.SCH = ''
    U.N.SCH = ''
    U.P.SCH = ''
    U.B.SCH = ''
    U.R.SCH = ''    ;* BG_100007724 - S/E
    U.CG.SCH = ''
    U.NG.SCH = ''
    U.PG.SCH = ''
    U.GR.N.SCH = '' ;* EN_10002745 - S
    U.GR.P.SCH = '' ;* EN_10002745 - E
    U.VALUE.DATE = ''         ;* CI_10026726 - S/E
    U.C.GRACE.DATE = 'C-':U.PROCESS.DATE
    U.N.GRACE.DATE = 'N-':U.PROCESS.DATE
    U.P.GRACE.DATE = 'P-':U.PROCESS.DATE
    IF U.PROCESS.ASP.IN.COB EQ 1 THEN
        RETURN      ;* EN_10002652 - S
    END
*
    AZ.ID = U.AC.ID ;* Because using the common variable while read the AZ account and AZ schedules file
*    CALL F.READ(FN.AZ.SCHEDULES, U.AC.ID, R.AZ.SCHEDULES, FV.AZ.SCHEDULES, U.ERR)
    GOSUB GET.AZ.SCHEDULES    ;* Read AZ schedules code moved to GET.AZ.SCHEDULES file
*
    GOSUB GET.AZ.ACCOUNT      ;* EN_10002652 - E // Read AZ schedules code moved to GET.AZ.SCHEDULES file
*
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER, 'N', '', U.APP.REC, U.APP.ID, FV.AZ.PRODUCT.PARAMETER, U.ERR)
    U.LOAN.DEPOSIT = U.APP.REC<AZ.APP.LOAN.DEPOSIT>
    U.ACCT.SYNC = U.APP.REC<AZ.APP.ACCT.SYNC>     ;* CI_10052159 S/E
*
* U.C.PROCESS have a three option
* 1. ALL - Process all charges (This value set after the I schedule)
* 2. YES - Process All charges except Charge calc base is 'INTEREST' (Initialise)
* 3. NO  - This value set from AZ.PROCESS.C.SCH for schedule not processed.
*
    U.C.PROCESS = 'YES'       ;* Procss Except the Calc Base is 'INTEREST'
*
    U.UPD.ADI= ''   ;* BG_100007724 - S/E
    U.ADI.FLAG = '' ;* CI_10052159 S/E
*
    MAT R.NEW = ''  ;* CI_10035469 - S If we don't init then the override field grows causing memory crash...
    MAT R.OLD = ''  ;* CI_10035469 - E
    R.INT.WORK = ''

    RETURN

PROCESS.SCHEDULES:
******************
*
*

*
*    IF U.B.SCH AND U.LOAN.DEPOSIT EQ 'LOAN' THEN ;* EN_10002295 - S - This job run in out side of this routine
*        CALL AZ.PROCESS.B.SCH(U.AC.ID)  ;* This handles a loan 'B' (drawdown)...
*    END ;* EN_10002295 - E
*
    GOSUB INIT.COMMON         ;* BG_100007724 - S
    IF U.UPD.ADI AND U.LOAN.DEPOSIT EQ 'LOAN' THEN
        GOSUB PROCESS.UDATE.ADI
    END
* BG_100007724 - E
    GOSUB INIT.COMMON
* Process all the Charges Except Charge base type is INTEREST and Last day Inclusive is YES
    IF U.C.SCH AND ( U.LOAN.DEPOSIT EQ 'DEPOSIT' OR U.LAST.DAY.INCL[1,1] EQ 'Y' ) THEN    ;* EN_10002295 - S
        U.CHG.ID = ''
        U.CHG.ID<1> = U.AC.ID
        U.CHG.ID<2> = U.C.PROCESS
        CALL AZ.PROCESS.C.SCH(U.CHG.ID)
        U.C.PROCESS = U.CHG.ID<2>       ;* EN_10002295 - E
    END
*
    GOSUB INIT.COMMON
    IF U.LOAN.DEPOSIT EQ 'DEPOSIT' AND (U.B.SCH OR U.P.SCH) THEN
        CALL AZ.PROCESS.P.SCH(U.AC.ID)  ;* This handles both 'B' and 'P' sch of deposits...
    END
*
* Call P sch processing here to raise one leg dummy entry to fool ICE as if P amount has been paid...
*
    GOSUB INIT.COMMON
    IF U.LAST.DAY.INCL[1,1] EQ 'Y' AND U.LOAN.DEPOSIT EQ 'LOAN' AND U.P.SCH THEN
        U.SAVE.AC.ID = U.AC.ID
        CALL AZ.PROCESS.P.SCH(U.SAVE.AC.ID)
    END
*
    GOSUB INIT.COMMON
    IF U.I.SCH THEN
        CALL AZ.PROCESS.I.SCH(U.AC.ID)
    END
*
* Here Process the charges only Charge base type is INTEREST and Last day Inclusive is YES
*    IF U.C.SCH AND U.LAST.DAY.INCL AND U.C.PROCESS EQ 'NO' THEN       ;* EN_10002295 - S
    GOSUB INIT.COMMON
    IF U.C.SCH AND ((U.LOAN.DEPOSIT EQ 'LOAN' AND U.LAST.DAY.INCL[1,1] NE 'Y') OR U.C.PROCESS EQ 'NO') THEN   ;* EN_10002295 - S
        U.CHG.ID = ''
        U.CHG.ID<1> = U.AC.ID ;* EN_10002295 - S
        U.CHG.ID<2> = 'ALL'   ;* Process Remaining Schedules
        CALL AZ.PROCESS.C.SCH(U.CHG.ID)
    END   ;* EN_10002295 - E
*
    GOSUB INIT.COMMON
    IF U.N.SCH AND ((U.LAST.DAY.INCL[1,1] NE 'Y' AND U.REPAY.TYPE NE 'ANNUITY') OR U.LAST.DAY.INCL[1,1] EQ 'Y') THEN
        CALL AZ.PROCESS.N.SCH(U.AC.ID)
    END
*
    GOSUB INIT.COMMON
    IF U.LAST.DAY.INCL[1,1] NE 'Y' AND U.LOAN.DEPOSIT EQ 'LOAN' AND (U.P.SCH OR (U.REPAY.TYPE EQ 'ANNUITY' AND U.N.SCH )) THEN    ;* CI_10026726 - S/E => Handling the User defined annuity also ( Schedule amount is Less than or Equal to Interest amount)
        CALL AZ.PROCESS.P.SCH(U.AC.ID)  ;* This handles 'B' and 'P' of deposits and 'P' and 'A' sch in loans...
    END
*
    RETURN

GET.SCH.TO.PROCESS:
*******************
    LOCATE U.PROCESS.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE, 1> SETTING U.DATE.MV THEN
        U.C.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.C, U.DATE.MV>
        U.I.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.I, U.DATE.MV>
        U.N.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.N, U.DATE.MV>
        U.P.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.P, U.DATE.MV>
        U.B.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.B, U.DATE.MV>
        U.R.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.R, U.DATE.MV>  ;* BG_100007724 - S
        U.ADI.FLAG = (U.ACCT.SYNC EQ 'YES' AND U.PROCESS.DATE NE U.MATURITY.DATE) OR NOT(U.ACCT.SYNC)         ;* CI_10052159 S


        IF (U.P.SCH OR U.B.SCH OR U.I.SCH OR U.N.SCH OR U.R.SCH NE '') AND U.VALUE.DATE NE TODAY AND U.ADI.FLAG THEN    ;* CI_10045444 S/E  ;* CI_10026726 - S/E On contract date do not process....
            U.UPD.ADI = 'Y'
        END         ;* BG_100007724 - E
    END   ;*ELSE        ;* If there are no schedules then check if there are any sch grace dates to process...
*
    U.FM = ''
    U.VM = ''
    U.SM  = ''
    U.GRACE.DATES = R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE>
*
    IF NOT(U.C.SCH) THEN
        FIND U.C.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
        U.C.SCH = 1
    END
    END
*
    IF NOT(U.N.SCH) THEN
        FIND U.N.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
        U.N.SCH = 1
    END
    END
*
    IF NOT(U.P.SCH) THEN
        FIND U.P.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
        U.P.SCH = 1
    END
    END

* EN_10002745 - S
    FIND U.N.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
    U.GR.N.SCH = 1
    END
*
    FIND U.P.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
    U.GR.P.SCH = 1
    END
    FIND U.C.GRACE.DATE IN U.GRACE.DATES SETTING U.FM, U.VM, U.SM THEN
    U.GR.C.SCH = 1
    END

* EN_10002745 - E

* If last.day.incl is yes, and the process.date is equal to the maturity.date, set the I sch to 1,
* as it has to cycle the date in the ACAP record to the next working day.
*
    IF NOT(U.I.SCH) AND U.PROCESS.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE> AND U.LAST.DAY.INCL = 'Y' THEN        ;*CI_10027149 S
        U.I.SCH = 1
    END   ;*CI_10027149 E
*
    RETURN
*

INIT.COMMON:
************
* Init the common vari so that eb.accounting does not return it back...
    TEXT = ''
    ETEXT = ''
    E = ''
*
    RETURN
*
*
* BG_100007724 - S

PROCESS.UDATE.ADI:
*-----------------

    P.RATE = ''
    IF U.GRACE.PERIOD THEN
        P.RATE = '0'
    END
    IF U.R.SCH NE '' THEN     ;* CI_10045444 S/E
        P.RATE<2> = 'UPD.ACCOUNT'       ;* Update AZ.ACCOUNT in  az.update.adi routine
    END
    YDATE = U.PROCESS.DATE
* EN_10002652 - s // Change the arugment variable AZ.ID instead of U.AC.ID
* (Because U.AC.ID havine REPAY.ACCOUNT id while enable ASP during COB)
    CALL AZ.UPDATE.ADI(AZ.ID,YDATE,R.AZ.SCHEDULES,P.RATE)   ;* EN_10002652 - E

    RETURN

* BG_100007724 - E
* EN_10002652 - S
GET.AZ.ACCOUNT:
*-------------

    CALL F.READ(FN.AZ.ACCOUNT, AZ.ID, R.AZ.ACCOUNT, FV.AZ.ACCOUNT, U.ERR)
    U.APP.ID = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>
    U.LAST.DAY.INCL = R.AZ.ACCOUNT<AZ.LAST.DAY.INCL>
    U.GRACE.PERIOD = R.AZ.ACCOUNT<AZ.GRACE.PERIOD>          ;* BG_100007724 - S/E
    U.VALUE.DATE = R.AZ.ACCOUNT<AZ.VALUE.DATE>    ;* CI_10026726 - S/E
    U.REPAY.TYPE = R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE>          ;* BG_100007787 - E - Repayment Type get from AZ.ACCOUNT
    U.MATURITY.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE>        ;* CI_10052159 S/E

    RETURN

GET.AZ.SCHEDULES:
*---------------

    R.AZ.SCHEDULES = ''
    CALL F.READ(FN.AZ.SCHEDULES, AZ.ID, R.AZ.SCHEDULES, FV.AZ.SCHEDULES, U.ERR) ;* EN_10002652 - S/E
    RETURN

PROCESS.REPAY.ACCOUNT:
*--------------------

    GOSUB POPULATE.COMMON.REPAY.ACCOUNT ;* Populate AZ.ACCOUNT.ARRAY, AZ.AMOUNT.ARRAY, AZ.ACCOUNT.LAST.DAY.INCL array values
    IF EXIST.FLAG THEN
        RETURN      ;* If any error
    END

* Get repay account working balances
    REP.BALANCE = ''
    R.ACCOUNT = ''
    ACC.ERR = ''
    CALL F.READ(FN.ACCOUNT,U.AC.ID,R.ACCOUNT,FV.ACCOUNT,ACC.ERR)
*
*get balance using service routine.
    accountKey = U.AC.ID
    response.Details = ''
    workingBal = ''
    CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
*
    REP.BALANCE = workingBal<Balance.workingBal>
    IF REP.BALANCE LE 0 THEN
        REP.BALANCE = 0       ;* If repay a/c having -ve values the passing the argument value is 'O'
    END

    IF AZ.ACCOUNT.ARRAY THEN  ;* today processed AZ.ACCOUNT found in AZ.ACCOUNT.ARRAY
        ENTRIES = ''
        ACCOUNT.NO = U.AC.ID  ;* Assign repay account
        GOSUB BUILD.BASE.ENTRY          ;* Build repayment statement entry for REPAY ACCOUNT using COB.REPAY.TXN.CODE
        SUB.ENTRIES = 'ASP'   ;* Calling from COB az settlement priority

        * Initialise the common variables used by PD
        MAT RPY$PD.LIST = ''  ;* BG_100009353 - S
        MAT RPY$PD.BAL = ''
        MAT RPY$PD.REC = ''
        MAT RPY$OD.LIST = ''
        MAT RPY$OD.REC = ''
        SETTLED.IDS = ''
        RPY$AZ.SETTLE.ID = ''
        RPY$AZ.SETTLE.AMT.TYP = ''
        RPY$AZ.SETTLE.AMT = ''
        AZ.OD.IDS = ''
        RPY$CHEQUE.COLL.ID = ''         ;* BG_100009353 - E


        * Calling the AZ.SETTLEMENT.ENGINE routine directly, the ASP during cob is handled in settlement engine routine
        CALL AZ.SETTLEMENT.ENGINE(ENTRIES,SUB.ENTRIES,'VAL',AZ.ACCOUNT.ARRAY,AZ.AMOUNT.ARRAY,AZ.ACCOUNT.LAST.DAY.INCL)
    END
    RETURN

POPULATE.COMMON.REPAY.ACCOUNT:
*----------------------------
* AZ.ACCOUNT.ARRAY holding today proessing AZ.ACCOUNT number
* AZ.AMOUNT.ARRAY holding today processing amount component for particular AZ.ACCOUNT
* AZ.ACCOUNT.LAST.DAY.INCL array holding, last day incl details and Interest component detaile
*  (IN -> I & N sch, I -> I sch only, N -> N sch // only on same date )
*
    REP.ACC = ''
    R.AZ.REPAY.ACCOUNT = ''
    AZ.ACCOUNT.ARRAY = ''
    AZ.AMOUNT.ARRAY = ''
    AZ.ACCOUNT.LAST.DAY.INCL = ''
    CALL F.READ(FN.AZ.REPAY.ACCOUNT,U.AC.ID,R.AZ.REPAY.ACCOUNT,FV.AZ.REPAY.ACCOUNT,REP.ACC)
    IF NOT(R.AZ.REPAY.ACCOUNT) OR REP.ACC THEN
        EXIST.FLAG = 1
        RETURN
    END

    SER.NO = ''
    LOOP
        REMOVE AZ.ID FROM R.AZ.REPAY.ACCOUNT SETTING AZ.POS
    WHILE AZ.ID:AZ.POS
        GOSUB INIT.VARIABLE
        GOSUB GET.AZ.ACCOUNT

        IF U.REPAY.TYPE EQ 'CREDIT-CARD' THEN
            CONTINUE          ;* ASP is not applicable for Credit Card
        END

        GOSUB GET.AZ.SCHEDULES

        GOSUB GET.SCH.TO.PROCESS
        IF  NOT(U.C.SCH) AND NOT(U.I.SCH) AND NOT(U.N.SCH) AND NOT(U.P.SCH) AND NOT(U.B.SCH) AND NOT(U.UPD.ADI) THEN
            CONTINUE
        END

        U.LAST.DAY.INCL.ARR<1,1> = U.LAST.DAY.INCL

        * Here update the ADI record for particular AZ ACCOUNT
        IF U.UPD.ADI THEN
            GOSUB PROCESS.UDATE.ADI
        END

        GOSUB ASSIGN.AMOUNT.ARRAY       ;* Assign amount array

        SER.NO += 1
        * Assign
        AZ.ACCOUNT.ARRAY<SER.NO> = AZ.ID
        AZ.AMOUNT.ARRAY<SER.NO> = U.AZ.AMOUNT.ARRAY
        AZ.ACCOUNT.LAST.DAY.INCL<SER.NO> = U.LAST.DAY.INCL.ARR


    REPEAT

    RETURN

INIT.VARIABLE:
*-------------
* Initialise the variable which is used in COB asp

    U.C.SCH = ''
    U.I.SCH = ''
    U.N.SCH = ''
    U.P.SCH = ''
    U.B.SCH = ''
    U.R.SCH = ''
    U.UPD.ADI = ''
    R.AZ.SCHEDULES = ''
    U.ERR = ''
    R.AZ.ACCOUNT = ''
    U.AZ.AMOUNT.ARRAY = ''
    U.LAST.DAY.INCL = ''
    U.LAST.DAY.INCL.ARR = ''

    RETURN

BUILD.BASE.ENTRY:
******************

    ENTRY = ''
    ACCT.OFFICER = R.ACCOUNT<AC.ACCOUNT.OFFICER>
    AC.CAT = R.ACCOUNT<AC.CATEGORY>
    AC.CCY = R.ACCOUNT<AC.CURRENCY>

    SIGN = 1
    TOT.REPAY.AMT = REP.BALANCE
    GOSUB GET.EXCH.AMOUNT
    DR.TXN.CODE = ''
    CR.TXN.CODE = ''
    CALL AZ.GET.TXN.CODE('REPAY.COB',DR.TXN.CODE,CR.TXN.CODE)

    ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    ENTRY<AC.STE.ACCOUNT.OFFICER> = ACCT.OFFICER
    ENTRY<AC.STE.CURRENCY.MARKET> = '1'
    ENTRY<AC.STE.PRODUCT.CATEGORY> = AC.CAT
    ENTRY<AC.STE.SYSTEM.ID> = 'AC'
    ENTRY<AC.STE.TRANSACTION.CODE> = CR.TXN.CODE
    ENTRY<AC.STE.CURRENCY> = AC.CCY
    ENTRY<AC.STE.TRANS.REFERENCE> = "AZ-" :U.AC.ID
    ENTRY<AC.STE.OUR.REFERENCE> = "AZ-" :U.AC.ID
    ENTRY<AC.STE.BOOKING.DATE> = TODAY
    ENTRY<AC.STE.VALUE.DATE> = U.PROCESS.DATE
    ENTRY<AC.STE.REVERSAL.MARKER> = ''
    ENTRY<AC.STE.ACCOUNT.NUMBER> = ACCOUNT.NO
    ENTRY<AC.STE.AMOUNT.LCY> = AMOUNT * SIGN
    IF AC.CCY NE LCCY THEN
        ENTRY<AC.STE.AMOUNT.FCY> = TOT.REPAY.AMT * SIGN
        ENTRY<AC.STE.EXCHANGE.RATE> = RATE1
    END
    ENTRIES<-1> = ENTRY

    RETURN

GET.EXCH.AMOUNT:
*****************
    AMOUNT = ''
    RATE1 = ''
    IF AC.CCY NE LCCY THEN
        YDIF.AMT = ''
        YDIF.RTE = ''
        RATE1 = ''
        MARKET = 1
        AMOUNT = ''
        CALL MIDDLE.RATE.CONV.CHECK(TOT.REPAY.AMT,AC.CCY,RATE1,MARKET,AMOUNT,YDIF.AMT,YDIF.RATE)
    END ELSE
        AMOUNT = TOT.REPAY.AMT
    END

    RETURN
* EN_10002652 - E
* CI_10044867 - S
CHECK.FOR.INTEREST.SCH:
***********************
    GOSUB GET.AZ.ACCOUNT
    LOCATE "I" IN R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> SETTING CNT THEN
        GOSUB CYCLE.SCHEDULE.DATE
    END
    LOCATE "N" IN R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> SETTING CNT THEN
        GOSUB CYCLE.SCHEDULE.DATE
    END

    RETURN

CYCLE.SCHEDULE.DATE:
********************

    Y.SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]        ;* CI_10046556 - S // Assign the Current I or N schedule date
*    Exit without cycle the schedule date when Existing Schedule date is greater than Process date
    IF Y.SCH.DATE GT U.PROCESS.DATE THEN
        RETURN
    END   ;* CI_10046556 - E

    SAVE.COMI = COMI
    COMI = U.PROCESS.DATE:'DAILY'
    CALL CFQ
    YNEXT.DATE = COMI[1,8]
    COMI = SAVE.COMI
    YCHK.WRITE = ''
* AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
    YNEXT.DATE<1> = YNEXT.DATE
    YNEXT.DATE<2> = AZ.ID
    CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,CNT,YNEXT.DATE,YCHK.WRITE)         ;* Schedule cycling routine
    SCH.FREQUENCY = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[9,5]
    SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
    IF NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE OR (SCH.DATE AND SCH.DATE GE R.AZ.ACCOUNT<AZ.MATURITY.DATE> AND U.LOAN.DEPOSIT = 'DEPOSIT') THEN ;* Schedule Completed  ;*CI_10033681 S/E
        YCHK.WRITE = 'Y'      ;* changing the schedules
        FOR YI = AZ.TYPE.OF.SCHDLE TO AZ.RES.5    ;* remove the completed schedule frequencey
            DEL R.AZ.ACCOUNT<YI,CNT>
        NEXT YI
        CNT -= 1
        *After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
        IF NOT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1>)  AND R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> EQ "FIXED" AND R.AZ.ACCOUNT<AZ.MATURITY.DATE> GT R.DATES(EB.DAT.NEXT.WORKING.DAY) THEN
            BEGIN CASE
                CASE R.AZ.ACCOUNT<AZ.MATURITY.INSTR> = 'AUTOMATIC ROLLOVER'
                    R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> = 'I'
                    R.AZ.ACCOUNT<AZ.AMT.PERCENT,1> = ''
                    R.AZ.ACCOUNT<AZ.AMOUNT,1> = ''
                    R.AZ.ACCOUNT<AZ.FREQUENCY,1> = R.AZ.ACCOUNT<AZ.MATURITY.DATE>
                    R.AZ.ACCOUNT<AZ.NUMBER,1> = ''
                    R.AZ.ACCOUNT<AZ.RATE.SCH.KEY,1> = ''
                    R.AZ.ACCOUNT<AZ.RATE.SCH.SPREAD,1> = ''
                    R.AZ.ACCOUNT<AZ.RATE.SCH.OPERND,1> = ''
                    R.AZ.ACCOUNT<AZ.RATE.SCH.PERCNT,1> = ''
                    R.AZ.ACCOUNT<AZ.SCH.FIXED.RATE,1> = ''
                CASE 1
                    R.AZ.ACCOUNT<AZ.SCHEDULES> = 'N'
                    R.AZ.ACCOUNT<AZ.CALCULATION.BASE> = 'PRINCIPAL'
            END CASE
        END
    END
    IF YCHK.WRITE THEN        ;* Schedule has been Changed
        GOSUB UPD.AZ.LIVE.HIS
    END

    RETURN          ;* CI_10044867 - E
*
ASSIGN.AMOUNT.ARRAY:
*-------------------
* Here assign the amount array

* Assign charge Schedules
    IF U.C.SCH THEN
        U.AZ.AMOUNT.ARRAY<1,-1> = 'CH'
    END

* Assign grace Interest schedules
    IF U.GR.N.SCH THEN        ;* EN_10002745 - S
        U.AZ.AMOUNT.ARRAY<1,-1> = 'GR.IN'
    END

* Assign grace Principal schedules
    IF U.GR.P.SCH THEN
        U.AZ.AMOUNT.ARRAY<1,-1> = 'GR.PR'
    END   ;* EN_10002745 - E

* Assign Interest Cap (I) and Interest Repay (N) schedules
    IF U.I.SCH OR U.N.SCH THEN
        U.AZ.AMOUNT.ARRAY<1,-1> = 'IN'
        BEGIN CASE
            CASE U.I.SCH AND U.N.SCH
                U.LAST.DAY.INCL.ARR<1,2> = 'IN'
            CASE U.I.SCH
                U.LAST.DAY.INCL.ARR<1,2> = 'I'
            CASE U.N.SCH
                U.LAST.DAY.INCL.ARR<1,2> = 'N'
        END CASE

    END

* Assign Principal schedules
    IF U.P.SCH THEN
        U.AZ.AMOUNT.ARRAY<1,-1> = 'PR'
    END

    RETURN
*
UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated only once during COB for any number of schedule cycling. When any schedule is cycled,
*the original AZ.ACCOUNT record is moved to $HIS file and AZ.INTEREST.WORK file is updated for the AZ account
*ID as COB-AZ.ID only once. Any other cycling of any schedule will not move AZ record to $HIS in the same COB.
*In AZ.PURGE.LIST.FILES job, AZ.INTEREST.WORK file for COB-AZ.ID would be cleared.

    INT.WORK.ID = 'COB-':U.AC.ID
    CALL F.READ(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK,FV.AZ.INTEREST.WORK,INT.ERR)
    IF R.INT.WORK THEN
        CALL F.WRITE(FN.AZ.ACCOUNT,U.AC.ID,R.AZ.ACCOUNT)
    END ELSE
        CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',U.AC.ID,R.AZ.ACCOUNT)
        R.INT.WORK<1> = TODAY
        CALL F.WRITE(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK)
    END

    RETURN
    END

