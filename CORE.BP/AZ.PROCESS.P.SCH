* Version n dd/mm/yy  GLOBUS Release No. G12.1.00 30/10/01
*-----------------------------------------------------------------------------
* <Rating>1665</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.P.SCH(AC.ID)

************************************************************************
* For Loans  this subroutine   raises accounting entries for the "P"
* schedules for all the all in one contracts which are due
* upto next workng day.

* For deposits if there is a B schedule - as in the case of
* SAVINGS-PLAN raise accounting entries to debit the repay account
* and credit the ALL IN ONE ACCOUNT.
************************************************************************
* MODIFICATIONS:
* --------------
* 04/10/2001  - BG_100000112
* Create FT on hold if no sufficient funds for raising accounting entries.
*
* 23/01/2002  - CI_10000718
* Process Only for Principal repayment of loans. Interest & tax
* repayments are taken care by AZ.PROCESS.INT.REPAY.
* Update AZ.SCHEDULES.LIST with the next scheduled date of P type in
* case of loans and B type in case of Deposits.
*
* 01/03/02 - BG_100000567
*            Remove Narrative
*
* 10/05/03 - EN_10001740
*            Check for INPUTTER and DATE.TIME field for
*            Multivalue or Singlevalue
*
* 29/07/03 - BG_100004892
*            Changes done for processing the ACCOUNT.IDS thru CONTROL.LIST
*
* 17/09/03 - EN_10002025
*            Changes done for AZ-PD link in EOD.
*
* 18/09/03 - EN_10001970
*            Changes done for multi fixed deposit that if type SAVINGS-PLAN
*            then the CR.TXN.CODE is build for 'B' schedules.
*
* 09/10/03 - BG_100005280
*            Bug fixes related to multi fixed deposit enhancement.
*
* 30/11/03 - EN_10002091
*            To multivalue and update the field DATE.
*
* 02/12/03 - BG_100005750
*            Changes for handeling SNP type accounting for AZ contracts.
*
* 06/12/03 - BG_100005769
*            Bug fixes related to bonus calculation on multi deposit
*
* 07/12/03 - EN_10002102
*            Changes done to include the amount in TYPE.B.SYS only for fixed
*
* 10/01/04 - BG_100005941
*            Remove the AZ.SCHEDULE.LIST updation because Cycling the
*            AZ.FREQUENCY schedule and update the AZ.ACCOUNT.
*            Cycling done A/B/P type of schedules only
*
* 28/01/04 - EN_10002149
*            To update charge details if the record is put in FT.ON.HOLD.
*
* 31/01/04 - EN_10002139
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the AZ.PRODUCT.PARAMETER file
*
* 10/03/04 - EN_10002194
*            Principal updated with the repayment amount in the case of loans
*            when the REDUCE.LIMIT is 'NO' in AZ and the 'P' schedules are
*            processed.
*
* 06/04/04 - EN_10002223
*            Penalty calculation changes for the Upper ceiling rate.
*
* 18/05/04 - BG_100006496
*            Call a new routine, It use to write a schedules record in AZ.SCHEDULES.HIST file
*
* 18/05/04 - EN_10002266
*            Changes done to support Rollover features for Loans.
*            If Maturiry Instr field is set to 'Automatic Rollover' then on
*            Maturity date principal repayment should not be processed for
*            loans accounts.
*
* 09/05/04 - BG_100006691
*            Entry is not generate for Overdue accounts
*
* 15/07/04 - EN_10002256
*            LOAN.REPAY txn code is replaced by PRINCIPAL txn code.
*
* 15/07/04 - EN_10002284 / EN_10002295 & BG_10006700 & BG_100006939
*            GRACE.PERIOD is introduced in AZ.ACCOUNT level.
*            Handling MONTH.END grace period
*            BG_10006700
*            Create a OD or PD after the grace period
*            If repayment type is annuity split the OD / PD / FT entries
*            into two part (Interest overdues / Principal overdues)
*            Process all grace schedule before the regular schedules
*            BG_100006939
*            If Annuity type contract and Int.liq.ac is found then
*            the entrie raise for Int.liq.account
*
* 31/08/04 - BG_100007155
*            Bug fixing BC schedule processing
*
* 07/09/04 - BG_100007180
*            On P schedule, if there is no funds in the repayment account, the PRINCIPAL field
*            in AZ.ACCOUNT is getting reduced by the TYPE.P amount. The same has been
*            corrected now.
*
* 01/11/04 - CI_10024192
*            Rasing grace entries(grace details updated in sch) during cob when
*            remove the grace period in middle of the contract during online
*
* 05/12/04 - BG_100007724
*            Update the Penal Rate in ACCOUNT.DEBIT.INT file after over the grace period
*            Rasing Correction "CAP and N" entries for Penal Interest
*
* 18/01/05 - CI_10026348
*            Should not update the penal rate after completed the grace period when apply penalty is No
*
* 18/01/05 - CI_10026256
*            Update the Teller Default record when Repay account is not define.
*
* 05/02/05 - CI_10027078
*            Exit from the routine without process the loan repayment when
*            Drawdown is not made. Check the New amount(it is hold the DD amount) of AZ.SCHEDULES.
*
* 11/02/05 - BG_100008058
*            Update the AZ.PRINCIPAL field when PD.LINK.TO.AZ is null and entry update without any override
*
* 18/02/05 - BG_100008118
*            Update the AZ.ACCT.BAL record during COB for PR and IN (only for annuity) amounts only
*            when sucessfully complete the EB.ACCOUNTING
*
* 19/02/05 - BG_100008098
*            If REP.STO.ACCT is defined, then dont create TELLER.DEFAULT
*
* 21/02/05 - BG_100008141
*            Bug fixing revolving limit updation in AZ.PRINCIPAL
*
* 21/02/05 - CI_10027573
*            Dont write AZ.ACCOUNT to AZ.ACCOUNT$HIS during schedule cycling.
*            Use  F.WRITE to update the AZ.ACCOUNT record with scheduled frequency date.
*
* 24/02/05 - BG_100008165
*            Revert the changes of BG_100008141
*            Stop the updation of AZ.PRINCIPAL when REDUCE.LIMIT is No
*
* 01/03/05 - BG_100008221
*            REDUCE.LIMIT value getting from AZ.ACCOUNT because some time the APP and AZ.ACCOUNT
*            values are not in sync
*
* 01/04/05 - BG_100008486
*            CATEGORY in STMT.ENTRTY of Repay/Nominated account is incorrect.
*
* 01/04/05 - BG_100008441
*            In Savings Plan type of deposit there should not be "B" schedule on the
*            maturity date.
*
* 12/04/05 - BG_100008570
*            AZ.SCHEDULES.LIST has been obseleted.
*
* 28/06/05 - CI_10030825
*            For user defined annuity contracts which has highest interest amount defined as
*            user defined annuity amount, frequency is not getting cycled. The same has been
*            fixed in this CD.
*
* 08/08/05 - CI_10033200
*            AZ Multi Deposits - Savings Plan creates sub accounts and FT on hold during
*            B sch.
* 08/08/05 - EN_10002616
*            1.For Annuity contracts, TOT.REPAY.AMT should consists of
*            Principal+ interest+ interest adjustment amount. Credit AZINTADJ
*            Suspense account for the interest adjustment part.
*            2. When TELLER /FT on hold is created, then mark INT.ADJ.AMT of
*            corresponding schedule date as '*S'. this is to indicate that this
*            schedule is processed and hence will not be picked up by subsequent
*            schedules.
*            3. Pass YAMOUNT<5> as the Interest adjustment amount to call
*             AZ.CREATE.OD.PD.FT .
*
* 31/08/05 - EN_10002652
*            Enable the settlement priority during cob.
*            If COB.ASP is set then this routine calling from AZ.SETTLE.BALANCES routine and passing the repay account balance.
*            Three multivalue is passing into AC.ID
*                 1. AZ.ID,
*                 2. If the second MV having any value then this routine calling from AZ.SETTLE.BALANCES routine during cob else
*                    this routine calling from AZ.EOD.PROCESS.SCH routine and not enable the ASP
*                 3. Passing the repay account balance (Input and Output)
*
*            Add L or D into control list variable while enable the settlement priority during cob
*            So here assign the date value only into the LIST.ID variable.
*
* 12/09/05 - EN_10002667
*            1. NUMBER can be '0' for 'A' schedule & no need to cycle
*              such frequency further
*            2. ANNUITY.ADJUST amount should be collected by calling
*               AZ.INT.ADJ.ACCOUNTING & by debiting suspense account & credit
*               to AZ. Only the rest of the actual interest should be collected
*               from the customer.
*
* 21/09/05 - CI_10034861
*            If GRACE.PERIOD is '00C' then, do not consider the GRACE days.
*
* 23/09/05 - CI_10034978
*            TELLER.DEFAULT is getting created for the entire REPAY.AMT instead of getting
*            created for PR and IN componenent seperately.
*
* 18/10/05 - CI_10035748
*            'N' schedule is not cycled in AZ for ANNUITY Contracts.
*
* 11/11/05 - CI_10036340
*             Update the LIMIT record by calling AZ.UPDATE.LIMIT, if GRACE.PERIOD is defined.
*
* 17/11/05 - CI_10036527
*            Performance changes.
*
* 17/11/05 - CI_10036529
*            Raise the correction entry if there is fund in REPAY.ACCOUNT
*            on the GRACE.END.DATE.
*
* 15/12/05 - CI_10037365
*            When AC.LOCKED.EVENTS are defined for charge repayment account, PD is created on the EOD of
*            repayment date itself even when Grace days are defined in the AZ contract. A new routine has
*            been introduced to calculated the working balance of the Repay account.
*
* 26/12/05 - CI_10037644
*            Update the limit record when the repay.account has fund during GRACE.PERIOD.
*
* 29/12/05 - EN_10002745
*            Introduce the GR.PR component in settlement priority for grace principal.
*            The fourth value of AC.ID contains the amount type while this routine calling from
*            settlement priority and validates the amount type.
*                1. If the amount type is 'GR.PR' then process the grace principal
*                2. If the amount type is 'PR' then process the actual schedule
*                3. If the amount type is null then process both grace and actual schedules
*
* 30/12/05 - CI_10037755
*            Changes are made to update the NEW.PRINCIPAL, SCH.CALC.BASE and CHANGE.DATE fields in the AZ.SCHEDULES
*            whenever there is a change in PRINCIPAL in the AZ.ACCOUNT record due to repayment,
*            drawdown, part redemption etc.,
*
* 02/01/06 - CI_10037781 / CI_10037778
*             TELLER.DEFAULT created for the interest component is to the AZ account instead of
*             Interest Liquidation Account
*
* 16/01/06 - EN_10002770
*            Closure of AZ Accounts.ACCT.SYNC of the underlying AZ contract has to be passed as the fourth argument to
*            AZ.UPDATE.TELLER.DEFAULT in the following fashion
*            Fourth parameter <1> containing identifier are LOAN/DEPOSIT
*            Fourth parameter <2> containing the value of ACCT.SYNC of the AZ.PRODUCT.PARAMETER linked to the AZ Contract .
*
* 19/01/06 - CI_10038281
*            Pass the account.id to the AZ.UPDATE.LIMIT routine and reserved arguments added.
*
* 03/02/06 - CI_10038593
*            Wrongly settle the full annuity GR.IN amount after settled the GR.IN in
*            online either partially or fully
*
* 10/04/06 - CI_10040451
*            When raising correction entries set GRACE.FLAG, if PD.LINK.TO.AZ is 'YES'
*
* 23/04/06 - EN_10002912
*            Amendment of REPAYMENT.TYPE in AZ.LOANS. Changes are made to refer REPAYMENT.TYPE
*            from AZ.ACCOUNT instead of AZ.PRODUCT.PARAMETER in AZ.LOANs to give provision for
*            changing the REPAYMENT.TYPE during the life term of a contract.
*
* 05/07/06 - CI_10042364
*            Call AC.GET.AVAILABLE.AMOUNT instead of AZ.CALC.AVAILABLE.BALANCE as it
*            also check for limit of repay account.
*
* 24/05/06 - EN_10003021
*            LOC Repayment options .Field ANNUITY.ADJUST is renamed as LOAN.INT.ADJUST as
*            the interest adjustment is enabled for credit card products also.
*
* 31/10/06 - CI_10045180
*            Ratings improvement
*
* 08/11/06 - CI_10045362
*            Passing the process date for getting the available balance as on process date
*
* 13/11/06 - CI_10045488
*             When ACCT.SYNC is '', then repayment should be triggered by FT on hold and hence
*             PD.LINK.TO.AZ should be ''. Otherwise, PD should be triggered.
*             If ACCT.SYNC is '' & REPAY.STO.ACCT is defined ,then accounting entries & FT on hold
*             is not raised here. But Standing order should raise FT on hold.
*
* 28/12/06 - CI_10046382
*            Variable undefined error
*
* 21/03/07 - CI_10047945
*            Incorrect AZ.ACCT.BAL when system tries to settle grace amount and
*            then the current dates interest amount.
*
* 25/03/07 - CI_10048080
*            Sub account not created for multi savings plan on contract start date.
*
* 28/04/07 - CI_10048734
*            BC schedules are not getting cycled in this routine. It will cycled wrongly in
*            AZ.CYCLE.DATES job. So charges are not getting processed during SOD.
*
* 20/04/07 - EN_10003299
*            Currently Dummy entries are not supported. So the related code pieces are removed.
*
* 14/05/07 - I_AZ.PROCESS.P.SCH.COMMON has been replaced by I_AZ.EOD.PROCESS.SCH.COMMON which holds
*            AZ.INTEREST.WORK related file varialbes to perform P sch cycling
*
* 27/06/07 - EN_10003402
*            B schedule between value date and AZ create date is executed online. For a backdated
*            SAR Ref:SAR-2006-10-19-0004
*
* 16/07/07 - CI_10050340
*            Incorrect variable name
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 20/04/10 - 39947
*           Entries are raised correctly for INT.ADJ.AMT, when TYPE.N.AMT is greater than
*           TYPE.I.AMT
*
* 16/06/10 - Task - 61994
*            Ref : Defect 52831
*            Entries are raised correctly for INT.ADJ.AMT, when TYPE.N.AMT is greater than
*            TYPE.I.AMT
*
* 28/10/10 - Defect 102007 / Task - 102915
*            Changes done in CD - CI_10068470 is not required since P schedules will
*            be processed for Fixed deposits only on the maturity date.
*
* 05/08/11 - Task: 256139
*            Defect: 218781 & Ref: PACS00055989
*            The STMT.NO is not getting updated for AZ, during "C" schedule process.
*
* 21/12/11 - Task : 327692
*            Ref : Defect 323329
*            Variable "EUPDATE.INT.FLAG" has been initialised
*  
************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_AZ.EOD.PROCESS.SCH.COMMON
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_AZ.COMMON
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.DATES
    $INSERT I_F.COMPANY
    $INSERT I_F.FUNDS.TRANSFER
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.SPF ;*EN_10001740 S/E
    $INSERT I_AZ.ACCOUNT.COMMON         ;*EN_10001740 -S/E
    $INSERT I_BATCH.FILES     ;* BG_100004892 S/E
    $INSERT I_F.AZ.SCHEDULES.HIST       ;* BG_100005280 - S/E
    $INSERT I_F.LOCKING
    $INSERT I_F.AZ.ACCT.BAL   ;* EN_10002616 S/E
*
    LIST.ID = CONTROL.LIST<1,1>[8]      ;* EN_10002652 - S/E ;* Assing date value only     ; * BG_100005941 - S/E ;* CI_10045362 - S/E

    GOSUB INITIALISE
    GOSUB AZ.ACCOUNT.DETAILS
    GOSUB APP.DETAILS

*Principal schedule on Maturity date should not be processed, when
*Maturity Instruction is set to 'Automatic Rollover' in AZ account.
    IF (RLOVER AND LIST.ID EQ MATURITY.DATE) OR EXIT.STAGE  THEN      ;** EN_10002266 - S **
        GOSUB EXIT.PROCESS    ;* EN_10002652 - E
        RETURN
    END   ;** EN_10002266 - E **

    IF NOT(TELLER.FLAG) AND (L.D.CHK EQ 'LOAN' ) AND (NOT(AZ.SETTLEMENT) OR ( AZ.SETTLEMENT AND REPAY.TYPE EQ 'GR.PR' ))  THEN    ;* EN_10002745 - S/E
        G.FLAG = 1
        LOOP
        WHILE G.FLAG
            GOSUB GRACE.PROCESS.PARA
            GOSUB PROCESS.GRACE.ENTRIES

        REPEAT
    END   ;* CI_10026256 - S/E
* Here process the actual schedule days
    IF NOT(AZ.SETTLEMENT) OR ( AZ.SETTLEMENT AND REPAY.TYPE EQ 'PR' ) THEN      ;* EN_10002745 - S/E
        GOSUB PROCESS.PARA
        IF ENTRIES THEN
            GOSUB RAISE.ACCOUNTING
            GOSUB UPDATE.STMT.NO
        END
    END   ;* EN_10002745 - S/E

* BG_100005769 - S
* THE CODING PART FOR SCHEDULES LIST UPDATION IS MOVED TO THE PARA
* UPDATE.AZ.SCHEDULES.LIST. UPDATION OF AZ SCHEDULES AND AZ ACCOUNT IS MOVED
* TO UPDATE.SCH.AND.AZ.ACC
    IF SCH.ENT.FLAG THEN
        GOSUB UPDATE.SCH.AND.AZ.ACC
    END
* BG_100005769 - E

* EN_10002652 - S
EXIT.PROCESS:
    ID.NEW = SAVE.ID.NEW      ;* BG_100007155 - S/E - Restore the ID.NEW value
    IF AZ.SETTLEMENT THEN
        AC.ID = U.SAVE.AC.ID
        IF REPAY.AMOUNT LT 0 THEN
            REPAY.AMOUNT = 0  ;* Return the remaining repay account balance
        END
        AC.ID<3> = REPAY.AMOUNT
    END   ;* EN_10002652 - E

    RETURN

**********************
UPDATE.SCH.AND.AZ.ACC:
**********************
* EN_10001970 - S
    CNT.TYP.SCH = DCOUNT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>,VM)
    B.AMT.MV = ''
    NEXT.DATE = ''
    SAVED.COMI = COMI
    AZ.HIS.REC = R.AZ.SCHEDULES         ;* BG_100005280 - S/E

* Generate Next Calendar Date, Cycling up to Next Calendar date
    COMI = LIST.ID : 'DAILY'  ;* BG_100005941 - S
    CALL CFQ
    YNEXT.DATE = COMI[1,8]    ;* BG_100005941 - E

* This part of Code in re-written completely in BG_10005941
    FOR CNT = 1 TO CNT.TYP.SCH
        CURR.FREQ = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>
* BG_100005941 - S
        SCH.TYPE = R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,CNT>
* CI_10035748 S
* In case of ANNUITY Contracts 'N' schedule is handled in this
* subroutine itself and hence we need to cycle 'N' frequency also

        IF INDEX('BPA',SCH.TYPE,1) OR SCH.TYPE EQ 'BC' OR (SCH.TYPE ='N' AND R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> = 'ANNUITY') ELSE
            CONTINUE
        END
* CI_10035748 E



* IF account is not main AZ then check if principle increase must be done.
        IF ACCOUNT.TYPE<1> NE 1 AND R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> EQ 'FIXED' THEN       ;** EN_10002102 - S/E
            IF R.AZ.ACCOUNT<AZ.TYPE.B.SYS,CNT> AND (CURR.FREQ[1,8] EQ LIST.ID) THEN       ;** EN_10002091 - S
                PRIN.INCREASE = R.AZ.ACCOUNT<AZ.TYPE.B.SYS,CNT>
                R.AZ.ACCOUNT<AZ.PRINCIPAL> += PRIN.INCREASE
                CALL F.WRITE(FN.AZ.ACCOUNT, AC.ID, R.AZ.ACCOUNT)
            END     ;** EN_10002091 - E
        END         ;** EN_10002102 - S/E

        GOSUB CYCLE.SCHEDULE.DATE       ;* BG_100005941 - S/E

* If account is a Main account then update Next B Schedule date in AZ.Schedules.
        NEXT.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
        IF (ACCOUNT.TYPE<1> EQ 1 AND REPAYMENT.TYPE EQ 'SAVINGS-PLAN' ) AND ( R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,CNT>[1,1] EQ 'B' AND (NEXT.DATE LT AZ$CONTRACT.MAT.DATE)) THEN         ;* BG_100007155 - S/E - Check the first letter for B or BC schedules
            B.AMT.MV = R.AZ.ACCOUNT<AZ.AMOUNT,CNT>
            SCH.DATES = RAISE(R.AZ.SCHEDULES<AZ.SLS.DATE>)  ;* BG_100005769 - E
            LOCATE NEXT.DATE IN SCH.DATES<1> BY 'AR' SETTING SCH.MV ELSE
                NULL          ;* EN_10002091 - S
            END
            R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.MV> = B.AMT.MV
            R.AZ.SCHEDULES<AZ.SLS.DATE,SCH.MV> = NEXT.DATE  ;* EN_10002091 - E
            GOSUB WRITE.SCH.HIST        ;* BG_100005280 - S/E
            R.AZ.SCHEDULES<AZ.SLS.CURR.HIST.NO> = YCURR.HIST.NO       ;* BG_100006496 - S/E
            CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)
        END
    NEXT CNT
    COMI = SAVED.COMI
    RETURN
**-------------------------------------------------------------------------------**
******************
INITIALISE:
******************
    U.SAVE.AC.ID = AC.ID
    AC.ID = U.SAVE.AC.ID<1>
    AZ.SETTLEMENT = U.SAVE.AC.ID<2>
    IF AZ.SETTLEMENT THEN     ;* Calling from ASP
        REPAY.AMOUNT = U.SAVE.AC.ID<3>
        REPAY.TYPE = U.SAVE.AC.ID<4>    ;* EN_10002745 - S/E
    END   ;* EN_10002652 - E
    SAVE.ID.NEW = ID.NEW      ;* BG_100007155 - S - Save the ID.NEW  value
    Y.ACCT.ID = ''  ;*BG_100008486 S/E
    ID.NEW = AC.ID  ;* Assign the AC.ID value into ID.NEW - This ID.NEW value used in AZ.CHARGE.ACCOUNTING routine
    BC.FLAG = ''    ;* BG_100007155 - E  - Initalise the BC flag
    YERR = ''
    ENTRY = ''
    ENTRIES = ''
    SCH.ENT.FLAG = ''         ;* BG_100006700 S
    TOT.REPAY.AMT = ''        ;* BG_100006700 E
    EXIT.STAGE = ''
    TYPE.N.AMOUNT = ''        ;* BG_100006939 S/E
    TELLER.FLAG = ''          ;* CI_10026256 - S/E
**    X = OCONV(DATE(),'D-') ;* BG_100005941 - S/E
    EQU YCUR TO 1
* EN_10002025 - Start
    TRUE = 1 ; FALSE = 0
    PD.EOD.FLAG = FALSE
    PD.ID = 'PDAZ':AC.ID
    PD.ENTRY = ''
* EN_10002025 - End
* EN_10001970 - S
    ACCOUNT.TYPE = ''
    CALL AZ.ACCOUNT.TYPE(AC.ID,'',ACCOUNT.TYPE)
* EN_10001970 - E

    FN.CHARGE.TYPE = 'F.FT.CHARGE.TYPE' ; FV.CHARGE.TYPE = ''         ;* EN_10002149 - S
    CALL OPF(FN.CHARGE.TYPE,FV.CHARGE.TYPE)       ;* EN_10002149 - E
    RLOVER = FALSE  ;** EN_10002266 - S/E **
    Y.ACCT.BAL = '' ;* BG_100008118 - S/E
    GRACE.FLAG = '' ;*CI_10036529 S/E
    Y.CHG.DATE.POS = ''       ;*CI_10037755 S/E
    R.INT.WORK = ''
    UPDATE.INT.FLAG = 0
    RETURN

********************
AZ.ACCOUNT.DETAILS:
********************
    CALL F.READ(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,AZ.ERR)
    MYPRD = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>
    IF NOT(MYPRD) THEN        ;* EN_10002139 - S
        GOSUB CALL.FATAL.ERROR
        EXIT.STAGE = 1
        RETURN
    END   ;* EN_10002139 - E
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',APP.REC,MYPRD,FV.AZ.PRODUCT.PARAMETER,APP.ERR)      ;* CI_10045488 S/E
    AC.CCY = R.AZ.ACCOUNT<AZ.CURRENCY>
*    AC.CAT = R.AZ.ACCOUNT<AZ.CATEGORY>  ;*BG_100008486 S/E
    REPAYMENT.TYPE = R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE>
    LAST.DAY.INCL = R.AZ.ACCOUNT<AZ.LAST.DAY.INCL>          ;* BG_100006939
    CONTRACT.START.DATE = R.AZ.ACCOUNT<AZ.VALUE.DATE>
    REP.ACCT = R.AZ.ACCOUNT<AZ.REPAY.ACCOUNT>
    IF NOT(REP.ACCT) AND APP.REC<AZ.APP.ACCT.SYNC>  NE '' THEN        ;*BG_100008098 S
        IF R.AZ.ACCOUNT<AZ.REPAY.STO.ACCT> THEN
            REP.ACCT = R.AZ.ACCOUNT<AZ.REPAY.STO.ACCT>
        END
    END   ;*BG_100008098  E
* EN_10002025 - Start
    PRINC.AMT = R.AZ.ACCOUNT<AZ.PRINCIPAL>
    PENAL.RATE = R.AZ.ACCOUNT<AZ.INTEREST.RATE>
* EN_10002025 - End
    GRACE.PERIOD = R.AZ.ACCOUNT<AZ.GRACE.PERIOD>  ;* EN_10002284 - S/E
    IF GRACE.PERIOD[1,2] = '00' THEN
        GRACE.PERIOD = ''     ;*CI_10034861 S/E
    END
* BG_100005941 - S
    CALL F.READ(FN.ACCOUNT,AC.ID,R.ACCOUNT,FV.ACCOUNT,AC.ERR)
    INT.LIQ.ACC = R.ACCOUNT<AC.INTEREST.LIQU.ACCT>          ;* BG_100006939 S/E
    LIQU.MODE = R.ACCOUNT<AC.LIQUIDATION.MODE>
    LIMIT.REF = R.ACCOUNT<AC.LIMIT.REF> ;*CI_10036340 S/E
    IF LIQU.MODE EQ '' THEN
        LIQU.MODE = 'AUTOMATIC'
    END
*    ACCT.OFFICER = R.ACCOUNT<AC.ACCOUNT.OFFICER>  ;*BG_100008486 S/E
* BG_100005941 - E
    IF AZ.SETTLEMENT THEN     ;* EN_10002652 - S ;* Assing the argument value (repay account working balance) into work.balance variable (Calling from ASP)
        REP.BALANCE = REPAY.AMOUNT
    END ELSE        ;* Not enable the ASP
* CI_10042364 S
        CALL  AC.GET.AVAILABLE.AMOUNT(REP.ACCT,AC.CCY,'',LIST.ID,ACCOUNT.BALANCE)         ;* CI_10045362 - S/E // Passing the process date for getting the available balance as on process date
        REP.BALANCE = ACCOUNT.BALANCE<1>
* CI_10042364 E
    END   ;* EN_10002652 - E
    MATURITY.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE>          ;** EN_10002266 - S **
    MATURITY.INSTR = R.AZ.ACCOUNT<AZ.MATURITY.INSTR>        ;** EN_10002266 - E **
    RED.LIMIT = R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>     ;* BG_100008221 - S/E
    INT.ADJ.AMT =0; INT.ADJ.MKR ='' ; INT.ADJ.ARRAY =''     ;* EN_10002616 S/E
    RETURN

**************
APP.DETAILS:
**************

    MATPARSE AZ$PARAMETER FROM APP.REC  ;*EN_10001740 - S/E
    L.D.CHK = APP.REC<AZ.APP.LOAN.DEPOSIT>
    DR.TXN.CODE = APP.REC<AZ.APP.DR.TXN.CODE>
    CR.TXN.CODE = APP.REC<AZ.APP.CR.TXN.CODE>
    PD.AZ.FLAG = APP.REC<AZ.APP.PD.LINK.TO.AZ>    ;*EN_10002223 S/E
    ACCT.SYNC = APP.REC<AZ.APP.ACCT.SYNC>         ;* BG_100008118 - S/E
* EN_10002025 - Start
* BG_100006691 - S
    IF APP.REC<AZ.APP.CREATE.PD.EOD> EQ 'YES' THEN
        PD.EOD.FLAG = TRUE
    END ELSE
        IF REPAYMENT.TYPE NE 'CREDIT-CARD' AND PD.AZ.FLAG THEN        ;*EN_10002912S/E
            PD.EOD.FLAG = TRUE
        END
    END
* BG_100006691 - E
    IF L.D.CHK = 'LOAN' THEN
        SH.TYPE = 'P'
    END ELSE
        SH.TYPE = 'B'
    END

    IF NOT(REP.ACCT) THEN
        TELLER.FLAG = 1       ;* CI_10026256 - E // This has been changed for updating TELLER.DEFAULT if it    REPAY.ACCOUNT is NULL
    END
    CALL F.READ(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,YSERR)
    IF L.D.CHK EQ 'LOAN' THEN ;* CI_10027078 - S ;* Stop the process without drawdown
        AZ.DD.AMOUNT = SUM(R.AZ.SCHEDULES<AZ.SLS.NEW.AMOUNT>)         ;*  Find sum of the Drawdown amount
        IF NOT(AZ.DD.AMOUNT) THEN       ;* If drawdown is not made exit from the routine without process the P schedule
            EXIT.STAGE = 1
            RETURN
        END
    END   ;* CI_10027078 - E
    CALL AZ.GET.REGION(AZ$REGION)       ;* This is called to get local region.
    IF MATURITY.INSTR EQ 'AUTOMATIC ROLLOVER' AND L.D.CHK = 'LOAN' THEN         ;** EN_10002266 - S **
        RLOVER = TRUE
    END   ;** EN_10002266 - E **
*EN_10002770S
    U.PARAMETER=''
    U.PARAMETER<1>=L.D.CHK
    U.PARAMETER<2>=APP.REC<AZ.APP.ACCT.SYNC>
*EN_10002770E
    RETURN

**************
PROCESS.PARA:
**************
    
    ENTRIES = ''
    LOCATE LIST.ID IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> SETTING SCH.YV ELSE
        RETURN
    END
    TYPE.P = R.AZ.SCHEDULES<AZ.SLS.TYPE.P,SCH.YV>    ;        TYPE.B = R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.YV>
    TYPE.N = R.AZ.SCHEDULES<AZ.SLS.TYPE.N,SCH.YV>     ;ANN.ADJ.AMT = ''
* EN_10002667 S
* Find the annuity adjustment amount
    IF R.AZ.SCHEDULES<AZ.SLS.ANNUITY.ADJUST,SCH.YV> AND R.AZ.ACCOUNT<AZ.LOAN.INT.ADJUST>= 'YES' THEN          ;*EN_10003021S/E
        ANN.ADJ.AMT = R.AZ.SCHEDULES<AZ.SLS.ANNUITY.ADJUST,SCH.YV>
    END
* EN_10002667 E
    IF (L.D.CHK EQ 'DEPOSIT' AND (TYPE.P OR TYPE.B)) OR (L.D.CHK EQ 'LOAN' AND (TYPE.P OR (TYPE.N AND REPAYMENT.TYPE = 'ANNUITY'))) THEN    ;* CI_10030825 - E
        SCH.ENT.FLAG = 1  ;             SCH.DTE = R.AZ.SCHEDULES<AZ.SLS.DATE,SCH.YV>

        BEGIN CASE

* CI_10048080 S
* For multi savings plan, sub account should be created during COB.
        CASE  (SCH.DTE EQ CONTRACT.START.DATE  ) AND ACCOUNT.TYPE<1>

            TOT.REPAY.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.YV>
            SCHDULE.TYPE = R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>  ;* BG_100007155 - S - Check the BC schedules fund or not. If it is found Set 1 in BC.FLAG
            IF INDEX(SCHDULE.TYPE,'BC',1) THEN
                BC.FLAG = 1
            END     ;* BG_100007155 - E
        CASE  SCH.DTE LE CONTRACT.START.DATE
            RETURN
* CI_10048080 E
        CASE SCH.DTE LE R.AZ.ACCOUNT<AZ.CREATE.DATE> AND REPAYMENT.TYPE EQ 'SAVINGS-PLAN'
* For a backdated Savings plan deposit, B schedule on AZ create date is processed on-line.
            RETURN

        CASE L.D.CHK EQ 'LOAN'

            IF REPAYMENT.TYPE = 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' THEN    ;* BG_100006700 E // If the repayment type is annuity entry raise for entire Repay amount / BG_100006939
                TYPE.N.AMOUNT = ''
* EN_10002616 S
* Get Interest adjustment amount & add it to the total
* repayment amount.
                INT.ADJ.ARRAY = ''
                CALL AZ.GET.N.AMOUNT(AC.ID,R.AZ.SCHEDULES,SCH.DTE,TYPE.N.AMOUNT,1,INT.ADJ.ARRAY,'','','')
                INT.ADJ.AMT = INT.ADJ.ARRAY<3>
* EN_10002667 S
*  Exclude annuity adjustment amount from total repayment amount
* as it has to be collected from suspense account and not from
* repay account.
                TOT.REPAY.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.P,SCH.YV> + (TYPE.N.AMOUNT - ANN.ADJ.AMT)
* Only when there is P schedule, collect interest adjustment amount
                IF INT.ADJ.AMT THEN
                    BEGIN CASE
                    CASE R.AZ.SCHEDULES<AZ.SLS.TYPE.P,SCH.YV>
                        TOT.REPAY.AMT  += INT.ADJ.AMT
                    CASE R.AZ.SCHEDULES<AZ.SLS.TYPE.N,SCH.YV> GT R.AZ.SCHEDULES<AZ.SLS.TYPE.I,SCH.YV>
                        UPDATE.INT.FLAG = 1
                        INT.ADJ.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.N,SCH.YV> - R.AZ.SCHEDULES<AZ.SLS.TYPE.I,SCH.YV>
                        TOT.REPAY.AMT += INT.ADJ.AMT
                    CASE OTHERWISE
                        INT.ADJ.ARRAY =''; INT.ADJ.AMT =''
                    END CASE
                END
* EN_10002667 E
* EN_10002616 E
            END ELSE
                TOT.REPAY.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.P,SCH.YV>
            END
* CI_10000718 - E

* BG_100006700 S Check the repay account balance
            IF NOT(TELLER.FLAG) AND ( REP.BALANCE < TOT.REPAY.AMT) AND  GRACE.PERIOD THEN ;* If the grace period is found update the GRACE.END.DATE and GRACE.OD.AMT fields
                GOSUB CYCLE.GRACE.PERIOD
                R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE,SCH.YV,-1> = 'P-':GRACE.END.DATE
                R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT,SCH.YV,-1> = TOT.REPAY.AMT
                CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)
*Since the accounting will happen only after the grace period, the LIMIT has to be updated only after the GRACE PERIOD. ;*CI_10036340 S
*So Update the LIMIT>REPAY.FREQ for the GRACE.DATE instead of the schedule date.
                CALL AZ.UPDATE.LIMIT(LIMIT.REF,'GR-PR',R.ACCOUNT,R.AZ.SCHEDULES,LIST.ID,R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>,AC.ID,RES.3,RES.2,RES.1)        ;*CI_10036340 E  ;*CI_10038281 S/E
                TOT.REPAY.AMT = ''
            END
        CASE 1
            TOT.REPAY.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.YV>
            SCHDULE.TYPE = R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>  ;* BG_100007155 - S Check the BC schedules fund or not. If it is found Set 1 in BC.FLAG
            IF INDEX(SCHDULE.TYPE,'BC',1) THEN
                BC.FLAG = 1
            END     ;* BG_100007155 - E
        END CASE

* EN_10001970 - S
        IF TOT.REPAY.AMT THEN
            IF REPAYMENT.TYPE EQ 'SAVINGS-PLAN' AND ACCOUNT.TYPE<1> THEN
                AZ$CONTRACT.MAT.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE>
            END
            IF TOT.REPAY.AMT > 0 THEN
                GOSUB BUILD.ENTRIES
            END
        END
* EN_10002667 S
        IF ANN.ADJ.AMT THEN
* Get Interest adjustment amount & add it to the total
* repayment amount.
            SANNADJ =''
            SANNADJ<1>= 'YES'
            SANNADJ<2> = SCH.DTE
            SANNADJ<3> = 1
            SANNADJ<4> = 1
            CALL AZ.INT.ADJ.ACCOUNTING(AC.ID, 'SAO',ANN.ADJ.AMT, '',SANNADJ,'','')
        END
    END
    RETURN

GRACE.PROCESS.PARA:
*------------------
* Check grace end date is found ;* -
    ENTRIES = ''
    ALL.GRACE.DATE = R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE>
    U.GRACE.DATE = 'P-':LIST.ID
    U.FM = '' ;    U.VM = '' ;    U.SM = ''
    FIND U.GRACE.DATE IN ALL.GRACE.DATE SETTING U.FM, U.VM, U.SM ELSE
        G.FLAG = ''
        RETURN
    END
    SCH.YV = U.VM   ;* Used in cyclying the grace date...
    SCH.DTE = R.AZ.SCHEDULES<AZ.SLS.DATE,SCH.YV>
    TOT.REPAY.AMT = R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
    TYPE.N.AMOUNT = ''        ;* BG_100006939 - S
    IF REPAYMENT.TYPE EQ 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' THEN ;* BG_100006939 -S/E
* EN_10002616 S
* Get the interest adjustment amount
        CALL AZ.GET.N.AMOUNT(AC.ID,R.AZ.SCHEDULES,SCH.DTE,TYPE.N.AMOUNT,1,INT.ADJ.ARRAY,'','','')
        INT.ADJ.AMT = INT.ADJ.ARRAY<3>
        GOSUB GET.GRACE.PAID.INTEREST   ;* CI_10038593 - S - Getting the Paid Interest amount
        IF TYPE.N.AMOUNT THEN
            TYPE.N.AMOUNT = TYPE.N.AMOUNT - U.GR.PAID.INTEREST        ;* CI_10038593 - E ;* Find the remaining grace interest
        END

* EN_10002616 E
    END   ;* BG_100006939 - E
    IF REP.BALANCE LT TOT.REPAY.AMT THEN          ;* Check the repay account balance
        IF GRACE.PERIOD THEN  ;* Check grace period is found or Not
            GOSUB CYCLE.GRACE.PERIOD    ;* Cycle the grace period
            IF GRACE.END.DATE LE FINAL.GRACE.DATE THEN      ;* Grace end date not reach the final date
                R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM> = 'P-':GRACE.END.DATE
            END ELSE          ;* Grace end date over & Raise the entries either OD or PD
*Update the LIMIT>REPAY.FREQ for the GRACE.PERIOD... ;*CI_10034360 S
                GRACE.DATE =  FIELD(R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>,"-",2)
                CALL AZ.UPDATE.LIMIT(LIMIT.REF,'GR-WRP',R.ACCOUNT,R.AZ.SCHEDULES,GRACE.DATE,R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>,AC.ID,RES.3,RES.2,RES.1)    ;*CI_10034360 E  ;*CI_10038281 S/E
                DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
                DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
                REP.BALANCE -= TOT.REPAY.AMT
                GOSUB BUILD.ENTRIES
* Raise the correction entries when the grace.end.date of a schedule and new schedule is on the same date...
* Let there be an annuity contract with schedules on 04-dec-2004, 07-dec-2004 etc.,
* GRACE.PERIOD = 03C, Principal - 100000 USD, the Repay amt is 10000
* On 7-dec-2004, the accounting entry for Repayment sch will be done for 04-dec-2004.
* For the schedule on 07-dec-2004, interest will be calculated on 100000, instead of
* 90000. IC will raise the correction entry for the same and the schedule will not reflect
* the corrected interest amount.
                CAP.DATE = SCH.DTE      ;*CI_10037644 S
                GRACE.FLAG = 1          ;*CI_10037644 E
                GOSUB RASING.CORRECTION.ENTRIES   ;* BG_100007724 - S/E
            END
        END ELSE    ;* CI_10024192 - S ;* Grace details updated but grace date not found (Remove grace in online)
            GRACE.DATE =  FIELD(R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>,"-",2)      ;*CI_100037644 S
            CALL AZ.UPDATE.LIMIT(LIMIT.REF,'GR-WRP',R.ACCOUNT,R.AZ.SCHEDULES,GRACE.DATE,R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>,AC.ID,RES.3,RES.2,RES.1)        ;*CI_100037644 E  ;*CI_10038281 S/E
            DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
            DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
            REP.BALANCE -= TOT.REPAY.AMT
            GOSUB BUILD.ENTRIES         ;* CI_10024192 - E
            CAP.DATE = SCH.DTE          ;*CI_10037644 S
            GRACE.FLAG = 1    ;*CI_10037644 E
            GOSUB RASING.CORRECTION.ENTRIES       ;* BG_100007724 - S/E

        END
    END ELSE        ;* Balance found in Repay account
*Update the LIMIT record if there is sufficient fund in the repay account during grace date.
*
        GRACE.DATE = FIELD(R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>,"-",2) ;*CI_10037644 S
        CALL AZ.UPDATE.LIMIT(LIMIT.REF,'GR-WRP',R.ACCOUNT,R.AZ.SCHEDULES,GRACE.DATE,R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>,AC.ID,RES.3,RES.2,RES.1)  ;*CI_10037644 E  ;*CI_10038281 S/E
        DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
        DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
        GRACE.FLAG = 1        ;*CI_10036529 S/E
        CAP.DATE = SCH.DTE    ;*CI_10037644 S/E
        REP.BALANCE -= TOT.REPAY.AMT
        GOSUB BUILD.ENTRIES
    END
    CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)


    RETURN

****************
BUILD.ENTRIES:
****************
    AMOUNT = ''
    CR.ACC = AC.ID
    DR.ACC = REP.ACCT
    TXN.DATE = LIST.ID
    GOSUB GET.EXCH.AMOUNT

    IF TELLER.FLAG THEN       ;* CI_10026256 - S // Create a Teller Default record
        GOSUB TELLER.PROCESSING
        RETURN
    END

    GOSUB FORM.DEBIT.INFO

    GOSUB FORM.CREDIT.INFO

    IF BC.FLAG THEN ;* BG_100007155 - S - BC schedule is found build the charge entries
        GOSUB CHARGE.ENTRIES.PARA
    END   ;* BG_100007155 - E
    TOT.REPAY.AMT = SAVE.TRAN.AMOUNT    ;* BG_100006939 S/E - Restore the total transaction amount
    RETURN

*****************
GET.EXCH.AMOUNT:
*****************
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

******************
BUILD.BASE.ENTRY:
******************

    ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    ENTRY<AC.STE.ACCOUNT.OFFICER> = ACCT.OFFICER
    ENTRY<AC.STE.CURRENCY.MARKET> = '1'
    ENTRY<AC.STE.PRODUCT.CATEGORY> = AC.CAT
    ENTRY<AC.STE.SYSTEM.ID> = 'AC'
    ENTRY<AC.STE.TRANSACTION.CODE> = TXN.CODE
    ENTRY<AC.STE.CURRENCY> = AC.CCY
    ENTRY<AC.STE.TRANS.REFERENCE> = "AZ-" :AC.ID
    ENTRY<AC.STE.OUR.REFERENCE> = "AZ-" :AC.ID
    ENTRY<AC.STE.BOOKING.DATE> = TODAY
*    ENTRY<AC.STE.VALUE.DATE> = LIST.ID
    ENTRY<AC.STE.VALUE.DATE> = SCH.DTE
    ENTRY<AC.STE.REVERSAL.MARKER> = ''
    ENTRY<AC.STE.ACCOUNT.NUMBER> = ACCOUNT.NO
    ENTRY<AC.STE.AMOUNT.LCY> = AMOUNT * SIGN
    IF AC.CCY NE LCCY THEN
        ENTRY<AC.STE.AMOUNT.FCY> = TOT.REPAY.AMT * SIGN
        ENTRY<AC.STE.EXCHANGE.RATE> = RATE1
    END
    IF SIGN EQ '1' AND REPAYMENT.TYPE EQ 'ANNUITY' AND NOT(INT.LIQ.ACC) AND ACCOUNT.NO EQ CR.ACC THEN         ;* CI_10030825 - S
        IF TYPE.N.AMOUNT THEN
            ENTRY<AC.STE.ADDL.TRANS.REF,3> = 'IN-':TYPE.N.AMOUNT
        END
    END   ;* CI_10030825 - E
    ENTRIES<-1> = LOWER(ENTRY)

    RETURN

* EN_10002025 - Start
*Penalty calculation changes for the Upper ceiling rate - EN_10002223
*Call to CREATE.OD.PD.FT is done. Hence below para is commented.
****************
*BUILD.PD.ENTRY:
****************
* Build PD Entries only for a Loan Contract.
    IF SH.TYPE = 'P' THEN
        PD.ENTRY = RAISE(ENTRIES)
        PD.ENTRY<AC.STE.OUR.REFERENCE> = "AZ" :AC.ID
        PD.ENTRY<AC.STE.LIQUIDATION.MODE> = LIQU.MODE
        PD.ENTRY<AC.STE.REPAYMENT.DATE> = LIST.ID
        PD.ENTRY<AC.STE.REPAYMENT.TYPE> = 'PR'
        PD.ENTRY<AC.STE.REPAYMENT.AMT> = TOT.REPAY.AMT * SIGN
        PD.ENTRY<AC.STE.CONTRACT.INT.RATE> = PENAL.RATE
        PD.ENTRY<AC.STE.OUTSTANDING.BAL> = 0.00
        ENTRIES = LOWER(PD.ENTRY)
    END

    RETURN
*
* EN_10002025 - End

******************
RAISE.ACCOUNTING:
******************

    V = AZ.AUDIT.DATE.TIME
    TEXT = ''

* BG_100005280 - S ; * Sub account creation of savings-plan multi during EOD
*                    * has some overrides, hence "SAO" is passed.
* GEETH S
* Since the job is now called after SYSTEM.END.OF.DAY3 we may have
* to update activity record also.
* EN_10002025 - Start
* BG_100005750 - S
    IF PD.EOD.FLAG THEN
        TYPE = "SAO":FM:"":FM:"UPDATE.ACTIVITY"
    END ELSE
        IF NOT(ACCOUNT.TYPE<1>) THEN    ;*If it is a single acct....  ;*CI_10033200 S/E
            TYPE = "SNP":FM:"":FM:"UPDATE.ACTIVITY"
        END ELSE    ;*If it is a main account ;*CI_10033200 S
            TYPE = "SAO":FM:"":FM:"UPDATE.ACTIVITY"
        END         ;*CI_10033200 E
    END
* BG_100005750 - E
* EN_10002025 - End
* GEETH E
***        TYPE = "SAO":FM:"":FM:"UPDATE.ACTIVITY"
* BG_100005280 - E
    CALL EB.ACCOUNTING('AC',TYPE,ENTRIES,'')
* EN_10002025 - Start
    IF PD.EOD.FLAG THEN       ;* PD.EOD.FLAG set only for a Loan contract
        GOSUB UPDATE.PRINCIPAL          ;* BG_100008165 - S/E - This bit of code moved to UPDATE.PRINCIPAL para
    END ELSE
        EOD.FLAG = ''
        IF TEXT THEN
            PD.AZ.FLAG = ''
            GOSUB CREATE.FT.ON.HOLD
        END ELSE    ;* BG_100008077 - S
            IF L.D.CHK EQ 'LOAN' THEN   ;* BG_100008118 - S/E AZ.PRINCIPAL reduced only for a Loan contract
                GOSUB UPDATE.PRINCIPAL  ;* BG_100008165 - S/E - This bit of code moved to UPDATE.PRINCIPAL para
            END     ;* BG_100008118 - E
        END
    END

* EN_10002025 - End

    RETURN

***************
UPDATE.STMT.NO:
***************
    IF R.NEW(V-10) THEN
        R.AZ.ACCOUNT<AZ.STMT.NO> = R.NEW(V-10)
        R.AZ.ACCOUNT<AZ.OVERRIDE> = R.NEW(V-9)
    END
    RETURN

*******************
CREATE.FT.ON.HOLD:
*******************

*Penalty calculation changes for the Upper ceiling rate - EN_10002223
    PROC.DATE = SCH.DTE
    YAMOUNT = ''    ;* BG_100006700 S
    YAMOUNT<1> = TOT.REPAY.AMT
    IF REPAYMENT.TYPE = 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' THEN  ;* BG_100006939 -S
*        YAMOUNT<2> = R.AZ.SCHEDULES<AZ.SLS.TYPE.N, SCH.YV>  ;* N schedule Amount
        YAMOUNT<2> = TYPE.N.AMOUNT      ;* N schedule Amount ;* BG_100006939 - E
        YAMOUNT<3> = R.AZ.SCHEDULES<AZ.SLS.TYPE.P, SCH.YV>  ;* P Schedule Amount
        YAMOUNT<5> = INT.ADJ.AMT        ;* EN_10002616 S/E
    END ELSE        ;* Other than an
        YAMOUNT<2> = ''
        YAMOUNT<3> = YAMOUNT<1>         ;* P Schedule amount
    END
    IF BC.FLAG THEN ;* BG_100007155 - S - Restore the entries without charge (Only B schedule)
        ENTRIES = SAVE.CHG.ENTRIES
    END   ;* BG_100007155 - E
    CALL AZ.CREATE.OD.PD.FT(PD.AZ.FLAG,EOD.FLAG,AC.ID,'PR',YAMOUNT,ENTRIES,'',PROC.DATE)  ;* BG_100006700 E
* EN_10002616 S
* Mark that Int adjustment schedule is processed so that
* AZ.ACCT.BAL is updated with '*S'.
    INT.ADJ.MKR = '*S'
    GOSUB AZ.UPDATE.INT.ADJ.AMT
* EN_10002616 E

    RETURN

* BG_100005280 - S
****************
WRITE.SCH.HIST:
****************
* BG_100006496 - S
* Remove the statements for performance issue
*    SEL.HIST = 'SELECT ':FN.AZ.SCHEDULES.HIST:' WITH @ID LIKE ':AC.ID:'-':TODAY:'...'
*    CALL EB.READLIST(SEL.HIST,HIST.ID.ALL,'',NO.HIS,HIS.ERR)
*    SEQU.NO = '1' ;* BG_100005941 - S
*    IF NO.HIS THEN SEQU.NO + = NO.HIS
*    AZ.HIST.ID = ID.NEW:'-':TODAY:'-':SEQU.NO
*    NO.HIS += 1
*    AZ.HIST.ID = ID.NEW:'-':TODAY:'-':NO.HIS      ;* BG_100005941 - E Geting next serial number
* BG_100006496 - E
    AZ.HIS.REC<AZ.SLS.NOTES> = 'RESCHEDULED DUE TO CHANGE IN B-SCHEDULE DETAILS'
*      CALL F.WRITE (FN.AZ.SCHEDULES.HIST,AZ.HIST.ID,AZ.HIS.REC) ;* BG_100006496 - S
    CALL AZ.UPDATE.HIST.FILE(FN.AZ.SCHEDULES.HIST,ID.NEW,AZ.HIS.REC,'SCH',YCURR.HIST.NO)  ;* BG_100006496 - E

    RETURN
* BG_100005280 - E

* BG_100005941 - S
CYCLE.SCHEDULE.DATE:
*------------------*
* To Cycle Frequency for A/P/B Type of Schedules in AZ.ACCOUNT.
*
    YCHK.WRITE = ''
* EN_10002667 S
* SCH.NUMBER can be '0' for Annuity contract & 'A' schedule and in such case
* no need to cycle the frequency.

    DEL.CURR.SCH = ''
    IF SCH.TYPE = 'A' AND R.AZ.ACCOUNT<AZ.NUMBER,CNT>= 0 AND (R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8] LT YNEXT.DATE ) THEN
        DEL.CURR.SCH =1
    END
    IF NOT(DEL.CURR.SCH) THEN
* AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
        YNEXT.DATE<1> = YNEXT.DATE
        YNEXT.DATE<2> = AC.ID
        CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,CNT,YNEXT.DATE,YCHK.WRITE)
        SCH.FREQUENCY = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[9,5]
        SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
*    IF NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE THEN   ;* Over the scheduling  ;*BG_100008441 S
        IF ( NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE ) OR (SCH.DATE AND SCH.DATE GE MATURITY.DATE AND SCH.TYPE  EQ 'B' ) THEN         ;* Over the scheduling  ;*BG_100008441 E
            DEL.CURR.SCH = 1
        END
    END

    IF DEL.CURR.SCH THEN
* EN_1002667 E
        YCHK.WRITE = 'Y'      ;* changing the schedule
        FOR YI = AZ.TYPE.OF.SCHDLE TO AZ.RES.5    ;* remove the schedule from record
            DEL R.AZ.ACCOUNT<YI,CNT>
        NEXT YI
        CNT -= 1
        CNT.TYP.SCH -= 1
    END
    IF YCHK.WRITE THEN        ;* schedule has been changed
        GOSUB UPD.AZ.LIVE.HIS
    END
    RETURN
*BG_100005941 - E
*
************************************************************************
* EN_10002149 - S
UPDATE.CHG.DETAILS:

    LOCATE 'BC' IN R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> SETTING SCH.POS THEN
        CHARGE.CODE = R.AZ.ACCOUNT<AZ.SL.CHARGE.CODE,SCH.POS>
        R.FT.REC<FT.CHARGE.CODE> = 'D'
        CALL F.READ(FN.CHARGE.TYPE,CHARGE.CODE,R.CHG.REC,FV.CHARGE.TYPE,CHG.ERR)
        IF R.CHG.REC THEN
            R.FT.REC<FT.CHARGE.TYPE> = R.AZ.ACCOUNT<AZ.SL.CHARGE.CODE,SCH.POS>
        END ELSE
            R.FT.REC<FT.COMMISSION.TYPE> = R.AZ.ACCOUNT<AZ.SL.CHARGE.CODE,SCH.POS>
        END
        R.FT.REC<FT.CHARGES.ACCT.NO> = R.AZ.ACCOUNT<AZ.SL.CHG.LIQ.ACCT,SCH.POS>
    END ELSE
        R.FT.REC<FT.CHARGE.CODE> = 'WAIVE'
    END

    RETURN
* EN_10002149 - E

* EN_10002139 - S
CALL.FATAL.ERROR:
    Y.ERR.MSG = ''
    Y.ERR.MSG<1> = 'AZ.PROCESS.P.SCH'
    Y.ERR.MSG<3> = AC.ID
    Y.ERR.MSG<4> = 'APP ID MISSING'
    CALL FATAL.ERROR(Y.ERR.MSG)

    RETURN
* EN_10002139 - E

CYCLE.GRACE.PERIOD:
*------------------
* Cycling Grace period

    IF GRACE.PERIOD EQ 'MONTH.END' THEN ;* EN_10002295 - S
        GOSUB GET.MONTH.END
    END ELSE
        FINAL.GRACE.DATE = SCH.DTE      ;* Final grace list date
        CALL CDT(AZ$REGION,FINAL.GRACE.DATE,'+':GRACE.PERIOD)
    END   ;* EN_10002295 - E
    GRACE.END.DATE = LIST.ID  ;* Next Grace date
    CALL CDT(AZ$REGION,GRACE.END.DATE,'+1C')
    RETURN

************************************************************************
* EN_10002295 - S
GET.MONTH.END:
*-------------
* Get the Month End of Schedule date.

    YYEAR = SCH.DTE[1,4]
    YMONTH = SCH.DTE[5,2]
    BEGIN CASE
    CASE YMONTH EQ 2
        MONTH.DAYS = 28
        IF MOD(YYEAR,4) EQ 0 AND MOD(YYEAR,100) NE 0 THEN
            MONTH.DAYS = 29
        END ELSE
            IF MOD(YYEAR,400) EQ 0 THEN
                MONTH.DAYS = 29
            END
        END
    CASE (YMONTH EQ 1) OR (YMONTH EQ 3) OR (YMONTH EQ 5) OR (YMONTH EQ 7) OR (YMONTH EQ 8) OR (YMONTH EQ 10) OR (YMONTH EQ 12)
        MONTH.DAYS = 31
    CASE OTHERWISE
        MONTH.DAYS = 30
    END CASE
    FINAL.GRACE.DATE = YYEAR:YMONTH:MONTH.DAYS
    RETURN
* EN_10002295 - E

* BG_100007155 -S
CHARGE.ENTRIES.PARA:
*-------------------
* Raise the charge entries

    SAVE.CHG.ENTRIES = ENTRIES          ;* Save the entries without charge
    LOCATE 'BC' IN R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> SETTING SCH.POS THEN       ;* Locate BC possition in AZ.ACCOUNT
        CHG.ENTRIES = ''      ;* Initialise
        CHARGE.AMOUNT = ''
        IF R.AZ.ACCOUNT<AZ.FREQUENCY,SCH.POS>[1,8] EQ SCH.DTE THEN    ;* Check the schedule date equal to frequency of BC
* Charge code and other details are read from AZ.ACCOUNT because BC schedule charge details not update in AZ.SCHEDULES
            CHG.CODE = R.AZ.ACCOUNT<AZ.SL.CHARGE.CODE,SCH.POS>
            CHG.LIQ.ACC = R.AZ.ACCOUNT<AZ.SL.CHG.LIQ.ACCT,SCH.POS>
            CHARGE.AMOUNT<3> = R.AZ.ACCOUNT<AZ.PRINCIPAL>
            TYPE.CHG.CALC.BASE = R.AZ.ACCOUNT<AZ.SL.CHG.BASE.AMT,SCH.POS>
            BEGIN CASE
            CASE TYPE.CHG.CALC.BASE EQ 'INTEREST'
                TYPE.N.AMT = 0
                CALL AZ.GET.N.AMOUNT(AC.ID,R.AZ.SCHEDULES,SCH.DTE,TYPE.N.AMT,'','','','','')
                CHARGE.AMOUNT<3> = TYPE.N.AMT
            CASE TYPE.CHG.CALC.BASE EQ 'INSTALLMENT'
                CHARGE.AMOUNT<3> = R.AZ.ACCOUNT<AZ.AMOUNT,SCH.POS>
            END CASE
* In AZ.CHARGE.ACCOUNTING routine, getting the currency from AZ$R.ACCOUNT common variable. So here
* assign the account record into AZ$R.ACCOUNT
*
            PROC.DATE = SCH.DTE
            SAVE.AZ$R.ACCOUNT = AZ$R.ACCOUNT
            AZ$R.ACCOUNT = R.ACCOUNT
            CALL AZ.CHARGE.ACCOUNTING(CHG.LIQ.ACC,AC.CCY,CHRG.CATEG,CHG.CODE,CHARGE.AMOUNT,PROC.DATE,CHG.ENTRIES)
            AZ$R.ACCOUNT = SAVE.AZ$R.ACCOUNT

            IF CHG.ENTRIES THEN         ;* Append the charge entries into ENTRIES
                ENTRIES<-1> = CHG.ENTRIES
            END
        END

    END
    RETURN

* BG_100007155 -E

* BG_100007724 - S
RASING.CORRECTION.ENTRIES:
*-------------------------
    IF APP.REC<AZ.APP.APPLY.PENALTY> EQ 'Y' THEN  ;* CI_10026348 - S/E --> Should not update the penal rate after grace period when apply penalty is No
        P.RATE = 'UPD.GRACE.PENAL'      ;* Pass the P.Rate value is UPD.GRACE.PENAL. This value checked in AZ.UPDATE.ADI routine
        YDATE = SCH.DTE
        CALL AZ.UPDATE.ADI(AC.ID,YDATE,R.AZ.SCHEDULES,P.RATE)
        CALL AZ.BV.INT.PROCESS(AC.ID, YDATE)
    END ELSE        ;* CI_10040451 S
        IF APP.REC<AZ.APP.PD.LINK.TO.AZ> EQ 'YES' THEN
            GRACE.FLAG = 1
        END         ;* CI_10040451 E
    END   ;* CI_10026348 - S/E

    RETURN
* BG_100007724 - E
*
* BG_100008118 - S
UPDATE.AZ.ACCT.BAL:
*-----------------
* Update the AZ.ACCT.BAL record
    Y.ACCT.BAL = '' ;* CI_10047945 S/E

    IF ACCT.SYNC THEN         ;* Now AZ.ACCT.BAL update only for ACCT.SYNC is Yes
        IF TOT.REPAY.AMT THEN
            Y.ACCT.BAL = TOT.REPAY.AMT  ;* Principal in first multivalue set
        END
        IF REPAYMENT.TYPE EQ 'ANNUITY' AND TYPE.N.AMOUNT THEN         ;* Annuity amouunt split into two part(PR and IN)
            Y.ACCT.BAL = Y.ACCT.BAL:FM:TYPE.N.AMOUNT        ;* Interest in second Multivalue set
        END
        IF Y.ACCT.BAL THEN
            CALL AZ.UPDATE.ACCT.BAL(AC.ID,'',Y.ACCT.BAL,SCH.DTE,'ADD','')       ;* Call without amount type
        END
        IF UPDATE.INT.FLAG THEN
            GOSUB INT.ADJ.PROCESS
        END ELSE
            GOSUB AZ.UPDATE.INT.ADJ.AMT ;* EN_10002616 S/E
        END
    END
*
    RETURN
* BG_100008118 - E

****************
INT.ADJ.PROCESS:
****************
    IF INT.ADJ.AMT THEN
        NO.REP = DCOUNT(INT.ADJ.ARRAY<1>, @VM)
        FOR NO.CNT = 1 TO NO.REP
            IF INT.ADJ.AMT < INT.ADJ.ARRAY<2,NO.CNT> THEN
                INT.ADJ.ARRAY<2,NO.CNT> = INT.ADJ.AMT
            END
            CALL AZ.UPDATE.ACCT.BAL(AC.ID,'',-INT.ADJ.ARRAY<2,NO.CNT>:INT.ADJ.MKR,INT.ADJ.ARRAY<1,NO.CNT>,'ADD','INT.ADJ')
            INT.ADJ.AMT -= INT.ADJ.ARRAY<2,NO.CNT>
            IF INT.ADJ.AMT <=0 THEN EXIT
        NEXT NO.CNT
        INT.ADJ.AMT =0 ;  INT.ADJ.MKR =''; INT.ADJ.ARRAY =''
    END
    RETURN

*---------------------
AZ.UPDATE.INT.ADJ.AMT:
*---------------------
    IF INT.ADJ.AMT THEN
        NO.CNT = DCOUNT(INT.ADJ.ARRAY<1>, @VM)
        FOR NO.REP = 1 TO NO.CNT
            CALL AZ.UPDATE.ACCT.BAL(AC.ID,'',-INT.ADJ.ARRAY<2,NO.REP>:INT.ADJ.MKR,INT.ADJ.ARRAY<1,NO.REP>,'ADD','INT.ADJ')
        NEXT NO.REP
        INT.ADJ.AMT =0 ; INT.ADJ.MKR =''; INT.ADJ.ARRAY =''
    END
    RETURN


* BG_100008165 - S
UPDATE.PRINCIPAL:
*---------------
* Update the Principal field in AZ.ACCOUNT
* Stop the updation of AZ.PRINCIPAL when REDUCE.LIMIT is NO (Revolving Limit)
*
    IF REPAYMENT.TYPE EQ 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' THEN
*            IF TOT.REPAY.AMT LE R.AZ.SCHEDULES<AZ.SLS.TYPE.N,SCH.YV> THEN ;* BG_100006939 - S
        IF TOT.REPAY.AMT LE (TYPE.N.AMOUNT+INT.ADJ.AMT) THEN
            TOT.REPAY.AMT = 0
        END ELSE
*                TOT.REPAY.AMT = TOT.REPAY.AMT - R.AZ.SCHEDULES<AZ.SLS.TYPE.N,SCH.YV>
            TOT.REPAY.AMT = TOT.REPAY.AMT - TYPE.N.AMOUNT -INT.ADJ.AMT          ;* BG_100006939 - E
        END
    END
    IF RED.LIMIT NE 'NO' THEN ;* Here stop only for Principal updation. Because the TOT.REPAY.AMT is used in UPDATE.AZ.ACCT.BAL para
*        R.AZ.ACCOUNT<AZ.PRINCIPAL> = PRINC.AMT - TOT.REPAY.AMT ;* EN_10002652 - S // Wrongly update the principal when process the more then one schedules at the time (1 sch and remaining grace)
* because PRINC.AMT variable is initialise in AZ.ACCOUNT.DETAILS para
        R.AZ.ACCOUNT<AZ.PRINCIPAL> = R.AZ.ACCOUNT<AZ.PRINCIPAL> - TOT.REPAY.AMT ;* EN_10002652 - E
        Y.CHG.DATE.POS = DCOUNT(R.AZ.SCHEDULES<AZ.SLS.CHANGE.DATE>,VM) + 1      ;*CI_10037755 - S
        R.AZ.SCHEDULES<AZ.SLS.NEW.PRINCIPAL,Y.CHG.DATE.POS> = R.AZ.ACCOUNT<AZ.PRINCIPAL>
        R.AZ.SCHEDULES<AZ.SLS.SCH.CALC.BASE,Y.CHG.DATE.POS> = R.AZ.ACCOUNT<AZ.CALCULATION.BASE>
        R.AZ.SCHEDULES<AZ.SLS.CHANGE.DATE,Y.CHG.DATE.POS> = TODAY     ;*CI_10037755 - E
    END
    IF AZ.SETTLEMENT THEN     ;* EN_10002652 - S ;* Apply settlement priority during COB
        REPAY.AMOUNT = REPAY.AMOUNT - TOT.REPAY.AMT         ;* Reduce the repay account balance after process the schedules
    END   ;* EN_10002652 - E
    CALL F.WRITE(FN.AZ.ACCOUNT, AC.ID, R.AZ.ACCOUNT)
    CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)      ;*CI_10037755 - S/E
    GOSUB UPDATE.AZ.ACCT.BAL  ;* BG_100008118 - S/E
    RETURN
* BG_100008165 - E
*------------------  ;*BG_100008486 S
READ.ACCOUNT.PARA:
*------------------
    ACC.REC = '' ; ACC.ERR = ''
    CALL F.READ(FN.ACCOUNT,Y.ACCT.ID,ACC.REC,FV.ACCOUNT,ACC.ERR)
    IF NOT(ACC.ERR) THEN
        ACCT.OFFICER = ACC.REC<AC.ACCOUNT.OFFICER>
        AC.CAT = ACC.REC<AC.CATEGORY>
    END
    RETURN          ;*BG_100008486 E


*-------------------
BUILD.INT.CR.ENTRY:
*-------------------

    GOSUB GET.EXCH.AMOUNT     ;* Get a echange amount of interest
    SIGN = 1
    CALL AZ.GET.TXN.CODE('INT.REPAY','',CR.TXN.CODE)        ;* Get Interest repayment code
    TXN.CODE = CR.TXN.CODE
    Y.ACCT.ID = ACCOUNT.NO
    GOSUB READ.ACCOUNT.PARA   ;*BG_100008486 E
    GOSUB BUILD.BASE.ENTRY    ;* Build credit entries
    RETURN

* CI_10038593 - S
GET.GRACE.PAID.INTEREST:
*----------------------
* Getting the Paid Interest
*
    R.AZ.ACCT.BAL = ''
    CALL F.READ(FN.AZ.ACCT.BAL,AC.ID, R.AZ.ACCT.BAL, FV.AZ.ACCT.BAL, ACCT.BAL.ERR)
    IF R.AZ.ACCT.BAL THEN
        U.GR.PAID.INTEREST = ''

        ACCT.BAL.DATES = R.AZ.ACCT.BAL<AZ.ACCT.DATE>
        LOCATE SCH.DTE IN ACCT.BAL.DATES<1,1> SETTING ACT.BAL.POS THEN
            U.GR.PAID.INTEREST = R.AZ.ACCT.BAL<AZ.ACCT.INTEREST,ACT.BAL.POS>

        END
    END

    RETURN
* CI_10038593 - E

PROCESS.GRACE.ENTRIES:
    IF ENTRIES THEN
        GOSUB RAISE.ACCOUNTING
        IF GRACE.FLAG THEN
            CALL AZ.BV.INT.PROCESS(AC.ID, CAP.DATE)         ;*CI_10036529 S/E
            IF AZ$R.SCHEDULES THEN      ;*CI_10037644 S
                R.AZ.SCHEDULES = AZ$R.SCHEDULES
                AZ$R.SCHEDULES = ''
            END
        END         ;*CI_10037644 E
        GOSUB UPDATE.STMT.NO
        GOSUB UPD.AZ.LIVE.HIS
    END
    RETURN

TELLER.PROCESSING:
    BEGIN CASE
    CASE L.D.CHK = 'LOAN' AND  R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> = 'ANNUITY'
* Two seperate TELLER.DEFAULT should be created for PR and N component in case of Annuity contract. ;*CI_10034978 S
        CALL AZ.UPDATE.TELLER.DEFAULT(R.AZ.ACCOUNT<AZ.CUSTOMER>,AC.ID,AC.CCY,U.PARAMETER,'P','R',R.AZ.SCHEDULES<AZ.SLS.TYPE.P,SCH.YV>,SCH.DTE,'')     ;*EN_10002770S/E
        CUSTOMER.ID = ''      ;* CI_10037781 S
        IF R.AZ.ACCOUNT<AZ.INTEREST.LIQU.ACCT> THEN
            Y.ACCT.ID = R.AZ.ACCOUNT<AZ.INTEREST.LIQU.ACCT>
            GOSUB READ.ACCOUNT.PARA
            CUSTOMER.ID = ACC.REC<AC.CUSTOMER>
        END ELSE
            Y.ACCT.ID = AC.ID
            CUSTOMER.ID = R.AZ.ACCOUNT<AZ.CUSTOMER>
        END
        CALL AZ.UPDATE.TELLER.DEFAULT(CUSTOMER.ID,Y.ACCT.ID,AC.CCY,U.PARAMETER,'N','R',TYPE.N.AMOUNT ,SCH.DTE,'')       ;*EN_10002770S/E
* EN_10002616 S
*  Update AZ.ACCT.BAL with '*S' to indicate that this
* schedule is processed and hence should not be picked up
* by other COB jobs.
        INT.ADJ.MKR = '*S'
        GOSUB AZ.UPDATE.INT.ADJ.AMT
* EN_10002616 E
    CASE L.D.CHK = 'LOAN'
        CALL AZ.UPDATE.TELLER.DEFAULT(R.AZ.ACCOUNT<AZ.CUSTOMER>,AC.ID,AC.CCY,U.PARAMETER,'P','R',TOT.REPAY.AMT,SCH.DTE,'')        ;*EN_10002770S/E
    CASE 1
        CALL AZ.UPDATE.TELLER.DEFAULT(R.AZ.ACCOUNT<AZ.CUSTOMER>,AC.ID,AC.CCY,U.PARAMETER,'B','R',TOT.REPAY.AMT,SCH.DTE,'')        ;*EN_10002770S/E
    END CASE
    RETURN

FORM.DEBIT.INFO:
* Form debit info
    ACCOUNT.NO = DR.ACC ;     SIGN = -1
* EN_10002025 - Start
    IF SH.TYPE = 'P' THEN
        CALL AZ.GET.TXN.CODE('PR.REPAY',DR.TXN.CODE,'')     ;* EN_10002256 S/E
    END
* EN_10002025 - End
    TXN.CODE = DR.TXN.CODE ;    Y.ACCT.ID = DR.ACC          ;*BG_100008486 S
    GOSUB READ.ACCOUNT.PARA   ;*BG_100008486 E
    GOSUB BUILD.BASE.ENTRY
* EN_10002025 - Start
    IF PD.AZ.FLAG = '' THEN
        RETURN
    END
*Penalty calculation changes for the Upper ceiling rate - EN_10002223
    EOD.FLAG = '' ;        PROC.DATE = SCH.DTE ;        YAMOUNT = ''  ;* BG_100006700 S
    IF ENTRIES<1,AC.STE.AMOUNT.FCY> THEN
        YAMOUNT<1> = ENTRIES<1,AC.STE.AMOUNT.FCY>
    END ELSE
        YAMOUNT<1> = ENTRIES<1,AC.STE.AMOUNT.LCY>
    END
* If annuity type the pass the three value (Total, P sch, N sch) amount in this variable
    IF REPAYMENT.TYPE = 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' THEN  ;* BG_100006939 -S
        YAMOUNT<2> = TYPE.N.AMOUNT      ;* N schedule Amount ;* BG_100006939 - E
        YAMOUNT<3> = R.AZ.SCHEDULES<AZ.SLS.TYPE.P, SCH.YV>  ;* P Schedule Amount
        YAMOUNT<5> = INT.ADJ.AMT        ;* EN_10002616 S/E
    END ELSE        ;* Other than an
        YAMOUNT<2> = ''
        YAMOUNT<3> = ABS(YAMOUNT<1>)    ;* P Schedule amount
    END   ;* BG_100006700 E
    CALL AZ.CREATE.OD.PD.FT(PD.AZ.FLAG,EOD.FLAG,AC.ID,'PR',YAMOUNT,ENTRIES,RET.ENTRIES,PROC.DATE)   ;* BG_100006700 - S
* Here check the Return entries (RET.ENTRIES)
* If entry not found in this field the Overdues update for entire amount
* If entry is found check the Transaction amount and Raise the credit entries Because
* some of amount found in working balance field in Repay account it is update the
* Overdues and Raise the repay account entry. So the credit amount must be change.
    BEGIN CASE
    CASE PD.AZ.FLAG <> 'NO'
        ENTRIES = RET.ENTRIES
    CASE PD.AZ.FLAG = 'NO' AND NOT(RET.ENTRIES)   ;* Check creation of overdues
        ENTRIES = ''          ;* Entry is not generating for overdues account
    CASE PD.AZ.FLAG ='NO'
        ENTRIES = RET.ENTRIES
        FCY.AMOUNT = ''
        LCY.AMOUNT = ''
        ENT.POS = 0
        LOOP
            ENT.POS += 1
            IN.ENTRIES = RET.ENTRIES<ENT.POS>
        WHILE IN.ENTRIES
            BEGIN CASE
            CASE IN.ENTRIES<1,AC.STE.AMOUNT.LCY> LE 0 AND  IN.ENTRIES<1,AC.STE.AMOUNT.FCY>
                FCY.AMOUNT += ABS(IN.ENTRIES<1,AC.STE.AMOUNT.FCY>)
                LCY.AMOUNT += ABS(IN.ENTRIES<1,AC.STE.AMOUNT.LCY>)
            CASE IN.ENTRIES<1,AC.STE.AMOUNT.LCY> LE 0
                LCY.AMOUNT += ABS(IN.ENTRIES<1,AC.STE.AMOUNT.LCY>)
            END CASE

        REPEAT
        BEGIN CASE
        CASE FCY.AMOUNT AND  FCY.AMOUNT < TOT.REPAY.AMT
            TOT.REPAY.AMT = FCY.AMOUNT
            AMOUNT = LCY.AMOUNT
        CASE FCY.AMOUNT
            NULL
        CASE LCY.AMOUNT AND LCY.AMOUNT < TOT.REPAY.AMT
            TOT.REPAY.AMT = LCY.AMOUNT
            AMOUNT = LCY.AMOUNT
        CASE LCY.AMOUNT
            NULL
        END CASE

    END CASE

    RETURN

FORM.CREDIT.INFO:
* Form credit info
* BG_100006939 S
* If repayment type is annuity and LIQ.ACCT is found, Split the credit entry into two part
* 1. Build the liq account credit entry for N amount
* 2. Build the AZ account credit entry for Principal

    SAVE.TRAN.AMOUNT = TOT.REPAY.AMT    ;* Save the total transaction amount
* EN_10002616 S
* For the interest adjustment amount, credit AZINTADJ Suspense
* account.
    ANNUITY.N.AMOUNT = 0
    IF INT.ADJ.AMT THEN
        TOT.REPAY.AMT = INT.ADJ.AMT
        CALL AZ.GET.SUSP.ACCOUNT(AC.CCY, 'AZINTADJ',SUSP.ACCT,RES.1,RES.2,RES.3)
        ACCOUNT.NO = SUSP.ACCT
        GOSUB BUILD.INT.CR.ENTRY
        ANNUITY.N.AMOUNT = INT.ADJ.AMT
    END

    IF INT.LIQ.ACC AND REPAYMENT.TYPE EQ 'ANNUITY' AND LAST.DAY.INCL[1,1] NE 'Y' AND SH.TYPE EQ 'P' THEN      ;* BG_100006939 -S/E
        IF TYPE.N.AMOUNT THEN ;* CI_10038593 - S If type n amount is found than raise the entries
            TOT.REPAY.AMT = (TYPE.N.AMOUNT - ANN.ADJ.AMT)   ;* Build the Interest Liqudation account entries for N amount
            ACCOUNT.NO = INT.LIQ.ACC
            GOSUB BUILD.INT.CR.ENTRY
            ANNUITY.N.AMOUNT += (TYPE.N.AMOUNT - ANN.ADJ.AMT)
        END         ;* CI_10038593 - E
    END

    TOT.REPAY.AMT = SAVE.TRAN.AMOUNT - ANNUITY.N.AMOUNT     ;* If annuity repayment, calculate the principal repayment amount only
* EN_10002616 E
    GOSUB GET.EXCH.AMOUNT     ;* Get a exchange amount of principal

* BG_100006939 E
    IF TOT.REPAY.AMT THEN     ;* BG_100006939 - S/E
        ACCOUNT.NO = CR.ACC
        SIGN = 1
        IF SH.TYPE = 'P' THEN ;* EN_10001740 - S
* LOAN.REPAY txn code is used only for AZ.SETTLEMENT.PRIORITY.
            CALL AZ.GET.TXN.CODE('PR.REPAY','',CR.TXN.CODE) ;* EN_10002256 S/E
        END         ;* EN_10001740 - E

* EN_10001970 - S
*        IF APP.REC<AZ.APP.MULTI> EQ 'YES' AND REPAYMENT.TYPE EQ 'SAVINGS-PLAN' THEN ;* EN_10002295 - S
        IF REPAYMENT.TYPE EQ 'SAVINGS-PLAN' THEN  ;* EN_10002295 - E / B schedule allowed both Main account and Normal Account
            IF SH.TYPE = 'B' THEN
                CALL AZ.GET.TXN.CODE('DEPOSIT.CR','',CR.TXN.CODE)
            END
        END
* EN_10001970 - E
        TXN.CODE = CR.TXN.CODE
        Y.ACCT.ID = CR.ACC    ;*BG_100008486 S
        GOSUB READ.ACCOUNT.PARA         ;*BG_100008486 E
        GOSUB BUILD.BASE.ENTRY
    END   ;* BG_100006939 - S/E
    RETURN

UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated during COB for any number of schedule cycling and schedule process.

    CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',AC.ID,R.AZ.ACCOUNT)

    RETURN

END

