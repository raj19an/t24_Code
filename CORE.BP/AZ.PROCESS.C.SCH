* Version 2 12/06/01  GLOBUS Release No. G13.2.01 25/03/03
*-----------------------------------------------------------------------------
* <Rating>-356</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.C.SCH(AC.ID)

* This routine raises accounting entries for the "C" schedules for
* all the all in one contracts which are due upto next workng day.
* The incoming argument is the AZ Account Number.
*
************************************************************************
* Modification History *
*-----------------------
* 28/01/04  -  CI_10016963
*              Routine re-written for bug fixes and performance.
*
* 28/01/04  -  EN_10002149
*              Cycling and update the FREQUENCY for 'C' type of schedules only
*
* 09/07/04  -  EN_10002223 / EN_10002232 & EN_10002295
*              UCR enhancement
*              GRACE.PERIOD field introduced in AZ.ACCOUNT.
*              Handling MONTH.END grace period
*              Charges done for Charge calculation Base
*
* 01/11/04 - CI_10024192
*            Rasing grace entries(grace details updated in sch) during cob when
*            remove the grace period in middle of the contract during online
*
* 21/02/05 - CI_10027573/CI_10027575
*            Dont write AZ.ACCOUNT to AZ.ACCOUNT$HIS during schedule cycling.
*            Use  F.WRITE to update the AZ.ACCOUNT record with scheduled frequency date.
*
* 02/05/05 - EN_10002493
*            Update the charge amount and charge liqudation account into CHARGE.AMOUNT
*            and CHG.LIQ.ACCT field of AZ.ACCT.BAL file
*
* 08/08/05 - EN_10002616
*            If charge calculation base is Interest/ Annuity, then add
*            Interest adjustment amount to Interest amount
*
* 31/08/05 - EN_10002652
*            Add L or D into control list variable while enable the settlement priority during cob
*            So here assign the date value only into the LIST.ID variable.
*
* 21/09/05 - CI_10034861
*            If GRACE.PERIOD is '00C' then, do not consider the GRACE days.
*
* 15/12/05 - CI_10037365
*            When AC.LOCKED.EVENTS are defined for charge repayment account, PD is created on the EOD of
*            repayment date itself even when Grace days are defined in the AZ contract. A new routine has
*            been introduced to calculated the working balance of the Repay account.
*
* 02/01/06 - CI_10037797
*            AZ.EOD.PROCESS.SCH Job hangs while processing charges in grace period.
*
* 23/04/06 - EN_10002912
*            Amendment of REPAYMENT.TYPE in AZ.LOANS. Changes are made to refer REPAYMENT.TYPE
*            from AZ.ACCOUNT instead of AZ.PRODUCT.PARAMETER in AZ.LOANs to give provision for
*            changing the REPAYMENT.TYPE during the life term of a contract.
*
* 05/07/06 - CI_10045362
*            Call AC.GET.AVAILABLE.AMOUNT instead of AZ.CALC.AVAILABLE.BALANCE as it
*            also check for limit of repay account.
*
* 25/04/07 - EN_10003299
*            AZ.ACCOUNT$HIS file will be updated due to 'C' schedule cycling.
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 14/06/09 - EN_10004148
*            Pass charge code as argument to AZ.UPDATE.ACCT.BAL for maintaing the charge code in AZ.ACCT.BAL
*            Sar.Ref:SAR-2009-02-13-0001
*
* 19/06/09 - CI_10063965
*            Should take the schedule balance from the schedules record as charge calc
*            base amount
*
* 15/07/09 - BG_100024522
*            Delete future dated charges from AZ when it cross the charge date.
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 19/04/10 - Defect - 102007 / Task - 102915
*            Revisiting CI_10068470. After rollover of FIXED deposits the schedules are not
*            introduced based on CR.INT.FQU in APP.
*
* 24/03/11 - Task - 178112
*            Ref : Defect 174730
*            Charge Processing on Maturity date
*
* 05/08/11 - Task: 256139
*            Defect: 218781 & Ref: PACS00055989
*            The STMT.NO is not getting updated for AZ, during "C" schedule process.
*
**************************************************************************************
* Note : EN_10002232
*
*  This routine check the charge liqudation account balances. The balance
*  is insufficient and grace period is found then update the GRACE.DATE only.
*  Here we are not updating GRACE.OD.AMT because more than one charge code found
*  in a single date, there is a problem.
*  The part amount is found in chg liq a/c , we raise either FT or exception
*
*  Here we are handling three different method for insufficient funds
*  1. Set 'YES' in PD.LINK.TO.AZ field in APP, It is Create the PD
*  2. Set 'NO' in PD.LINK.TO.AZ field in APP, It is create a EXCEPTION.LOG.FILE
*  3. Set null value in PD.LINK.TO.AZ field in APP, It is Create a FT on HOLD file
*
*  The Incoming parameter have two value
*  1. Account Number
*  2. Charge Process Status.
*     ALL - Process all charges
*     YES - Process All charges except Charge Calc Base is INTEREST
*     NO  - Process not done for INTEREST (Return value)
*
************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_AZ.COMMON
    $INSERT I_BATCH.FILES
    $INSERT I_AZ.EOD.PROCESS.SCH.COMMON
    $INSERT I_AZ.ACCOUNT.COMMON
    $INSERT I_F.AZ.PRODUCT.PARAMETER    ;* EN_10002232
    $INSERT I_F.STMT.ENTRY    ;* EN_10002232
    $INSERT I_F.DATES
*
*************
* MAIN PARA *
*************
    GOSUB INITIALISE          ;* EN_10002232 S/E
    GOSUB AZ.ACCOUNT.DETAILS
    GOSUB APP.DETAILS         ;* EN_10002232 S/E

*-----------------------------------------------------------------------------------------
*** If maturity date falls on split month end, charge would have get processed twice i.e
*** during sod process and maturity process of deposit. Hence charge process on mat date
*** skipped during sod for split month end as it is going to get processed at maturity processing.
*-----------------------------------------------------------------------------------------
    IF LIST.ID NE MAT.DATE OR DEPOSIT.MATURITY THEN
        GOSUB PROCESS.PARA
        ID.NEW = SAVE.ID.NEW  ;* EN_10002232 - S/E
        AC.ID<2> = C.PROCESS  ;* EN_10002295 - S/E - Return the charge process status
    END
    RETURN
*
*******************
AZ.ACCOUNT.DETAILS:
*******************
*    MAIN.ACCT = '' ; ENTRIES = '' ;* EN_10002232 - S/E
    CALL DBR('ACCOUNT':FM:AC.MASTER.ACCOUNT,AC.ID,MAIN.ACCT)
    CALL F.READ(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,YSERR)
    CALL F.READ(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,AZ.ERR)
    AIO.PRODUCT = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>       ;* EN_10002232 S
    MAT.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE>
    IF NOT(AIO.PRODUCT) THEN
        GOSUB CALL.FATAL.ERROR          ;* EN_10002232 E
    END
    CALL F.READ(FN.ACCOUNT,AC.ID,AZ$R.ACCOUNT,FV.ACCOUNT,AC.ERR)
    AC.CCY = R.AZ.ACCOUNT<AZ.CURRENCY>
    CHRG.CATEG = R.AZ.ACCOUNT<AZ.CATEGORY>
    GRACE.PERIOD = R.AZ.ACCOUNT<AZ.GRACE.PERIOD>  ;* EN_10002295 - S/E
    IF GRACE.PERIOD[1,2] = '00' THEN
        GRACE.PERIOD = ''     ;*CI_10034861 S/E
    END
    RETURN
*
* EN_10002232 - S
INITIALISE:
*----------
    DEPOSIT.MATURITY = ''
    LIST.ID = CONTROL.LIST<1,1>[8]      ;* CI_10045362 - S/E ;* EN_10002652 - S/E // Assign the date value only

    IF AC.ID<3> EQ 'DEPOSIT.MATURITY' THEN        ;* Charge processing on deposit maturity if applicable
        DEPOSIT.MATURITY = 1
        LIST.ID = AC.ID<4>    ;* maturity date
    END

    C.PROCESS = AC.ID<2>      ;* EN_10002295 - S - Charge process status
    AC.ID = AC.ID<1>          ;* EN_10002295 - E - Account Number
    SAVE.ID.NEW = ID.NEW
    ID.NEW = AC.ID
    TRUE = 1
    FALSE = 0
    MAIN.ACCT = ''
    PD.AZ.FLAG = ''
    PD.EOD.FLAG = ''
    ENTRY.FLAG = ''
    GRACE.SET.FLAG = ''
    CALL AZ.GET.REGION(AZ$REGION)       ;* This is called to get local region.
    GOSUB REPEAT.INITIALISE
    LIQ.AC.ARRAY = ''         ;* EN_10002652 - S
    LIQ.AC.BAL.ARRAY = ''     ;* EN_10002652 - E
    R.INT.WORK = ''
    NO.OF.CHGS = '' ;*BG_100024522 - S
    CHG.UPD = 0     ;*BG_100024522 - E

    RETURN

REPEAT.INITIALISE:
* Each and every schedule initialise this below variable

    BAL.ENTRIES = ''
    PD.ENTRIES = ''
    FT.ENTRIES = ''
    EXCEP.ACCT = ''
    EXCEP.CURRENCY = ''
    EXCEP.AMOUNT = ''

    RETURN

**************
APP.DETAILS:
**************
    APP.REC = ''
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',APP.REC,AIO.PRODUCT,FV.AZ.PRODUCT.PARAMETER,APP.ERR)          ;* record stored in dynamic array
    IF APP.ERR THEN
        GOSUB CALL.FATAL.ERROR
    END
    L.D.CHK = APP.REC<AZ.APP.LOAN.DEPOSIT>
    PD.AZ.FLAG = APP.REC<AZ.APP.PD.LINK.TO.AZ>
*    GRACE.PERIOD = APP.REC<AZ.APP.GRACE.PERIOD> ;* EN_10002295 - S/E
    IF APP.REC<AZ.APP.CREATE.PD.EOD> EQ 'YES' THEN
        PD.EOD.FLAG = TRUE
    END ELSE
        IF R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> NE 'CREDIT-CARD' AND PD.AZ.FLAG THEN ;*EN_10002912S/E
            PD.EOD.FLAG = TRUE
        END
    END

    RETURN

* EN_10002232 - E
*
*************
PROCESS.PARA:
*************
    IF MAIN.ACCT THEN         ;* EN_1000223E - S
        ID.NEW = MAIN.ACCT
    END   ;* EN_10002232 - E
    COMI = LIST.ID:'DAILY'    ;* EN_10002149 - S get a next calendar date
    CALL CFQ
    YNEXT.DATE = COMI[1,8]    ;* EN_10002149 - E

* Here process the Grace schedules
    IF L.D.CHK EQ 'LOAN' THEN
        G.FLAG = 1
        LOOP
        WHILE G.FLAG
            GOSUB REPEAT.INITIALISE
            ENTRY.FLAG = FALSE
            GOSUB GRACE.SCHEDULE.PROCESS
            IF ENTRY.FLAG THEN
                GOSUB RAISE.ACCOUNTING
                GOSUB UPDATE.STMT.NO
                GOSUB UPD.AZ.LIVE.HIS
            END
        REPEAT
    END
    IF C.PROCESS EQ 'NO' THEN
        RETURN      ;* EN_10002295 - S/E - Process not done
    END
* Here process the actual schedules. This code move to ACTUAL.SCHEDULE.PROCESS para
    GOSUB REPEAT.INITIALISE
    ENTR.FLAG = FALSE
    GOSUB ACTUAL.SCHEDULE.PROCESS
    IF ENTRY.FLAG THEN
        GOSUB RAISE.ACCOUNTING
        GOSUB UPDATE.STMT.NO
        GOSUB UPD.AZ.LIVE.HIS
    END

*BG_100024522 - S
*Delete future dated charges from AZ when it cross the CHARGE.DATE.

    NO.OF.CHGS = DCOUNT(R.AZ.ACCOUNT<AZ.CHARGE.DATE>,VM)
    FOR NO.CNT = 1 TO NO.OF.CHGS
        IF LIST.ID EQ R.AZ.ACCOUNT<AZ.CHARGE.DATE,NO.CNT> THEN
            FOR NO.REP = AZ.CHARGE.CODE TO AZ.TAX.ACCT
                DEL R.AZ.ACCOUNT<NO.REP,NO.CNT>
            NEXT NO.REP
            NO.CNT -= 1 ; NO.OF.CHGS -= 1
            CHG.UPD = 1       ;*Set flag if any charges deleted to update AZ
        END
    NEXT NO.CNT

    IF CHG.UPD THEN
        CALL F.WRITE(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT)
    END
*BG_100024522 - E


    RETURN

ACTUAL.SCHEDULE.PROCESS:
*-----------------------
* Here we process the actual schedules entries

    LOCATE LIST.ID IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> SETTING YV  ELSE
        RETURN
    END
    TYPE.CHG.CALC.BASE = R.AZ.SCHEDULES<AZ.SLS.CHG.CALC.BASE,YV>      ;* EN_10002295 - S
    IF C.PROCESS EQ 'YES' AND TYPE.CHG.CALC.BASE EQ 'INTEREST' THEN
        C.PROCESS = 'NO'
        RETURN
    END   ;* EN_10002295 - E
    SCH.DTE = R.AZ.SCHEDULES<AZ.SLS.DATE,YV>
    IF R.AZ.SCHEDULES<AZ.SLS.CHG.LIQ.ACCT,YV> THEN
        GRACE.SET.FLAG = FALSE
        GOSUB PROCESS.WORKING.BALANCE   ;* Build the working balance for charge liqudation account
        GOSUB PROCESS.CHARGES ;* Build the entries and check with charge liq a/c working balances
        IF GRACE.SET.FLAG THEN
            IF GRACE.PERIOD THEN
                GOSUB CYCLE.GRACE.PERIOD
                R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE,YV,-1> = 'C-':GRACE.END.DATE
                R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT,YV,-1> = '0'
                CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)
            END ELSE
                ENTRY.FLAG = TRUE       ;* Raise the entry
            END
        END ELSE
            ENTRY.FLAG = TRUE ;* Raise the entry
        END
    END
    CNT.TYP.SCH = DCOUNT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>,VM)          ;* EN_10002149 - S
    FOR CNT = 1 TO CNT.TYP.SCH
        IF R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,CNT> NE 'C' THEN
            CONTINUE          ;* schedule cycling 'C' type of schedules only
        END
        GOSUB CYCLE.SCHEDULE.DATE
    NEXT CNT        ;* EN_10002149 - E

    RETURN

GRACE.SCHEDULE.PROCESS:
*----------------------
* Here process the grace schedule date

    GRACE.SET.FLAG = FALSE
    ALL.GRACE.DATE = R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE>
    U.GRACE.DATE = 'C-':LIST.ID
    U.FM = ''
    U.VM = ''
    U.SM = ''
    FIND U.GRACE.DATE IN ALL.GRACE.DATE SETTING U.FM, U.VM, U.SM ELSE
        G.FLAG = ''
        RETURN
    END
    YV = U.VM
    TYPE.CHG.CALC.BASE = R.AZ.SCHEDULES<AZ.SLS.CHG.CALC.BASE,YV>      ;* EN_10002295 - S
    IF C.PROCESS EQ 'YES' AND TYPE.CHG.CALC.BASE EQ 'INTEREST' THEN
        C.PROCESS = 'NO'
        G.FLAG = ''
        RETURN
    END   ;* EN_10002295 - E
    SCH.DTE = R.AZ.SCHEDULES<AZ.SLS.DATE,YV>
    GOSUB PROCESS.WORKING.BALANCE
    GOSUB PROCESS.CHARGES
    IF GRACE.SET.FLAG THEN
        IF GRACE.PERIOD THEN
            GOSUB CYCLE.GRACE.PERIOD
            IF GRACE.END.DATE LE FINAL.GRACE.DATE THEN      ;* Grace end date not reach the final date
* CI_10037797 S
* When grace date is extended, then old grace date should be replaced
* by new grace end date . Otherwise the system shall loop as G.FLAG will
* not be reset.
                R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE,U.VM,U.SM> = 'C-':GRACE.END.DATE
                R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT,U.VM,U.SM> = '0'
* CI_10037797 E
            END ELSE
                DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
                DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
                ENTRY.FLAG = TRUE       ;* Raise the entry
            END
        END ELSE    ;* CI_10024192 - S ;* Grace details updated but grace date not found (Remove grace in online)
            DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
            DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
            ENTRY.FLAG = TRUE ;* CI_10024192 - E
        END
    END ELSE
        DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.DATE, U.VM, U.SM>
        DEL R.AZ.SCHEDULES<AZ.SLS.GRACE.OD.AMT, U.VM, U.SM>
        ENTRY.FLAG = TRUE     ;* Raise the entry
    END
    CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)


    RETURN

*
****************
PROCESS.CHARGES:
****************
    PROC.DATE = SCH.DTE
    NO.OF.CHGS = DCOUNT(R.AZ.SCHEDULES<AZ.SLS.CHG.CODE,YV>,SM)
    FOR I = 1 TO NO.OF.CHGS
        CHARGE.AMOUNT = ''    ;* EN_10002295 - S/E - Initialise every time otherwise charge wrongly calculated
        IF R.AZ.SCHEDULES<AZ.SLS.NO.ACCT,YV,I> <> '' THEN
            CONTINUE
        END
        INT.ADJ.ARRAY =''
        CHG.CODE = R.AZ.SCHEDULES<AZ.SLS.CHG.CODE,YV,I>
        CHARGE.AMOUNT<2> = R.AZ.SCHEDULES<AZ.SLS.CHG.AMT,YV,I>
        CHG.LIQ.ACC = R.AZ.SCHEDULES<AZ.SLS.CHG.LIQ.ACCT,YV,I>
        CHARGE.AMOUNT<3> =  R.AZ.SCHEDULES<AZ.SLS.SCHEDULE.BAL,YV>    ;* EN_10002232 - S
* EN_10002295
* The Charge amount is null when the charge define in Schedule Frequency
* Get N amount from ACT.I.AMT field
        IF NOT(CHARGE.AMOUNT<2>) THEN
            TYPE.CHG.CALC.BASE = R.AZ.SCHEDULES<AZ.SLS.CHG.CALC.BASE,YV>
            BEGIN CASE
            CASE TYPE.CHG.CALC.BASE EQ 'INTEREST'
                TYPE.N.AMT = 0
* EN_10002616 S
* If CALC BASE is interest- add Interest adjustment amount also to base amount.
                CALL AZ.GET.N.AMOUNT(AC.ID,R.AZ.SCHEDULES,SCH.DTE,TYPE.N.AMT,1,INT.ADJ.ARRAY,'','','')
                CHARGE.AMOUNT<3> = TYPE.N.AMT + INT.ADJ.ARRAY<3>
* EN_10002616 E

            CASE TYPE.CHG.CALC.BASE EQ 'INSTALLMENT' AND  R.AZ.SCHEDULES<AZ.SLS.TYPE.B,YV>
                CHARGE.AMOUNT<3> = R.AZ.SCHEDULES<AZ.SLS.TYPE.B,YV>
            CASE TYPE.CHG.CALC.BASE EQ 'INSTALLMENT'
                CHARGE.AMOUNT<3> = R.AZ.SCHEDULES<AZ.SLS.TYPE.P,YV>

            CASE TYPE.CHG.CALC.BASE EQ 'ANNUITY'
                TYPE.N.AMT = 0
* EN_10002616 S
* If CALC BASE is Annuity- add Interest adjustment amount also to base amount.
                CALL AZ.GET.N.AMOUNT(AC.ID,R.AZ.SCHEDULES,SCH.DTE,TYPE.N.AMT,1,INT.ADJ.ARRAY,'','','')
                CHARGE.AMOUNT<3> = R.AZ.SCHEDULES<AZ.SLS.TYPE.P,YV> + TYPE.N.AMT + INT.ADJ.ARRAY<3>
* EN_10002616 E
            END CASE
        END
* EN_10002295 - E
        ENTRIES = ''
        CALL AZ.CHARGE.ACCOUNTING(CHG.LIQ.ACC,AC.CCY,CHRG.CATEG,CHG.CODE,CHARGE.AMOUNT,PROC.DATE,ENTRIES)     ;* EN_10002232 E
        IF ENTRIES THEN
            GOSUB CHECK.AVAILABLE.BALANCE
            ENTRIES = ''
        END

    NEXT I
    RETURN


* EN_10002232 - S

RAISE.ACCOUNTING:
*----------------
* 1. If value found in BAL.ENTRIES & PD.ENTRIES then we call the EB.ACCOUNTING for rasing the entries
* 2. If value found in FT.ENTRIES, call the AZ.CREATE.OD.PD.FT for raise the FT entries
* 3. If value found in EXCEP.ACCT, Write a exception file

    ENTRIES = ''
    IF PD.EOD.FLAG THEN
        TYPE = "SAO":FM:"":FM:"UPDATE.ACTIVITY"
    END ELSE
        TYPE = "SNP":FM:"":FM:"UPDATE.ACTIVITY"
    END
    IF BAL.ENTRIES THEN
        ENTRIES = BAL.ENTRIES
    END
    IF PD.ENTRIES THEN
        ENTRIES<-1> = PD.ENTRIES
    END
    IF ENTRIES THEN
        V = AZ.AUDIT.DATE.TIME
        CALL EB.ACCOUNTING('AC',TYPE,ENTRIES,'')
        IF NOT(PD.EOD.FLAG) AND  TEXT THEN
            PD.AZ.FLAG = ''
            FT.ENTRIES<-1> = ENTRIES
        END
    END
    IF FT.ENTRIES THEN
        GOSUB CREATE.FT.ON.HOLD
    END

    IF EXCEP.ACCT THEN
        GOSUB EXCEPTION.MESSAGE
    END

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
* Create a FT on HOLD process

    PROC.DATE = SCH.DTE
    YAMOUNT = 0
    Y.AC.ID<1> = AC.ID
    Y.AC.ID<2> = CHG.LIQ.ACC
    CALL AZ.CREATE.OD.PD.FT(PD.AZ.FLAG,EOD.FLAG,Y.AC.ID,'CH',YAMOUNT,FT.ENTRIES,'',PROC.DATE)

    RETURN
BUILD.PD.ENTRIES:
*---------------
* Update pd related fields

    EOD.FLAG = ''
    PD.NO = 0
    LOOP
        PD.NO += 1
        IN.ENTRIES = ENTRIES<PD.NO>
    WHILE IN.ENTRIES
        IF IN.ENTRIES<1,AC.STE.AMOUNT.LCY> LT 0 THEN
            YAMOUNT = ''      ;* EN_10002652 - S/E initialise the correct variable name
            IF IN.ENTRIES<1,AC.STE.AMOUNT.FCY> THEN
                YAMOUNT<1> = IN.ENTRIES<1,AC.STE.AMOUNT.FCY>
            END ELSE
                YAMOUNT<1> = IN.ENTRIES<1,AC.STE.AMOUNT.LCY>
            END
            CALL AZ.CREATE.OD.PD.FT(PD.AZ.FLAG,EOD.FLAG,AC.ID,'CH',YAMOUNT,IN.ENTRIES,RET.ENTRIES,PROC.DATE)
            IF RET.ENTRIES THEN
                IN.ENTRIES = RET.ENTRIES
            END
        END
        PD.ENTRIES<-1> = IN.ENTRIES
    REPEAT

    RETURN

PROCESS.WORKING.BALANCE:
*-----------------------
* Build the Charge Liquadation account and its balances array

    ALL.CHG.LIQ.ACC = R.AZ.SCHEDULES<AZ.SLS.CHG.LIQ.ACCT,YV>
    LOOP
        REMOVE Y.CHG.LIQ.ACC FROM ALL.CHG.LIQ.ACC SETTING POS
    WHILE Y.CHG.LIQ.ACC:POS
        LIQ.YV = ''
        LOCATE Y.CHG.LIQ.ACC IN LIQ.AC.ARRAY SETTING LIQ.YV ELSE
            WORK.BALANCE = ''
* CI_10042364 S
            CALL  AC.GET.AVAILABLE.AMOUNT(Y.CHG.LIQ.ACC,AC.CCY,'',LIST.ID,ACCOUNT.BALANCE)          ;* CI_10045362 - S/E
            WORK.BALANCE = ACCOUNT.BALANCE<1>
* CI_10042364 E
            LIQ.AC.ARRAY<LIQ.YV> = Y.CHG.LIQ.ACC
            LIQ.AC.BAL.ARRAY<LIQ.YV> = WORK.BALANCE
        END

    REPEAT

    RETURN


* Check the balance found in charge liq account
* 1. Sum of balance in debit entries
* 2. if the balance is greater than debit balance then raise the normal entries
* 3. If the balance is Less than debit balance then create a FT or Exception log
*
CHECK.AVAILABLE.BALANCE:
*-----------------------
    LOCATE CHG.LIQ.ACC IN LIQ.AC.ARRAY SETTING LIQ.YV ELSE
        RETURN
    END
    WORK.BALANCE = LIQ.AC.BAL.ARRAY<LIQ.YV> ;        TOTAL.DEBIT = '' ;        ENT.NO = 0
    LOOP
        ENT.NO += 1
        Y.ENTRIES = RAISE(ENTRIES<ENT.NO>)
    WHILE Y.ENTRIES
        IF Y.ENTRIES<AC.STE.AMOUNT.LCY> LT 0 THEN
            IF Y.ENTRIES<AC.STE.AMOUNT.FCY> THEN
                DEBIT.AMOUNT = Y.ENTRIES<AC.STE.AMOUNT.FCY>
            END ELSE
                DEBIT.AMOUNT = Y.ENTRIES<AC.STE.AMOUNT.LCY>
            END
            TOTAL.DEBIT += DEBIT.AMOUNT
        END
    REPEAT
    IF WORK.BALANCE GE 0 AND WORK.BALANCE GE ABS(TOTAL.DEBIT) THEN
        IF PD.AZ.FLAG EQ 'YES' THEN
            GOSUB BUILD.PD.ENTRIES
        END ELSE
            BAL.ENTRIES<-1> = ENTRIES
        END
        WORK.BALANCE += TOTAL.DEBIT     ;* Total debit field have a negative amount
        GOSUB UPDATE.ACCT.BAL ;* EN_10002493 - S/E
    END ELSE
        GRACE.SET.FLAG = TRUE ;* Insufficient fund / Check grace period
        BEGIN CASE
        CASE PD.AZ.FLAG EQ 'YES'
            GOSUB BUILD.PD.ENTRIES
            WORK.BALANCE = '' ;* Because in PD raise for insufficent balance only
            GOSUB UPDATE.ACCT.BAL       ;* EN_10002493 - S/E
        CASE PD.AZ.FLAG EQ 'NO'
            EXCEP.ACCT<-1> = CHG.LIQ.ACC
            EXCEP.CURRENCY<-1> = Y.ENTRIES<AC.STE.CURRENCY>
            EXCEP.AMOUNT<-1> = ABS(TOTAL.DEBIT)
        CASE 1
            FT.ENTRIES<-1> = ENTRIES
        END CASE
    END
    LIQ.AC.BAL.ARRAY<LIQ.YV> = WORK.BALANCE       ;* Update the Liq account balance array after rasing entries
    RETURN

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


CALL.FATAL.ERROR:
*---------------
    Y.ERR.MSG = ''
    Y.ERR.MSG<1> = 'AZ.PROCESS.C.SCH'
    Y.ERR.MSG<3> = AC.ID
    Y.ERR.MSG<4> = 'APP ID MISSING'
    CALL FATAL.ERROR(Y.ERR.MSG)

    RETURN

EXCEPTION.MESSAGE:
*=================
    EXC.NO = 0
    LOOP
        EXC.NO += 1
        Y.CHG.LIQ.ACC = EXCEP.ACCT<EXC.NO>
    WHILE Y.CHG.LIQ.ACC
        EXCEP.MESSAGE = 'Balance in ':Y.CHG.LIQ.ACC:' insufficient to debit the Charge & Tax of ':EXCEP.CURRENCY<EXC.NO>:' ':EXCEP.AMOUNT<EXC.NO>
        CALL EXCEPTION.LOG("S",
        "AZ.ACCOUNT",
        "AZ.PROCESS.C.SCH",
        "AZ",
        "",
        EXCEP.AMOUNT<EXC.NO>,
        "",
        AC.ID,
        R.AZ.ACCOUNT<AZ.CURR.NO>,
        EXCEP.MESSAGE,
        R.AZ.ACCOUNT<AZ.DEPT.CODE>)

    REPEAT
    RETURN
* EN_10002232 - E

* EN_10002149 - S
CYCLE.SCHEDULE.DATE:
* cycling para calling for C schedule only
    YCHK.WRITE = ''
* AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
    YNEXT.DATE<1> = YNEXT.DATE
    YNEXT.DATE<2> = AC.ID
    CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,CNT,YNEXT.DATE,YCHK.WRITE)
    SCH.FREQUENCY = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[9,5]
    SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
    IF NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE THEN
        YCHK.WRITE = 'Y'
        FOR YI = AZ.TYPE.OF.SCHDLE TO AZ.RES.5
            DEL R.AZ.ACCOUNT<YI,CNT>
        NEXT YI
        CNT -= 1
        CNT.TYP.SCH -= 1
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

    RETURN
* EN_10002149 - E

* EN_10002493 - S
UPDATE.ACCT.BAL:
*--------------
* Update the charge amount and charge liqudation account into AZ.ACCT.BAL record
*
    U.CHG.DATE = LIST.ID
    TR.AMOUNT = '':FM:'':FM:TOTAL.DEBIT:VM:CHG.LIQ.ACC:VM:CHG.CODE    ;*EN_10004148 S/E
    CALL AZ.UPDATE.ACCT.BAL(AC.ID,'',TR.AMOUNT,U.CHG.DATE,'ADD','')
    RETURN

* EN_10002493 - E

UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated during COB for any number of schedule cycling and schedule process.

    CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',AC.ID,R.AZ.ACCOUNT)

    RETURN

************************************************************************
END

