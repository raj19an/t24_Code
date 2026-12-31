* Version 2 12/06/01  GLOBUS Release No. G14.0.00 03/07/03
*-----------------------------------------------------------------------------
* <Rating>-75</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.B.SCH(AC.ID,BSCH.DATE)  ;*EN_10003299 - S/E

************************************************************************
* This routine is run in the start of day . It raises accounting entries for the "B" schedules for all the all in one contracts which are due upto next workng day. It also updates the ACCOUNT.DEBIT.INT correspondingly .
* This routine is also called at end of day during split month end.
* The incoming argument is the Account Number.
************************************************************************

*****************************************************************
*
* Modifications
*
* 11/06/2001 - GB0101718
* Fix the bug in updation of ACCOUNT.DEBIT.INT on B scheduled dates.

* 13/09/2001 - EN_10000036
* Changes made to incorporate split month end concept of accounting .

* 28/01/2002 - CI_10000718
* Update AZ.SCHEDULES.LIST with the next B scheduled date .
* Raise accounting entries to credit Nominated account only if present.
* 03/09/02 - CI_10003467
*            When B schedules falls on holidays F entries are not getting dropped
* 05/11/02 - GLOBUS_CI_10004527
*             Crash in EOD when processing B schedules in holiday
* 10/05/2003 - EN_10001740
*              Check for INPUTTER and DATE.TIME field for
*              Multivalue or Singlevalue
* 22/05/03 - CI_10009363
*            Changes done for processing the ACCOUNT.IDS thru CONTROL.LIST
*
* 15/09/03 - EN_10001970
*            Added 1 new parameter FUNC.TO.DO to the routine AZ.B.SCH.ENT.BUILD
*            done for multi fixed deposit enhancement.
*
* 31/01/04 - EN_10002139
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the AZ.PRODUCT.PARAMETER file
*
* 14/03/04 - EN_10002196
*            Updation of ADI and ACCOUNT.DATE file has been moved to a
*            common routine "AZ.UPDATE.ADI"
*            Obsolete the AZ.SCHEDULE.LIST updation because Cycling the
*            AZ.FREQUENCY schedule and update the AZ.ACCOUNT.
*            Cycling done B type of schedules only
*
* 23/04/07 - EN_10002223 / EN_10002232 & BG_100006700
*            Pass the Drawdown transaction type (DD) in
*            AZ.B.SCH.ENT.BUILD routine for get a drawdown txn code
*            Bug fix for remove the schedule freq. multivalue set
*
* 29/11/04 - BG_100007644
*            Assign the ID.OLD else it throw the error in AZ.CHECK.FIELDS during cob when
*            made a drowdown(B sch) after the first CAP
*
* 12/01/05 - CI_10026256
*            Modification done for creation of Teller Default record
*            Should not updated the New Amount field when create a Teller Default Because the New amount is updated
*
* 21/02/05 - BG_100008118
*            Here update the new amount only when ACCT.SYNC is null. If it is YES, NEW.AMOUNT has been
*            updated in AZ.SCHEDULES.CROSSVAL calling from AZ.ENTRY.PROCESS routine
*
* 21/02/05 - CI_10027573
*            Dont write AZ.ACCOUNT to AZ.ACCOUNT$HIS during schedule cycling.
*            Use  F.WRITE to update the AZ.ACCOUNT record with scheduled frequency date.
*
* 06/03/05 - CI_10027996
*            Stop the schedule rebuilding during cob because it is create a performance problem
*            Revert the changes of BG_100008118 and update the NEW.AMOUNT for all type ACCT.SYNC
*
* 01/06/05 - EN_10002529
*            Enable T24 Non Stop functionality.
*            Should not process the NS contract during COB.
*
* 16/01/06 - EN_10002770
*            Closure of AZ Accounts.
*            ACCT.SYNC of the underlying AZ contract has to be passed as the fourth argument to
*            AZ.UPDATE.TELLER.DEFAULT in the following
*            Fourth parameter <1> containing identifier are LOAN/DEPOSIT
*            Fourth parameter <2> containing the value of ACCT.SYNC of the AZ.PRODUCT.PARAMETER linked to the AZ Contract.
* 31/10/06 - CI_10045180
*            Rating improvement
*
* 20/04/07 - EN_10003299
*            This routine is called from AZ.PRE.PROCESS.SCH job for 'B' schedule processing in AZ loans
*            during COB. Account, AZ contract and AZ schedule records are received along with the 'B' sch
*            date for which 'B' schedule has to be processed. 'B' schedule date is taken from AZ$PRE.B.DATES
*            common variable which gets loaded in AZ.PRE.PROCESS.SCH.LOAD rtn.
*            SAR Ref: SAR-2005-02-10-0002
*
* 06/07/07 - EN_10003402
*            New arguments are added to routine AZ.B.SCH.ENT.BUILD.
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 10/12/09 - BG_100026142
*            EB.CASHFLOW has to be build after loan disbursement.
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 28/10/10 - Defect - 102007 / Task - 102915
*            Reverting changes done in CI_10068470 because B schedule will not
*            be processsed for Fixed deposits.
*
********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_AZ.COMMON
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.DATES
    $INSERT I_F.CURRENCY      ;* GLOBUS_EN_10000036 S/E
    $INSERT I_F.SPF ;*EN_10001740 S/E
    $INSERT I_BATCH.FILES
    $INSERT I_AZ.PRE.PROCESS.SCH.COMMON ;*EN_10003299 - S/E

* Main Para
* ---------

* Get the all in one account details here .
    GOSUB AZ.ACCOUNT.DETAILS
    GOSUB GET.SCHEDULE.DETAILS

    SAVE.ID.OLD = ID.OLD      ;* BG_100007644 - S
    ID.OLD = AC.ID  ;* BG_100007644 - E

* Repeat the same procedure for all the B schedules between the
* period start & period end date .
    IF NOT(EXIT.STAGE) THEN
        * EN_10002196 - S
        * Generate Next Calendar Date, Because SCH Cycling up to Next Calendar date
        COMI = BSCH.DATE:'DAILY'
        CALL CFQ
        YNEXT.DATE = COMI[1,8]
        * EN_10002196 - E
        GOSUB PROCESS.PARA
    END
* CI_10000718 S
* Now update AZ.SCHEDULES.LIST with next B scheduled date.
* To do this call AZ.GET.NEXT.SCH.DATE.

* CI_10000718 E
    ID.NEW = SAVE.ID.OLD      ;* BG_100007644 - S/E
    RETURN

AZ.ACCOUNT.DETAILS:
*-----------------
    CALL F.READ(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,AZ.ERR)
* GLOBUS_EN_10000036 S
    AC.CCY = R.AZ.ACCOUNT<AZ.CURRENCY>
* GLOBUS_EN_10000036 E

    MYPRD = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>
    IF NOT(MYPRD) THEN        ;* EN_10002139 - S
        GOSUB CALL.FATAL.ERROR
        EXIT.STAGE = 1
        RETURN
    END   ;* EN_10002139 - E

    CALC.BASIS = R.AZ.ACCOUNT<AZ.CALCULATION.BASE>
    RED.LIMIT = R.AZ.ACCOUNT<AZ.REDUCE.LIMIT>     ;* CI_10027996 - S/E

APP.DETAILS:
*-----------

* EN_10002139 - S
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',APP.REC,MYPRD,FV.AZ.PRODUCT.PARAMETER,APP.ERR)      ;* record stored in dynamic array
* EN_10002139 - E
    L.D.CHK = APP.REC<AZ.APP.LOAN.DEPOSIT>
    EXIT.STAGE = 0  ;* EN_10002196 - S
    IF L.D.CHK NE "LOAN" THEN
        EXIT.STAGE = 1
        RETURN      ;* EN_10002196 - E
    END
    POST.REST = APP.REC<AZ.APP.POSTING.RESTRICT>
* GB0101718 S
    INT.BASIS = APP.REC<AZ.APP.INT.BASIS>[1,1]
* GB0101718 E

* GLOBUS_EN_10000036 S
    IF INT.BASIS = '' THEN
        INT.BASIS = 'INTEREST.DAY.BASIS'
        CALL UPD.CCY(AC.CCY,INT.BASIS)
    END
    CALL AZ.GET.REGION(AZ$REGION)       ;* This is called to get local region.
    ACCT.SYNC = APP.REC<AZ.APP.ACCT.SYNC>         ;* CI_10026256 - S/E
    RETURN

* GLOBUS_EN_10000036 E
GET.SCHEDULE.DETAILS:
*-------------------

    CALL F.READ(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,YSERR)
    RETURN

*************************************************************************
PROCESS.PARA:
*************************************************************************

    LOCATE BSCH.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> SETTING SCH.YV THEN       ;*EN_10002196 S/E    ;*EN_10003299 - S/E

        TYPE.I.AMT = ''       ;* GLOBUS_EN_10000036 S/E
        TOT.TAX = ''

        IF R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.YV> THEN
            GOSUB PROCESS.B.SCH.ENTRY

            IF CALC.BASIS NE 'PRINCIPAL' THEN
                GOSUB UPDATE.ADI
            END
        END

    END

    RETURN

*************************************************************************
* THE BELOW PARA RAISED ENTRIES WHEN THE B SCHEDULE FALLS DUE          *
************************************************************************

PROCESS.B.SCH.ENTRY:
**********************
    B.SCH.AMT = R.AZ.SCHEDULES<AZ.SLS.TYPE.B,SCH.YV>
    NOM.ACC = R.AZ.ACCOUNT<AZ.NOMINATED.ACCOUNT>
    MYAMT = B.SCH.AMT
    DR.ACC = AC.ID
    CR.ACC = NOM.ACC
    TXN.DATE = BSCH.DATE      ;*EN_10003299 - S/E
* CI_10000718 S
    IF NOM.ACC THEN
        CALL AZ.B.SCH.ENT.BUILD(MYAMT,CR.ACC,DR.ACC,TXN.DATE,AC.ID,'','DD','','','','')   ;* EN_10001970 / BG_100006700 - Added a parameter // Pass a value 'DD' in transaction code type
    END ELSE        ;* CI_10026256 - S
        *EN_10002770S
        U.PARAMETER=''
        U.PARAMETER<1>=L.D.CHK
        U.PARAMETER<2>=APP.REC<AZ.APP.ACCT.SYNC>
        CALL AZ.UPDATE.TELLER.DEFAULT(R.AZ.ACCOUNT<AZ.CUSTOMER>,AC.ID,R.AZ.ACCOUNT<AZ.CURRENCY>,U.PARAMETER,'B','D',MYAMT,TXN.DATE,'')      ;* CI_10026256 - E // Calling new routine for create a TT default
        *EN_10002770E
    END
* CI_10000718 E
    IF NOM.ACC OR NOT(ACCT.SYNC) THEN   ;* CI_10026256 - S/E ;* BG_100008118 - S/E ;* CI_10027996 - S/E
        R.AZ.SCHEDULES<AZ.SLS.NEW.AMOUNT,-1> = MYAMT
        R.AZ.SCHEDULES<AZ.SLS.VALUE.DATE,-1> = BSCH.DATE    ;*EN_10003299 - S/E
    END   ;* CI_10026256 - S/E ;* BG_100008118 - S/E
* ACC UPD
    TOT.B.SCH = R.AZ.SCHEDULES<AZ.SLS.TYPE.B>
    B.SCH.CNT = DCOUNT(TOT.B.SCH,VM)
    FOR B.CNT = 1 TO B.SCH.CNT
        IF NOT(R.AZ.SCHEDULES<AZ.SLS.TYPE.B,B.CNT>) THEN
            CONTINUE
        END
        LAST.B.DATE = R.AZ.SCHEDULES<AZ.SLS.DATE,B.CNT>
    NEXT B.CNT
    IF LAST.B.DATE EQ BSCH.DATE THEN    ;*EN_10003299 - S/E
        IF NOM.ACC OR NOT(ACCT.SYNC) THEN         ;* CI_10026256 - S/E ;* BG_100008118 - S/E ;* CI_10027996 - S
            IF RED.LIMIT NE 'NO' THEN
                R.AZ.ACCOUNT<AZ.FINAL.DD.IND> = 'Y'
            END     ;* CI_10027996 - E
            CALL F.WRITE(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT)
            *        CALL F.READ(FN.ACCOUNT,AC.ID,R.ACC,FV.ACCOUNT,AC.ERR) ;* EN_10002196 - S
            CALL F.READU(FN.ACCOUNT,AC.ID,R.ACC,FV.ACCOUNT,AC.ERR,'') ;* EN_10002196 - E
            R.ACC<AC.POSTING.RESTRICT> = POST.REST
            CALL F.WRITE(FN.ACCOUNT,AC.ID,R.ACC)
        END         ;* CI_10026256 - S/E ;* BG_100008118 - S/E
    END
* ACC.UPD END

* EN_10002196 - S
* Update the cycle schedules date
    CNT.TYP.SCH = DCOUNT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>,VM)
    FOR CNT = 1 TO CNT.TYP.SCH
        IF R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,CNT> NE 'B' THEN CONTINUE
        GOSUB CYCLE.SCHEDULE.DATE
    NEXT CNT
* EN_10002196 - E
    CALL AZ.UPDATE.CASHFLOW.DATA(AC.ID,"SAO",R.AZ.ACCOUNT,R.AZ.SCHEDULES,'',BSCH.DATE)
    CALL F.WRITE(FN.AZ.SCHEDULES,AC.ID,R.AZ.SCHEDULES)
    RETURN
**********************************************************************
* UPDATING AC.CAPITALISATION AFTER CHECKING IF THERE IS I SCHEDULE
**********************************************************************

UPDATE.ADI:
*---------
*EN_10002196 S
    IF R.AZ.ACCOUNT<AZ.PENAL.RATE> THEN
        P.RATE = R.AZ.ACCOUNT<AZ.PENAL.RATE>
    END ELSE
        P.RATE = 0
    END
    CALL AZ.UPDATE.ADI(AC.ID,BSCH.DATE,R.AZ.SCHEDULES,P.RATE)         ;*EN_10002196 E    ;*EN_10003299 - S/E
    RETURN

* EN_10002139 - S
CALL.FATAL.ERROR:
    Y.ERR.MSG = ''
    Y.ERR.MSG<1> = 'AZ.PROCESS.B.SCH'
    Y.ERR.MSG<3> = AC.ID
    Y.ERR.MSG<4> = 'APP ID MISSING'
    CALL FATAL.ERROR(Y.ERR.MSG)

    RETURN
* EN_10002139 - E

* EN_10002196 - S
CYCLE.SCHEDULE.DATE:
*-------------------
* cycling para calling for B schedule only

    YCHK.WRITE = ''
* AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
    YNEXT.DATE<1> = YNEXT.DATE
    YNEXT.DATE<2> = AC.ID
    CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,CNT,YNEXT.DATE,YCHK.WRITE)         ;* Schedule cycling routine
    SCH.FREQUENCY = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[9,5]
    SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
    IF NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE THEN   ;* Schedule Completed
        YCHK.WRITE = 'Y'      ;* changing the schedules
        FOR YI = AZ.TYPE.OF.SCHDLE TO AZ.RES.5    ;* EN_10002232 // remove the completed schedule frequencey
            DEL R.AZ.ACCOUNT<YI,CNT>
        NEXT YI
        CNT -= 1
        CNT.TYP.SCH -= 1
    END
    IF YCHK.WRITE THEN        ;* Schedule has been Changed
        GOSUB UPD.AZ.LIVE.HIS
    END
    RETURN


UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated only once during COB for any number of schedule cycling. When any schedule is cycled,
*the original AZ.ACCOUNT record is moved to $HIS file and AZ.INTEREST.WORK file is updated for the AZ account
*ID as COB-AZ.ID only once. Any other cycling of any schedule will not move AZ record to $HIS in the same COB.
*In AZ.PURGE.LIST.FILES job, AZ.INTEREST.WORK file for COB-AZ.ID would be cleared.

    INT.WORK.ID = 'COB-':AC.ID
    CALL F.READ(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK,FV.AZ.INTEREST.WORK,INT.ERR)
    IF R.INT.WORK THEN
        CALL F.WRITE(FN.AZ.ACCOUNT,AC.ID,R.AZ.ACCOUNT)
    END ELSE
        CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',AC.ID,R.AZ.ACCOUNT)
        R.INT.WORK<1> = TODAY
        CALL F.WRITE(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK)
    END

    RETURN

    END
