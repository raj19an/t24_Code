* Version 5 20/06/01  GLOBUS Release No. G15.0.04 29/11/04
*-----------------------------------------------------------------------------
* <Rating>-199</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE IC.COB(GROUP.ACCOUNT.ID)
*
** This routine will perform IC processing for a single account
*
* 20/06/05 - EN_10002577
*            ADD generic charges processing
*            make sure ACCR.ACCT.XX records are removed
*            Default fqu fields in ACCT.CAPITALISATION
* 29/06/05 - BG_100009011
*            generic charge account level cap checks lt not le
*
* 04/07/05 - CI_10031856
*            IC accrual not happening after COB. This was due to wrong values
*            assigned to YCALC which whose 6th character determines whether
*            ACCRUAL has to happen or not.
* 18/07/05 - CI_10032399
*            acct interim cap is not checking position for mv field for cap type
* 19/07/05 - CI_10032453
*            re check the account based ic.charge date as it culd have been recycled already
*            in the same cob, make the check for ic charge cap date = the processing date
* 21/07/05 - CI_10032574
*            check the SOD flag for account capitalisation
*
* 26/07/05 - CI_10032733
*            Read the correct IC.CHARGE record during capitalisation of ACCOUNT.CLOSURE
*            Reg:TTS0501907
*
* 18/12/05 - CI_10037431
*            Only set include charges from account accrual if at end of month
*
* 30/03/06 - CI_100400202
*            Write group accrual details with correct record variable R.GAD
*
* 08/05/06 - EN_10002914
*            don't process AA accounts, should never get here as no group.account record
*            but just in case
*
* 03/01/07 - BG_100012692
*            When we attach more than one IC.CHARGE.PRODUCT to an IC.CHARGE, only the first
*            product's charge get posted and its frequency cycled, but not for the others.
*            Fix done to resolve this.
*
* 25/02/07 - BG_100013093
*            Renamed AA.PRODUCT.ID to ARRANGEMENT.ID
*
* 23/05/07 - EN_10003366
*            Rewrite of SA.PREMIUM.INTEREST.SELECT.
*
* 22/06/05 - BG_100014374
*            Bug fixes for rewrite of SA.PREMIUM.INTEREST.SELECT.
*
* 07/11/07 = CI_1005283
*            Don't update DATE.ACCT.CAP as INT.CHARGE.ENTER does this
*            For generic charges closure only caitalise if the charges have not yet been posted.
*            For premium interest closure check the CAP.INTEREST and don't calculate if it is set to NO
*
* 20/02/08 - CI_10053769
*            Corr at cap date does not work
*
* 05/03/08 - BG_100017468
*            make sure company of account is loaded
*
* 21/08/08 - BG_100019397
*            NEXT.CAP.DATE is not updated correctly if there are different cap dates
*            for the different interest.
*
* 16/02/09 - CI_10060540
*            lock the account record to save a disk access, the account will be locked anyway, and
*            if not BJC will release the lock at the end of the transaction
*
* 16/03/09 - EN_10004020
*            JPMC delayed interest SAR-2008-03-05-0001
*
* 04/06/09 - CI_10063405
*            Closure problems when ic charge cap due, also block accrual
*
* 16/11/09 - CI_10067567
*            Release the account record NB: f.readu will not do the release unlesss the record has not been written
* 28/08/10 - Task - 71627
*            Introducing the new field WAIVE.CHARGE in multivalue set to waive
*            specific product. Hence checking the each product is waived or not before
*            calling the GEN.CHG.CAPITALISATION in CAPITALISE.ACCOUNT.CLOSURE and ACCT.IC.CHARGE.CAP para
**************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_IC.COB.COMMON
    $INSERT I_AC.PENDING.COMMON
    $INSERT I_F.ACCOUNT
    $INSERT I_F.IC.COB.MAIN
    $INSERT I_F.IC.COB.DETAIL
    $INSERT I_F.TABLE.CAPITALIS.CORR
    $INSERT I_F.COMPANY
    $INSERT I_F.DATES
    $INSERT I_F.ACCT.INTERIM.CAP
    $INSERT I_F.ACCT.INTERIM.CHG
    $INSERT I_F.ACCT.CAPITALISATION
    $INSERT I_F.ACCT.GROUP.CONDITION
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.ACCOUNT.ACCRUAL
    $INSERT I_F.ACCOUNT.CLOSURE
    $INSERT I_F.REBUILD.TRAN.CHARGES
    $INSERT I_F.GROUP.ACCRUAL.PARAM
    $INSERT I_F.GROUP.ACCRUAL.DETAIL
    $INSERT I_F.IC.CHARGE

****************************************************************************************

    GOSUB INITIALISE

    IF NOT(ER) THEN
        GOSUB IC.PROCESSING
    END

    CALL F.RELEASE(FN.ACCOUNT,ACCT.ID,F.ACCOUNT)  ;* will only release if record not written

    RETURN

***************************************************************************************
INITIALISE:
***********

    CACHE.OFF = ""
    ACCT.GROUP = GROUP.ACCOUNT.ID['*',1,1]
    ACCT.ID  = GROUP.ACCOUNT.ID['*',2,1]
    ACCT.CAT  = GROUP.ACCOUNT.ID['*',3,1]
    ACCT.CCY  = GROUP.ACCOUNT.ID['*',4,1]
    ACCT.CLOSING  = GROUP.ACCOUNT.ID['*',5,1]
    ACCT.CAP.DATE  = GROUP.ACCOUNT.ID['*',6,1]
    ACCT.IC.CHG.DATE = GROUP.ACCOUNT.ID['*',7,1]
    GROUP.CCY = ACCT.GROUP:".":ACCT.CCY
    IF NOT(IC.COB.EOD) THEN
        ACCT.CLOSING = ""     ;* Don't bother in SOD
    END

    ACCT.CLOSURE = ""         ;* Set when account closure record found
    CORR.AT.CAP = ""
    IF R.IC.COB.MAIN<ICM.CORR.AT.CAP.DATE> THEN   ;* Thought this was separate from pending stuff
        LOCATE ACCT.GROUP:ACCT.CCY IN R.IC.COB.MAIN<ICM.CORR.AT.CAP.DATE,1> SETTING CORR.AT.CAP ELSE
            CORR.AT.CAP = ""
        END
    END

    PERIOD.END = IC.PERIOD.END          ;* can't use real period end if running in SOD

    YCH = 1 ; YCR = 2 ; YCR2 = 3 ; YDR = 4 ; YDR2 = 5


    IF ICD.RECS(1) = "" THEN  ;* load up common
        DIM ICD.RECS(ICD.DAYS)
        FOR I = 1 TO ICD.DAYS
            ICD.KEY = IC.PERIOD.START:".":ICD.DATES<I>
            CALL CACHE.READ("F.IC.COB.DETAIL",ICD.KEY,R.IC.COB.DETAIL,ER)
            IF NOT(ER) THEN
                ICD.RECS(I) = R.IC.COB.DETAIL
            END
        NEXT I
    END

    IF R.IC.COB.MAIN = "" THEN
        CALL CACHE.READ("F.IC.COB.MAIN",ICD.DATES<1>,R.IC.COB.MAIN,ER)
        AA.ID = R.COMPANY(EB.COM.FINANCIAL.COM)
        CALL CACHE.READ("F.ACCOUNT.ACCRUAL",AA.ID,R.ACCOUNT.ACCRUAL,ER)
        LOCAL2=R.ACCOUNT.ACCRUAL<AC.ACR.CONVERT.FCY.TAX>
        IF LOCAL2='' THEN
            LOCAL2='N'
        END
        LAST.DAY.INCLUSIVE = (R.ACCOUNT.ACCRUAL<AC.ACR.LAST.DAY.INCLUSIVE>#'NO')
        IF LAST.DAY.INCLUSIVE THEN
            ICD.CAP.DATES = ICD.DATES
        END ELSE
            FOR I = 1 TO ICD.DAYS
                CAP.DATE = ICD.DATES<I>
                CALL CDT('',CAP.DATE,'-01C')
                ICD.CAP.DATES<I> = CAP.DATE
            NEXT I
        END

        APP.ID = 'AC' ; CALL.TYPE = 1 ; RETURN.CODE = '' ; ERROR.MESSAGE = ''
        MVMT.TYPE = '' ; CCY.MKT = '' ; DEFAULT.MKT = ''
        *
        CALL FIND.CCY.MKT(APP.ID,CALL.TYPE,MVMT.TYPE,CCY.MKT,DEFAULT.MKT,RETURN.CODE,ERROR.MESSAGE)
    END
    INCLUDE.CHARGES = ""
    IF IC.END.OF.MONTH THEN
        INCLUDE.CHARGES = R.ACCOUNT.ACCRUAL<AC.ACR.INCLUDE.CHARGES>[1,1]
    END
*
    CALL F.READU("F.ACCOUNT",ACCT.ID,R.ACCOUNT,F.ACCOUNT,ER,"")       ;* lock it here to save I/O BJC will clear the lock when the transaction commits
    IF R.ACCOUNT<AC.ARRANGEMENT.ID> THEN          ;* don't process AA accounts, should never get here as no group.account record
        ER = 1
    END ELSE
        AC.COMP = R.ACCOUNT<AC.CO.CODE>
        IF AC.COMP NE ID.COMPANY THEN
            CALL LOAD.COMPANY(AC.COMP)
        END
    END

    AC.PENDING.KEYS = ""      ;* intialise common array of new ac.pending keys could come from gen chg or ic cap


    RETURN

*************************************************************************************
IC.PROCESSING:      * Correction - charges - capitalisation - accrual
**************

    GOSUB IC.CLOSURE          ;* Check for account closure

    GOSUB AC.PENDING          ;* Process pending to post for period

    FOR I = 1 TO ICD.DAYS     ;* for each calendar day from start of COB to period end

        R.IC.COB.DETAIL = ICD.RECS(I)

        GOSUB REBUILD.TRAN.CHARGES

        GOSUB IC.CORRECTION   ;* i.e. table capitalis corr processing

        GOSUB IC.CHARGES

        GOSUB IC.CAPITALISATION

    NEXT I

    GOSUB IC.ACCRUAL          ;* Only once

    GOSUB IC.CHECK.CLOSED     ;* check that closing acct has no balances etc

    IF NOT(ACCT.CLOSURE) THEN ;* Process premium interest
        GOSUB PREMIUM.INTEREST
    END

    IF AC.PENDING.KEYS THEN   ;* new ac pending records to process for this account
        CALL EOD.UPD.AC.PENDING(ACCT.ID)
    END

    RETURN

*************************************************************************************
IC.CLOSURE:
***********

    IF ACCT.CLOSING THEN      ;* posting restrict set
        GOSUB CLOSURE
    END

    RETURN

************************************************************************************
CLOSURE:
********

    CALL F.READ(FN.ACCOUNT.CLOSURE,ACCT.ID,R.ACL,F.ACCOUNT.CLOSURE,ER)          ;* closure record
    IF NOT(ER) THEN
        ACCT.CLOSURE = 1
        IF R.ACL<AC.ACL.CLOSE.ONLINE> NE "Y" THEN ;* Not set for online closure
            GOSUB CHECK.CLOSURE
        END
    END

    RETURN

************************************************************************************
CHECK.CLOSURE:      * Actions below normally only take place once unless CAP intest is set to YES rather than  ONCE
**************

    IF R.ACL<AC.ACL.CLO.CHARGE.POSTED> NE "YES" AND R.ACL<AC.ACL.CHARGEABLE.AMT> NE '' THEN         ;* Charges not calculated
        IF R.ACCOUNT.PARAMETER<AC.PAR.GENERIC.CHARGES> = "Y" THEN
            GOSUB CAPITALISE.ACCOUNT.CLOSURE
        END
        CALL EOD.CLOSING.CHARGES(ACCT.ID)         ;* post charges
    END
    IF R.ACL<AC.ACL.CAP.INTEREST> NE "NO" THEN    ;* Process premium interest on accounts closing
        GOSUB CLOSURE.PREMIUM.INTEREST
    END

    RETURN

*************************************************************************************
CAPITALISE.ACCOUNT.CLOSURE:   * account set for closure and generic charges present
***************************

    ACCT.CAPITAL.DATE = R.ACL<AC.ACL.CAPITAL.DATE>
    IF ACCT.CAPITAL.DATE GE TODAY AND ACCT.CAPITAL.DATE LT R.DATES(EB.DAT.NEXT.WORKING.DAY) THEN
        R.IC.CHARGE = ""
        IF ACCT.IC.CHG.DATE THEN
            IC.CHARGE.ID = R.ACCOUNT<AC.IC.CHARGE.ID>
            CALL F.READ(FN.IC.CHARGE,IC.CHARGE.ID,R.IC.CHARGE,F.IC.CHARGE,ER)
        END ELSE
            IC.CHARGE.ID = "G-":ACCT.GROUP:"-":ACCT.CCY
            CALL CACHE.READ("F.IC.CHARGE",IC.CHARGE.ID,R.IC.CHARGE,ER)
            IF ER THEN
                IC.CHARGE.ID = "G-":ACCT.GROUP
                CALL CACHE.READ("F.IC.CHARGE",IC.CHARGE.ID,R.IC.CHARGE,ER)
            END
        END
        IF R.IC.CHARGE THEN
            GOSUB GEN.CHG.CAPT.CLOSURE
        END
    END

    RETURN
*********************
GEN.CHG.CAPT.CLOSURE:
*********************
* account set for closure and generic charges present then get the products from ic.charge
* record which are not waived and do the account capitalisation.
    NO.OF.CHG = DCOUNT(R.IC.CHARGE<IC.CHG.IC.CHG.PRODUCT>,VM)
    CALL CDT('',ACCT.CAPITAL.DATE,'-1C')  ;*CI_10021122 S/E
    FOR CHG.CNT = 1 TO NO.OF.CHG
        IF R.IC.CHARGE<IC.CHG.WAIVE.CHARGE,CHG.CNT> NE 'YES' THEN
            CHG.PRODUCT = R.IC.CHARGE<IC.CHG.IC.CHG.PRODUCT,CHG.CNT>
            PERIOD.FROM = ""
            CALL GEN.CHG.CAPITALISATION(ACCT.ID, IC.CHARGE.ID, CHG.PRODUCT, PERIOD.FROM, ACCT.CAPITAL.DATE)
        END
    NEXT CHG.CNT
    RETURN
*************************************************************************
*** <region name= CLOSURE.PREMIUM.INTEREST>
CLOSURE.PREMIUM.INTEREST:
*** <desc>Process premium interest on accounts closing </desc>

    ID.ACCT.GROUP.CONDITION = ACCT.GROUP : ACCT.CCY
    R.ACCT.GROUP.CONDITION = ""
    YERR = ""
    CALL CACHE.READ(FN.ACCT.GROUP.CONDITION, ID.ACCT.GROUP.CONDITION, R.ACCT.GROUP.CONDITION, YERR)

    ACCT.GROUP.ID.PREMIUM.LIST = RAISE(R.ACCT.GROUP.CONDITION<ACCT.GRP.PREMIUM.TYPE>)

* Set up ACCT.GROUP.CONDITION SAVINGS.PREMIUM list
    GOSUB ACCT.GROUP.PREMIUM.LIST

    ACCOUNT.ID.PREMIUM.LIST = RAISE(R.ACCOUNT<AC.PREMIUM.TYPE>)

* Set up ACCOUNT SAVINGS.PREMIUM list
    GOSUB ACCOUNT.PREMIUM.LIST

    CALL PREMIUM.PROCESSING(ACCT.GROUP.R.PREMIUM.LIST, ACCT.GROUP.ID.PREMIUM.LIST, ACCOUNT.R.PREMIUM.LIST, ACCOUNT.ID.PREMIUM.LIST, R.ACCOUNT, ACCT.ID, "Y", "CLOSURE", "", "", "N", "")

    RETURN

*** </region>

*************************************************************************************
REBUILD.TRAN.CHARGES:         * check for TXN Charges rebuild
*********************

    IF R.IC.COB.DETAIL<ICD.TXN.CHG.BUILD> THEN
        CALL CACHE.READ("F.REBUILD.TRAN.CHARGES","SYSTEM",R.TXN,ER)
        IF R.TXN THEN         ;* we have a rebuild
            GOSUB REBUILD.TRAN
        END
    END

    RETURN

*************************************************************************************
REBUILD.TRAN:
*************

    PROCESS.ACC = ""
    IF R.TXN<IC.RETC.ALL.ACCOUNTS> THEN
        PROCESS.ACC = 1
    END ELSE
        IF R.TXN<IC.RETC.GROUP> THEN
            LOCATE ACCT.GROUP IN R.TXN<IC.RETC.GROUP,1> SETTING PROCESS.ACC ELSE
                PROCESS.ACC = ""
            END
        END
        IF PROCESS.ACC = "" AND R.TXN<IC.RETC.ACCOUNT> THEN
            LOCATE ACCT.ID IN R.TXN<IC.RETC.ACCOUNT,1> SETTING PROCESS.ACC ELSE
                PROCESS.ACC = ""
            END
        END
    END
    IF PROCESS.ACC THEN
        CALL DAILY.CHARGES.EOD(ACCT.ID:"*1")      ;* set with rebuild flag
    END

    RETURN

*************************************************************************************
IC.CORRECTION:      * Correction processing, back values handled seperately
**************

    CORRECTING.INTEREST = ""
    IF R.IC.COB.DETAIL<ICD.CORRECTION> THEN
        CALL CACHE.READ("F.TABLE.CAPITALIS.CORR",ICD.DATES<I>,R.CORR,ER)
        IF R.CORR THEN        ;* Correction processing today
            GOSUB CORRECTION
        END
    END

    RETURN

***********************************************************************************
CORRECTION:
***********

    CORR.DATE = ""
    IF R.CORR<IC.TCC.ALL.ACCOUNTS.SINCE> THEN
        CORR.DATE = R.CORR<IC.TCC.ALL.ACCOUNTS.SINCE>
    END ELSE
        IF R.CORR<IC.TCC.GROUP> THEN
            LOCATE ACCT.GROUP IN R.CORR<IC.TCC.GROUP,1> SETTING POS THEN
                CORR.DATE = R.CORR<IC.TCC.GROUP.SINCE,POS>
            END
        END
        IF R.CORR<IC.TCC.ACCOUNT> THEN
            LOCATE ACCT.ID IN R.CORR<IC.TCC.ACCOUNT,1> SETTING POS THEN
                CORR.DATE = R.CORR<IC.TCC.ACCOUNT.SINCE,POS>          ;* May need to compare with group but don't think so
            END
        END
    END
    IF CORR.DATE THEN         ;* could be reset by back value on account record
        IF CORR.AT.CAP THEN
            CORRECTING.INTEREST =  "YES"          ;* picked up in capitalisation section
        END ELSE
            CALL IC.CORRECTION(ACCT.ID,ICD.DATES<I>,CORR.DATE)
        END
    END

    RETURN

*************************************************************************************
AC.PENDING:
***********

    IF R.ACCOUNT<AC.PENDING.ID> THEN
        NO.PND = DCOUNT(R.ACCOUNT<AC.PENDING.ID>,VM)
        FOR PND = 1 TO NO.PND ;* check for posting and exit if one is due, xfer job will pick up all due items
            PND.DATE = FIELD(R.ACCOUNT<AC.PENDING.ID,PND>,"-",2)
            IF PND.DATE LE IC.PERIOD.END OR ACCT.CLOSING THEN         ;* posting due
                CALL EOD.XFER.AC.PENDING(ACCT.ID)
                EXIT          ;* only need to do it once
            END
        NEXT PND
    END

    RETURN


*************************************************************************************
IC.CHARGES:         * check for charges processing
***********

    IF ACCT.CLOSURE THEN      ;* eod closing charges will handle this
        RETURN
    END

    IF R.IC.COB.DETAIL<ICD.CHARGES> = "YES" THEN  ;* All Charges
        CAP.DATE = ICD.DATES<I> ; YCALC = "YNNNNS"
        GOSUB CALL.IC.CAP
    END

    IF IC.COB.EOD THEN
        GOSUB GENERIC.CHARGES
    END

    RETURN

**************************************************************************************
GENERIC.CHARGES:
****************

    GOSUB INTERIM.CHG

    IF ACCT.IC.CHG.DATE THEN  ;* account linked directly to ic.charge
        IF ACCT.IC.CHG.DATE LE IC.PERIOD.END THEN ;* account due for processing at begining of COB
            ACCT.IC.CHG.DATE = R.ACCOUNT<AC.IC.NEXT.CAP.DATE>         ;* could have been cycled
            IF ACCT.IC.CHG.DATE LE IC.PERIOD.END THEN       ;* account really due for processing
                GOSUB ACCT.IC.CHARGE.CAP
            END
        END
    END ELSE
        GOSUB GROUP.IC.CHARGE.CAP
    END

    RETURN

************************************************************************************
ACCT.IC.CHARGE.CAP: * IC Charge linked to account
*******************

    IC.CHARGE.ID = R.ACCOUNT<AC.IC.CHARGE.ID>
    CALL F.READ(FN.IC.CHARGE,IC.CHARGE.ID,R.IC.CHARGE,F.IC.CHARGE,ER)
    IF R.IC.CHARGE<IC.CHG.WAIVE.ALL> NE "YES" THEN
        NO.PRODS = DCOUNT(R.IC.CHARGE<IC.CHG.IC.CHG.PRODUCT>,VM)
        FOR CHG.CNT = 1 TO NO.PRODS
            * check for any prod waived or not. if not process account capitaliastion.
            IF R.IC.CHARGE<IC.CHG.WAIVE.CHARGE,CHG.CNT> NE 'YES' THEN
                IF R.IC.CHARGE<IC.CHG.CHRG.FREQUENCY,CHG.CNT>[1,8] EQ ICD.DATES<I> THEN   ;* due for cap
                    IC.PRODUCT = R.IC.CHARGE<IC.CHG.IC.CHG.PRODUCT,CHG.CNT>
                    IC.END.DATE = ICD.DATES<I>        ;* Cap up to processing date
                    IC.START.DATE = ""
                    CALL GEN.CHG.CAPITALISATION(ACCT.ID,IC.CHARGE.ID,IC.PRODUCT,IC.START.DATE,IC.END.DATE)
                END
            END
        NEXT CHG.CNT
    END

    RETURN

***********************************************************************************
    GROUP.IC.CHARGE.CAP:* ic charge linked to group
********************

    IC.GROUP.CCY = "G-":ACCT.GROUP:"-":ACCT.CCY
    LOCATE IC.GROUP.CCY IN R.IC.COB.DETAIL<ICD.IC.CHARGE,1> SETTING POS THEN    ;* matches group ccy
        GOSUB GENERIC.CHARGE.CAP
    END ELSE
        IC.GROUP = "G-":ACCT.GROUP
        LOCATE IC.GROUP IN R.IC.COB.DETAIL<ICD.IC.CHARGE,1> SETTING POS THEN    ;* Group matches
            GOSUB GENERIC.CHARGE.CAP
        END
    END

    RETURN

*************************************************************************************
INTERIM.CHG:
************

    INTERIM.CHG = ""
    INT.DATE = R.IC.COB.DETAIL<ICD.ACCT.INTERIM.CHG>
    IF INT.DATE THEN
        CALL CACHE.READ("F.ACCT.INTERIM.CHG",INT.DATE, R.INT,ER)
        IF R.INT THEN
            LOCATE ACCT.ID IN R.INT<AC.INCHG.ACCOUNT.NUMBER,1> SETTING POS THEN ;* set ycalc here
                IC.START.DATE = "" ; IC.END.DATE = INT.DATE
                IC.CHARGE.ID = R.INT<AC.INCHG.IC.CHARGE.CODE,POS>
                NO.PRODS = DCOUNT(R.INT<AC.INCHG.CHG.PRODUCTS,POS>,SM)
                FOR X = 1 TO NO.PRODS
                    IC.PRODUCT = R.INT<AC.INCHG.CHG.PRODUCTS,POS,X>
                    CALL GEN.CHG.CAPITALISATION(ACCT.ID,IC.CHARGE.ID,IC.PRODUCT,IC.START.DATE,IC.END.DATE)
                NEXT X
            END
        END
    END

    RETURN

**************************************************************************************
GENERIC.CHARGE.CAP:
*******************

    IC.CHARGE.ID = R.IC.COB.DETAIL<ICD.IC.CHARGE,POS>
    IC.START.DATE = "" ; IC.END.DATE = ICD.DATES<I>

    NO.PRODS = DCOUNT(R.IC.COB.DETAIL<ICD.IC.PRODUCT,POS>,SM)
    FOR X = 1 TO NO.PRODS
        IC.PRODUCT = R.IC.COB.DETAIL<ICD.IC.PRODUCT,POS,X>
        CALL GEN.CHG.CAPITALISATION(ACCT.ID,IC.CHARGE.ID,IC.PRODUCT,IC.START.DATE,IC.END.DATE)
    NEXT X

    RETURN

************************************************************************************
IC.CAPITALISATION:
******************


    CAP.DATE = ""   ; YCALC = "NNNNNS"  ;* then capitalisation

* Interim cap, acct cap then group cap

    IF R.IC.COB.DETAIL<ICD.ACCT.INTERIM.CAP> AND IC.COB.EOD THEN
        GOSUB INTERIM.CAP
    END

    IF CAP.DATE = "" AND ACCT.CAP.DATE THEN       ;* ACAP record present
        GOSUB ACCT.CAP
    END ELSE        ;* try the group
        IF CAP.DATE = "" THEN
            GOSUB GROUP.CAP
        END
    END


    IF YCALC NE "NNNNNS" AND CAP.DATE THEN        ;* interest capitalisation
        IF R.ACCOUNT<AC.CAP.BACK.VALUE> AND CORR.AT.CAP THEN          ;* we have a back value to correct
            CORRECTING.INTEREST = 1
            CORR.DATE = R.ACCOUNT<AC.CAP.BACK.VALUE>
        END

        IF CORRECTING.INTEREST THEN     ;* Run as a correction first for the previous periods
            CALL IC.CORRECTION(ACCT.ID,CAP.DATE,CORR.DATE)
        END
        GOSUB CALL.IC.CAP
    END

    RETURN

*************************************************************************************
INTERIM.CAP:
************

    INT.DATE = R.IC.COB.DETAIL<ICD.ACCT.INTERIM.CAP>
    CALL CACHE.READ("F.ACCT.INTERIM.CAP",INT.DATE, R.INT,ER)
    IF R.INT THEN
        LOCATE ACCT.ID IN R.INT<IC.INCAP.ACCOUNT.NUMBER,1> SETTING POS THEN     ;* set ycalc here
            CAP.DATE = INT.DATE
            IF R.INT<IC.INCAP.CR.CAPITALIS,POS> = "Y" THEN
                YCALC[YCR,1] = "Y"
            END
            IF R.INT<IC.INCAP.CR2.CAPITALIS,POS> = "Y" THEN
                YCALC[YCR2,1] = "Y"
            END
            IF R.INT<IC.INCAP.DR.CAPITALIS,POS> = "Y" THEN
                YCALC[YDR,1] = "Y"
            END
            IF R.INT<IC.INCAP.DR2.CAPITALIS,POS> = "Y" THEN
                YCALC[YDR2,1] = "Y"
            END
        END
    END

    RETURN

************************************************************************************
ACCT.CAP:
*********

    IF ACCT.CAP.DATE AND ACCT.CAP.DATE = ICD.DATES<I> THEN  ;* Due for acct cap
        CAP.DATE = ACCT.CAP.DATE
        CALL F.READU("F.ACCT.CAPITALISATION",ACCT.ID,R.ACAP,F.ACCT.CAPITALISATION,ER,"")  ;* lock
        IF R.ACAP THEN
            YWRITE = "" ; NEXT.CAP.DATE = ""
            IF IC.COB.EOD OR R.ACAP<IC.ACCAP.START.OF.DAY.CAP> EQ "Y" THEN      ;* In EOD or set for SOD cap
                ACF = IC.ACCAP.CR.CAP.FREQUENCY  ; YF = YCR  ; GOSUB ACAP.FQU
                ACF = IC.ACCAP.CR2.CAP.FREQUENCY  ; YF = YCR2  ; GOSUB ACAP.FQU
                ACF = IC.ACCAP.DR.CAP.FREQUENCY  ; YF = YDR  ; GOSUB ACAP.FQU
                ACF = IC.ACCAP.DR2.CAP.FREQUENCY  ; YF = YDR2  ; GOSUB ACAP.FQU
            END
            IF YWRITE THEN    ;* update next cap date field
                GOSUB SET.NEXT.CAP.DATE
                GOSUB UPDATE.ACCOUNT
                CALL F.WRITE("F.ACCT.CAPITALISATION",ACCT.ID,R.ACAP)
            END ELSE
                CALL F.RELEASE("F.ACCT.CAPITALISATION",ACCT.ID,F.ACCT.CAPITALISATION)
            END
        END
    END

    RETURN

***********************************************************************************
SET.NEXT.CAP.DATE:
******************
* find out the next actual account capitalisation date
*
    NEXT.CAP.DATE = ""
    FOR YI = IC.ACCAP.DR.CAP.FREQUENCY TO IC.ACCAP.CR2.CAP.FREQUENCY
        IF NEXT.CAP.DATE = "" AND R.ACAP<YI>[1,8] THEN
            NEXT.CAP.DATE = R.ACAP<YI>[1,8]
        END ELSE
            IF R.ACAP<YI>[1,8] AND R.ACAP<YI>[1,8] LT NEXT.CAP.DATE THEN
                NEXT.CAP.DATE = R.ACAP<YI>[1,8]
            END
        END
    NEXT YI

    RETURN

***********************************************************************************
ACAP.FQU:
*********

    IF R.ACAP<ACF>[1,8] = CAP.DATE THEN
        IF ACF = IC.ACCAP.DR.CAP.FREQUENCY THEN
            IF R.ACAP<IC.ACCAP.DR2.CAP.FREQUENCY> = "" THEN
                YCALC[5,1] = "Y"
            END
            IF R.ACAP<IC.ACCAP.CR.CAP.FREQUENCY> = "" THEN
                YCALC[2,1] = "Y"  ; YCALC[3,1] = "Y"
            END
        END
        IF ACF = IC.ACCAP.CR.CAP.FREQUENCY AND R.ACAP<IC.ACCAP.CR2.CAP.FREQUENCY> = "" THEN
            YCALC[3,1] = "Y"
        END
        YCALC[YF,1] = "Y"
        COMI = R.ACAP<ACF>
        CALL CFQ
        R.ACAP<ACF> = COMI
        YWRITE = "Y"
    END

    RETURN

************************************************************************************
UPDATE.ACCOUNT:
***************

* update the next acct cap date on the account file when ACAP dates are cycled

    CALL F.READU(FN.ACCOUNT,ACCT.ID,R.ACCOUNT,F.ACCOUNT,ER,"")
    IF ER = "" THEN
        CALL UPDATE.GROUP.ACCOUNT(ACCT.ID,R.ACCOUNT,"DEL")
        R.ACCOUNT<AC.NEXT.ACCT.CAP> = NEXT.CAP.DATE
        CALL UPDATE.GROUP.ACCOUNT(ACCT.ID,R.ACCOUNT,"ADD")
        CALL F.WRITE(FN.ACCOUNT,ACCT.ID,R.ACCOUNT)
    END ELSE
        CALL F.RELEASE(FN.ACCOUNT,ACCT.ID,F.ACCOUNT)
    END
    ACCT.CAP.DATE = NEXT.CAP.DATE       ;* Could be in same COB cycle

    RETURN
***********************************************************************************
GROUP.CAP:
**********

    IF R.IC.COB.DETAIL<ICD.CAP.GROUPS> THEN
        LOCATE ACCT.GROUP IN R.IC.COB.DETAIL<ICD.CAP.GROUPS,1> SETTING POS THEN ;* due for group cap
            CAP.DATE = ICD.DATES<I>
            YCALC = R.IC.COB.DETAIL<ICD.CAP.ACTION,POS>
        END
    END

    RETURN

***********************************************************************************
CALL.IC.CAP:
************

    LOCAL7 = "CAP"
    CAP.DATE = ICD.CAP.DATES<I>
* TESTCRT "Cap ":ACCT.ID:" Group ":ACCT.GROUP:" CCY ":ACCT.CCY:" on ":CAP.DATE:" type ":YCALC
    CALL INT.CHARGE.ENTER(ACCT.ID,CAP.DATE,YCALC)

    RETURN

***********************************************************************************
IC.ACCRUAL:         * check for group accrual rebuild
***********

    IF ACCT.CLOSURE THEN      ;* accrual will block closure
        RETURN
    END


    IF R.IC.COB.MAIN<ICM.GROUP.ACCR.CATEG> THEN   ;* check for group accrual rebuild
        LOCATE ACCT.CAT IN R$GROUP.ACCRUAL.PARAM<GA.PAR.PRODUCT.CATEG,1> SETTING POS THEN
            ACCR.TYPE = R$GROUP.ACCRUAL.PARAM<GA.PAR.ACCR.ALL.TYPE,POS>
            GOSUB CHECK.TYPE
            IF ACCRUE THEN
                CALL AC.BUILD.GROUP.ACCRUAL(ACCT.ID,R.ACCOUNT,"")
            END
        END
    END

    ACCRUE.ACCOUNT = 1        ;* check to see if any groups or categories are set for no accrual

    IF R.IC.COB.MAIN<ICM.EXCL.CATEG> THEN
        LOCATE ACCT.CAT IN R.IC.COB.MAIN<ICM.EXCL.CATEG,1> SETTING POS THEN
            RETURN  ;* not this one, Group accruals or set to NONE
        END
    END

    IF R.IC.COB.MAIN<ICM.EXCL.GROUP> THEN
        LOCATE ACCT.GROUP IN R.IC.COB.MAIN<ICM.EXCL.GROUP,1> SETTING POS THEN
            RETURN  ;* not this one, Group accruals or set to NONE
        END
    END

    ACCRUE.ACCOUNT = ""
    IF R.IC.COB.MAIN<ICM.ACCRUE.ALL> THEN         ;* check system defaults for period end
        ACCR.TYPE = R.IC.COB.MAIN<ICM.ACCRUE.ALL>
        GOSUB CHECK.TYPE
        ACCRUE.ACCOUNT = ACCRUE         ;* set to system default if any
    END

    IF R.IC.COB.MAIN<ICM.ACCR.GROUP> THEN         ;* should be mutually exclusive with category condition
        LOCATE ACCT.GROUP IN R.IC.COB.MAIN<ICM.ACCR.GROUP,1> SETTING POS THEN
            ACCR.TYPE = R.IC.COB.MAIN<ICM.ACCR.GTYPE,POS>
            GOSUB CHECK.TYPE
            ACCRUE.ACCOUNT = ACCRUE     ;* Found condition relevant to account
        END
    END

    IF R.IC.COB.MAIN<ICM.ACCR.CATEG> THEN
        LOCATE ACCT.CAT IN R.IC.COB.MAIN<ICM.ACCR.CATEG,1> SETTING POS THEN
            ACCR.TYPE = R.IC.COB.MAIN<ICM.ACCR.CTYPE,POS>
            GOSUB CHECK.TYPE
            ACCRUE.ACCOUNT = ACCRUE     ;* Found condition relevant to account
        END
    END

    IF ACCRUE.ACCOUNT THEN    ;* system default or relevant to type of account
        YCALC = "NYYYYA"      ;*  removed the 6th char which was "Y" instead of "A"
        IF R.IC.COB.DETAIL<ICD.CHARGES> = "YES" THEN
            INCLUDE.CHARGES = "Y"       ;* normal charge processing 1m 3m 6m 1y
        END
        IF INCLUDE.CHARGES = "Y" THEN
            YCALC = "YYYYYA"  ;* could be set monthly from account accrual
        END
        IF R.ACCOUNT.ACCRUAL<AC.ACR.WRITE.ACCR.ACCT> = "YES" THEN
            IF YCALC[1,1] = 'Y' THEN
                CALL F.DELETE(FN.ACCR.ACCT.CH, ACCT.ID)
            END
            IF YCALC[2,1] = 'Y' THEN
                CALL F.DELETE(FN.ACCR.ACCT.CR, ACCT.ID)
            END
            IF YCALC[3,1] = 'Y' THEN
                CALL F.DELETE(FN.ACCR.ACCT.CR2, ACCT.ID)
            END
            IF YCALC[4,1] = 'Y' THEN
                CALL F.DELETE(FN.ACCR.ACCT.DR, ACCT.ID)
            END
            IF YCALC[5,1] = 'Y' THEN
                CALL F.DELETE(FN.ACCR.ACCT.DR2, ACCT.ID)
            END
        END

        LOCAL7 = "ACCR"
        *    TESTCRT "Accruing ":ACCT.ID:" Group ":ACCT.GROUP:" CCY ":ACCT.CCY:" for ":PERIOD.END:" Types ":YCALC
        CALL INT.CHARGE.ENTER(ACCT.ID,PERIOD.END,YCALC)
    END

NO.ACCRUAL:
    RETURN

***********************************************************************************
CHECK.TYPE:
***********

    ACCRUE = ""
    BEGIN CASE
        CASE ACCR.TYPE = "BOTH"   ;* accrue
            ACCRUE = 1
        CASE ACCR.TYPE = "LOCAL"
            IF ACCT.CCY EQ LCCY THEN
                ACCRUE = 1        ;* Set for local but foreign account
            END
        CASE ACCR.TYPE = "FOREIGN"
            IF ACCT.CCY NE LCCY THEN
                ACCRUE = 1        ;* Set for Foreign but local account
            END
    END CASE

    RETURN

***********************************************************************************
IC.CHECK.CLOSED:
****************

    IF ACCT.CLOSURE THEN      ;* Account closure record present
        CALL EOD.CHECK.ACCT.CLOSED(ACCT.ID)
        IF R$GROUP.ACCRUAL.PARAM THEN
            GOSUB UPDATE.GROUP.ACCRUAL.DETAIL
        END
    END

    RETURN

************************************************************************************
UPDATE.GROUP.ACCRUAL.DETAIL:
****************************

    LOCATE ACCT.CAT IN R$GROUP.ACCRUAL.PARAM<GA.PAR.PRODUCT.CATEG,1> SETTING POS THEN
        DETAIL.RECORD = 1
        GA.TYPE = R$GROUP.ACCRUAL.PARAM<GA.PAR.ACCR.ALL.TYPE,POS>
        BEGIN CASE
            CASE GA.TYPE = "BOTH"
            CASE GA.TYPE = "LOCAL"
                IF ACCT.CCY NE LCCY THEN
                    DETAIL.RECORD = ""
                END
            CASE GA.TYPE = "FOREIGN"
                IF ACCT.CCY EQ LCCY THEN
                    DETAIL.RECORD = ""
                END
        END CASE
        IF DETAIL.RECORD THEN
            CALL F.READU(FN.GROUP.ACCRUAL.DETAIL,ACCT.ID,R.GAD,F.GROUP.ACCRUAL.DETAIL,ER,"")
            IF R.GAD THEN
                R.GAD<GA.DET.POSTING.RESTRICT> = ACCT.CLOSING
                CALL F.WRITE(FN.GROUP.ACCRUAL.DETAIL,ACCT.ID,R.GAD)
            END ELSE
                CALL F.RELEASE(FN.GROUP.ACCRUAL.DETAIL,ACCT.ID,F.GROUP.ACCRUAL.DETAIL)
            END
        END
    END

    RETURN

******************************************************************************************

*** <region name= PREMIUM.INTEREST>
PREMIUM.INTEREST:
*** <desc>Process premium interest </desc>

    R.IC.COB.DETAIL = ICD.RECS(1)

    LOCATE GROUP.CCY IN R.IC.COB.DETAIL<ICD.P.INT.GRPCCY, 1> SETTING GROUP.CCY.POS THEN
        ACCT.GROUP.ID.PREMIUM.LIST = RAISE(RAISE(R.IC.COB.DETAIL<ICD.P.INT.PREMIUM, GROUP.CCY.POS>))

        * Set up ACCT.GROUP.CONDITION SAVINGS.PREMIUM list
        GOSUB ACCT.GROUP.PREMIUM.LIST

        ACCOUNT.ID.PREMIUM.LIST = RAISE(R.ACCOUNT<AC.PREMIUM.TYPE>)
        ACCOUNT.PREMIUM.FREQ.LIST = RAISE(R.ACCOUNT<AC.PREMIUM.FREQ>)

        * Set up ACCOUNT SAVINGS.PREMIUM list
        GOSUB ACCOUNT.PREMIUM.LIST

        CALL PREMIUM.PROCESSING(ACCT.GROUP.R.PREMIUM.LIST, ACCT.GROUP.ID.PREMIUM.LIST, ACCOUNT.R.PREMIUM.LIST, ACCOUNT.ID.PREMIUM.LIST, R.ACCOUNT, ACCT.ID, "Y", "NORMAL", "", "", "N", "")
    END

    RETURN
*** </region>

****************************************************************************
*** <region name= ACCT.GROUP.PREMIUM.LIST>
ACCT.GROUP.PREMIUM.LIST:
*** <desc>Set up ACCT.GROUP.CONDITION SAVINGS.PREMIUM list </desc>

    ACCT.GROUP.R.PREMIUM.LIST = ""
    NO.PREMIUMS = DCOUNT(ACCT.GROUP.ID.PREMIUM.LIST, FM)
    FOR PREMIUM.NO = 1 TO NO.PREMIUMS
        ID.SAVINGS.PREMIUM = ACCT.GROUP.ID.PREMIUM.LIST<PREMIUM.NO>
        R.SAVINGS.PREMIUM = ""
        YERR = ""
        CALL EB.READ.PARAMETER(FN.SAVINGS.PREMIUM, "N", "", R.SAVINGS.PREMIUM, ID.SAVINGS.PREMIUM, F.SAVINGS.PREMIUM, YERR)
        ACCT.GROUP.R.PREMIUM.LIST<PREMIUM.NO> = LOWER(R.SAVINGS.PREMIUM)
    NEXT PREMIUM.NO

    RETURN
*** </region>

******************************************************************************
*** <region name= ACCOUNT.PREMIUM.LIST>
ACCOUNT.PREMIUM.LIST:
*** <desc>Set up ACCOUNT SAVINGS.PREMIUM list </desc>

    ACCOUNT.R.PREMIUM.LIST = ""
    NO.PREMIUMS = DCOUNT(ACCOUNT.ID.PREMIUM.LIST, FM)
    FOR PREMIUM.NO = NO.PREMIUMS TO 1 STEP -1
        ID.SAVINGS.PREMIUM = ACCOUNT.ID.PREMIUM.LIST<PREMIUM.NO>
        IF ACCT.CLOSURE THEN
            LOCATE ID.SAVINGS.PREMIUM IN ACCT.GROUP.ID.PREMIUM.LIST<1> SETTING PREMIUM.POS THEN
                ACCOUNT.R.PREMIUM.LIST<PREMIUM.NO> = ACCT.GROUP.R.PREMIUM.LIST<PREMIUM.POS>
                DEL ACCT.GROUP.ID.PREMIUM.LIST<PREMIUM.POS>
                DEL ACCT.GROUP.R.PREMIUM.LIST<PREMIUM.POS>
            END
        END ELSE
            CAP.DATE = ACCOUNT.PREMIUM.FREQ.LIST<PREMIUM.NO>[1, 8]
            IF CAP.DATE GT R.DATES(EB.DAT.LAST.WORKING.DAY) AND (CAP.DATE LE R.DATES(EB.DAT.PERIOD.END) OR CAP.DATE LT R.DATES(EB.DAT.NEXT.WORKING.DAY)) THEN
                R.SAVINGS.PREMIUM = ""
                YERR = ""
                CALL EB.READ.PARAMETER(FN.SAVINGS.PREMIUM, "N", "", R.SAVINGS.PREMIUM, ID.SAVINGS.PREMIUM, F.SAVINGS.PREMIUM, YERR)
                ACCOUNT.R.PREMIUM.LIST<PREMIUM.NO> = LOWER(R.SAVINGS.PREMIUM)
            END ELSE
                DEL ACCOUNT.ID.PREMIUM.LIST<PREMIUM.NO>
            END
        END
    NEXT PREMIUM.NO

    RETURN
*** </region>
*********************************************************************************

    RETURN
    END
