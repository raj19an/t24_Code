* Version 35 22/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>25028</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.SETTLEMENT.BUILD (PROCESS)
**********************************************************************
*** <region name= Program Description>
*** <desc>Program Description </desc>
* This is a subroutine to build SC.SETTLEMENT records.
* It will be called by: SEC.TRADE, SECURITY.TRANSFER, ENTITLEMENT,
* SC.ENT.AUTHORISE, DIARY, SC.SETUP.ENTL.RECORD and POSITION.TRANSFER.
* For applications where more than one SC.SETTLEMENT record will be
* created SC.SETTLEMENT.BUILD will only be called once and the
* creation of more than one settlement record will be carried
* out by SC.SETTLEMENT.BUILD.
*
* The program will be called with 11 arguments.
*
* SECURITY.NUMBER - Where there are more than one securities involved
* in the transaction this field will be multi-valued.
* DEPOSITORY - From some corporate actions this field will contain 'ALL'
* TRADE.DATE
* VALUE.DATE
* TRADE.CCY
* BROKER.NO, DEL.INSTR, TOTAL.NOMINAL, TOTAL.ACCOUNT - These fields
* will be multi-valued where more that one security is involved in the
* transaction. Where there are multiple brokers this field will be sub-valued.
* PROCESS - This field will contain 'INS', 'CHG' or 'REV'.
* If it contains 'INS' then the SC.SETTLEMENT record is being created.
* If it contains 'REV' then the SC.SETTLEMENT record is being reversed.
* This variable will contain 'CHG' where the calling transaction has
* been changed.
* STOCK.CASH - This field will either be STOCK, CASH or BOTH depending
* on the fields SEC.HOLD.SETTLE and CASH.HOLD.SETTLE on the calling
* transaction.
* If this variable is 'BOTH' then both cash and stock will be using
* actual settlement.
* If this field is 'CASH' then only cash will be using actual settlement.
* If this field is 'STOCK' then only the stock side of the transaction
* will be using actual settlement.
* SETT.TRANS.CODE - This field will contain the transaction code for the customer
* in the original transaction.
* The Transaction reference will be built from the global variable ID.NEW
*** </region>
**********************************************************************
*** <region name= Modification History>
*** <desc>Modification History </desc>
* 04/07/00 - GB0001850
*            New enhancement for Contractual & Actual Settlement
*
* 16/10/00 - GB0002636
*            Changes to use the value in the new argument SETT.TRANS.CODE
*            to figure out if the transaction is debit or credit
*
* 29/11/00 - GB0003095
*            Change of file layout for Settlements. Change in number of
*            passed arguments from 11 to 1. Other details are to be read
*            from R.NEW record or via DBR.
*
* 06/02/01 - GB0100262
*            1. Bug in SECURITY.TRANSFER section - broker outstanding
*            should be derived from the BR.NET.AMT field instead of
*            NET.AMT.SEC.CCY.
*            2. Convert the CUST.AMT.OUTS from Account currency to
*            Trade currency if they are different
*
* 07/02/01 - GB0100263
*            Settlement records for RIGHTS and DIARY not generating correctly.
*            Concat Update is repeating for each Entitlement.
*
* 09/02/01 - GB0100317
*            Position Transfer variables for Depository need to store the opposite
*            Depo From / To as stored in Broker.
*
* 09/02/01 - GB0100318
*            Second part of the fix in GB0100262 should only apply to
*            SECURITY.TRANSFER.
*
* 09/02/01 - GB0100320
*            Tidy up the reversal logic.
*
* 12/02/01 - GB0100329
*            Bug - When bulk trade was done, the SC.SETTLEMENT couldn't pick up
*            the right enrichment for the field of CU.AMT.ACY. Part of the code
*            is moved to fix the problem.
*
* 13/02/01 - GB0100335
*            Don't use BY 'AR' in the LOCATE statement when trying to find
*            the Security.Position id on SC.SETTLE.CUST because it'll screw
*            the order when the new id is smaller than the existing one and
*            there is no logic to shift the whole multivalue set accordingly.
*
* 13/02/01 - GB0100353
*            Futher to change made in Pif GB0100317, it is found that
*            the Position Transfer variables for Depository should be
*            the same as stored in Broker.
*
* 14/02/01 - GB0100333
*            SC.SETTLE.CUST and SC.SETTLE.TXNS are not updating correctly. Tidy
*            up all ",0" not required on inserts.
*
* 14/02/01 - GB0100334
*            Reverse the sign of charges on Entitlements. Currently adding rather than subtracting.
*            Need to change so that charge is added to the first cash entitlement or a separate
*            settlement generated for the charge only if there is only stock present.
*
* 16/02/01 - GB0100396
*            Prevent Entitlements generating settlement records if both the nominal and amounts
*            are zero.
*
* 19/02/01 - GB0100424
*            SC.SETTLE.CUST TRADE.CCY is now single valued
*
* 19/02/01 - GB0100428 SC.SETTLE.CUST and SC.SETTLE.TXNS not updating correctly from Entitlement
*            application. Already released under GB0100415 but changes were not included to fix
*            this problem.
*
* 19/02/01 - GB0100432
*            SC.SETTLE.TXNS.ID is previously undefined.
*            YDEP.NO should be derived from DEPOSITORY on SC.SETTLEMENT.
*            Drop the Nominee code on the second leg of a Position.Transfer.
*
* 20/02/01 - GB0100461
*            POSITION.TRANSFER is not updating SC.SETTLE.CUST and SC.SETTLE.TXNS
*            correctly. The logic in the UPDATE.CONCAT.FILES sub is wrong.
*
* 20/02/01 - GB0100465
*            SC.SETTLE.CUST & SC.SETTLE.TXNS now not updating for
*            DIARY and RIGHTS.
*
* 21/02/01 - GB0100483
*            Bug - KO processing is usually done after checking
*            the FLAG.KO and ACCRUAL.START.DATE from the
*            SECURITY.MASTER. But ACCRUAL.START.DATE wasn't
*            included, that's been included now. This would
*            allow SC.SETTLEMENT to handle KO processing.
*
* 22/02/01 - GB0100495
*            SC.SETTLEMENT has no means to settle the secur1ities for
*            a redemption corporate action.
*
* 26/02/01 - GB0100535
*            Must call SC.SETT.ACCOUNTING for each SC.SETTLEMENT ID to
*            ensure that all entries, live and NAU are reversed correctly.
*
* 27/02/01 - GB0100533
*            Change to the logic in ENTITLEMENT to use values from SEC.NO
*            and SEC.NOMINAL in cases of redenomination or stock splits
*
* 28/02/01 - GB0100563
*            For stock splits and redenomination the trans.ref is not
*            always credit. Need to check signing and use debit where
*            necessary.
*
* 05/03/01 - GB0100571
*            Cash amount being entered into the SC.SETTLE.CUST and
*            SC.SETTLE.TXNS for redenomination diary types even though
*            there is no cash settlement CASH.HOLD.SETTLE set to YES.
*            The charge/local ccy applied to stock only transactions
*            is incorrect and should be moved to be applied to the
*            separate settlement record, which also should only be
*            generated if STOCK.CASH is 'cash' or 'both'.
*
* 09/03/01 - GB0100718
*            Multiple options on DIARY/ENTITLEMENT
*            causing conflict between CASH/COUPON and
*            REDEMPTIONS.
*
* 22/03/01 - GB0100818
*            Bug fix for cash only settlement records not being created
*            as they have no associated SECURITY.TRANS record.
*
* 11/04/01 - GB0101029
*            The cash payment and reversal fields need to be able to
*            cope with and check for signage. If the outstanding is
*            -ve then the paid is +ve and the reverse -ve and vice versa
*
* 17/04/01 - GB0101064
*            Don't sign the XRATE!!
*
* 25/04/01 - GB0101512
*            Updating the new field in SC.SETTLEMENT - CU.AUTO.SETT and
*            positioning of routine SC.SETT.AUTO.SETTLEMENT correctly
*
* 04/06/01 - GB0101625
*            Insert a missing RETURN statement in SETTLE.CUST
*            Pass 'ONLINE' as parameter to SC.SETT.AUTO.SETTLEMENT
*
* 13/06/01 - GB0101757
*            Commenting the lines which call the Auto Settlement
*            routine.  The Auto Settlement functionality will now
*            be invoked from the parent Application itself i.e.
*            SEC.TRADE, SECURITY.TRANSFER or ENTITLEMENT.
*
* 23/08/01 - GLOBUS_EN_10000088
*            Adding a parameter in a call to SC.SETT.ACCOUNTING since
*            a new parameter was raised to suppress OVERRIDEs.
*            Resetting the logic for POSITION.TRANSFER, for every
*            POSITION transferred, there was a SC.SETTLEMENT and
*            an SC.SETTLE.CUST - Now we are making for every
*            SECURITY transferred, we will grouo them together.
*            Ex : 3 POSITIONS for Share - A and 2 Position for
*            Share - B are transferred - We will 1 SC.SETTLEMENT
*            and 1 SC.SETTLE.CUST record for Share - A containing
*            all the 3 positions and 1 record for Share - B.
*
* 08/11/01 - G10110425
*            Fix for HD0101611. Pgm coding changed to allow for the
*            creation and reversal of corresponding SC.SETTLEMENT
*            records when SC.SETTLEMENT.BUILD is called from DAIRY
*            for Rights issue
*
* 26/02/2002 - EN_100000586
*              Bug Encountered during a routine test. SUB.ACCOUNT field
*              is missed out while building the SECURITY.POSITION ID.
*
* 26/02/02 GLOBUS_EN_10000419
*          Automatic settlement is also introduced for Broker and
*          ACTUAL.SETTLEMENT field in SC.PARAMETER is set to 'YES'
*          settlement will go throw SC.SETTLEMENT irrespective of
*          the fields CASH.HOLD.SETTLE & SEC.HOLD.SETTLE in
*          SEC.TRADE/SECURITY.TRANSFER/ENTITLEMENT.
*
* 08/05/02 - EN_100000985
*            Prevent Updation of SC.SETTLE.TXNS and SC.SETTLE.CUST for
*            Broker Position.
*
* 28/05/02 - BG_100001183
*            Unwinding Settlement changes.  Control reverted back to
*            Trade level fields - SEC.HOLD.SETTLE and CASH.HOLD.SETTLE
*            from ACTUAL.SETTLEMENT in SC.PARAMETER
*
* 26/06/02 - BG_100001475
*            Nominal should be shown as settled if the Customer is
*            set to be Auto Settled.  This is even if the Value Date
*            greater then TODAY.
*
* 14/08/02 - CI_10003183
*            In case of a only CASH ENTITLEMENT, no SECURITY.TRANS
*            record is created and thus the amount should be picked
*            from ENTITLEMENT rather than SECURITY.TRANS.
*            At, present no amount is updated to SC.SETTLE.CUST &
*            SC.SETTLE.TXNS.
*
* 24/09/02 - EN_10001219
*            Conversion of error messages to error codes.
*
* 30/09/02 - EN_10001266
*            Populate the new field BR.EXPOSURE with the Local Currency
*            equivalent of Broker's Outstanding Amount.
*
* 15/10/02 - BG_100002242
*            Stock record bug fix integration in G13.1
*
* 19/12/02 - CI_10005687
*            Field BR.EXPOSURE sometimes does not get populated with
*            values.
*
* 09/01/03 - EN_10001553
*            Accumulation Units.
*
* 19/05/03 - CI_10009239
*            Don't build settlement record when RIGHTS is LAPSED.
*
* 19/06/03 - GLOBUS_CI_10008953
*            The fields  TOTAL.NOM.SETTLED, TOTAL.NOM.REVERSED,
*            NOMINAL.TO.SETTLE, NOMINAL.TO.REVERSE, BRK.AMT.SETTLED,
*            BRK.AMT.REVERSED, CUS.AMT.SETTLED, CUS.AMT.REVERSED does
*            not get updated while the record is created initially.
*
* 23/06/03 - CI_10010136
*            SECURITY.POSITION updated incorrectly
*
* 05/08/03 - CI_10011380
*            STMT.ENTRIES are incorrect if AUTO.CUST.SETT is set
*            to 'YES'. STMT entries are incorrect when DIARY is
*            reversed after settlement.
*
* 24/03/04 - CI_10018427
*            Diaries generated incorrect forward entries
*
* 22/04/04 - CI_10019255
*            SC.SETT.ACCOUNTING called without any arguement in
*            REV.SC.SETTLEMENT para.
*
* 29/11/04 - GLOBUS_EN_10002368
*            Stock Record for Stock Lending/Borrowing SAR.
*
* 21/12/04 - EN_10002382
*            SC Phase I Non stop Processing.
*
* 25/12/04 - EN_10002352
*            Settlement Transformations
*
* 03/01/05 - EN_10002354
*            Dividend processing for UBS.
*
* 10/01/05 - BG_100007887
*            BR.AUTO.SETT not being handled for Multiple brokers in
*            Entitlement.
*
* 17/01/05 - GLOBUS_BG_100007901
*            When a security.transfer is built by repo the assignment
*            of cust.portfolio must be modified as the security.transfer
*            is not built as expected.
*            Standards changes, tidy up and use cache.read
*
* 19/01/05 - BG_100007911
*            When an underlying txn in the original security is a sale and
*            the broker is unsettled, BR.NOM.OUTSTAND field is incorrectly
*            updated in the Settlement records of Entitlement generated
*            for a Stock Conversion event.
*
* 01/02/05 - BG_100007998
*            Changes for Short pos
*
* 01/02/05 - GLOBUS_BG_100007997
*            remove redundant subroutine, settle.cust:
*
* 10/02/05 - CI_10027246
*            Fatal error during authorisation of an entitlement which is manually
*            input for a portfolio,with no holdings in an actual settlement setup.
*
* 28/02/05 - BG_100008213
*            Changes done to handle processing for ENTITLMENT.BROKER transaction
*            wise for short positions.
*
* 05/04/05 - BG_100008509
*            Problem in assaigining BROKER.NOM.OUT
*
* 06/04/05 - GLOBUS_CI_10028956
*            Div control Acc not being invoked for Actual Settlement.
*
* 06/04/05 - CI_10028961
*            Settlement record incorrectly build for Entitlement when there
*            are underlying unsettled transactions.
*
* 11/04/05 - CI_10029097
*            Cash amounts updated in Broker field when depo is flat
*
* 13/04/05 - CI_10029146
*            1.In Diary.type with options the entitlement amt for the broker side
*            is missed out for cash option.
*            2.Source tax deducted twice for option event if rate type is gross.
*            3.Drips => cash.remain included in TOT.CUST.AMT even if it goes to BANK.
*
* 21/04/05 - CI_10029462
*            Problem in ent.brk with optional event
*
* 22/04/05 - CI_10029511
*            Problem in assigning BRK.AMT
*
* 27/04/05 - BG_100008648
*            Problem in assigning CUST.NOM.
*
* 06/05/05 - CI_10029935
*            BR.AMT.OUTSTAND not updated properly from ENTITLEMENT.BROKER
*
* 09/05/05 - CI_10030022
*            Incorrect updation of Settlement record for Stock Conversion.
*
* 24/05/05 - CI_10030440
*            When an ENTITLEMENT has been created there must be something to settle either
*            for broker or customer.
*
* 27/06/05 - CI_10031638
*            Wrong end else commented in 30440
*
* 28/06/05 - CI_10031621
*            Problem in assigning NOM.OUTS for conversion event.
*
* 06/07/05 - CI_10031973
*            Settlement records created with zero values.
*
* 07/07/05 - CI_10032018
*            Empty settlement records
*
* 02/09/05 - CI_10034188
*            Inconsisitency when building SC.SETTLEMENT record
*
* 24/10/05 - CI_10035938
*            Source tax not deducted for customer side
*
* 11/11/05 - CI_10036048
*            For actual settlement, the broker side is not settled even
*            if the AUTO.BROK.SETT is set at the transaction level
*
* 16/11/05 - CI_10036506
*            sc.settlement not created for perfect borrow & lends
*
* 17/11/05 - CI_10036543
*            NO settlement record needed for unpoted security.
*
* 22/11/05 - GLOBUS_CI_10036655
*            Settlement record not built when a long position is sold out with an
*            unsettled sale for a stock corporate action or a cash corporate action.
*
* 25/11/05 - CI_10036840
*            Local tax not deducted for customer.
*
* 28/11/05 - BG_100009749
*            Integration of UBS fixes in DEV.Following fixes integrated from 200507DEV.
*             a) Client nominal not populated for Merger events for open txns.
*             b) Fix for Tender Offer.
*             c) Incorrect updation of Settlement record.
*             d) Incorrect updation of Settlement record for Redemption incase of
*                short positions.Sign of amounts in variables CUST.AMT.OUTS and
*                BROKER.AMT.OUTS is corrected for Entitlement.
*             e) Source tax added instead of getting deducted.
*
* 13/12/05 - GLOBUS_EN_10002721
*            Allow for counterparty limits from security.transfer generated from repo.
*
* 15/12/05 - GLOBUS_CI_10037338
*            For partially settled trades, the stock conversion settlement
*            records are not created correctly (LONG POSITION)
*
* 16/01/06 - CI_10038182
*            Both real and forward entries raised for customer accounts
*            while reversing diary.
*
* 27/02/06 - GLOBUS_CI_10039279
*            Incorrect raising of reversal entries for a SBL Dividend Diary
*
* 02/03/06 - CI_10039397
*            SC.SETTLEMENT is not updated with outstanding nominals for broker
*            for a unsettled purchase.
*
* 07/03/06 - CI_10039476
*            Incorrect updation of settlement records for Stock conversion event
*            and spin-off event where client position is zero.
*
* 08/03/06 - CI_10039542
*            DEPOSITORY field not updated in SC.SETTLEMENT record.
*
* 08/04/06 - CI_10040408
*            BR.AMT.OUTSTAND field of SC.SETTLEMENT is populated with the wrong CCY amount for security transfer
*
* 04/05/06 - EN_10002900
*            SC Parameter records to be read using EB.READ.PARAMETER
*
* 16/05/06 - CI_10041112
*            Cash amount debitted from client side is twice
*            the amount it should be when, client receives 2 securities
*            in 1 options and entitlement is settled with actual settlement
*
* 19/05/06 - CI_10041327
*            Customer amt wrong in SC.SETTLEMENT record.
*
* 13/06/06 - CI_10041821
*            Cust settle amount not updated for election
*
* 21/06/06 - CI_10041991
*            Integration of changes done under the CD CI_10040751
*
* 04/07/06 - GLOBUS_BG_100011580
*            use cache.read
*
* 26/07/06 - CI_10042921
*             Cash not updated in SC.SETTLEMENT if there is no price given in DIARY.
*
* 28/08/06 - GLOBUS_EN_10003050
*            Removal of -777 & -999 SECURITY.POSITION records
*
* 13/11/06 - GLOBUS_CI_10045394
*            Settlement record is not getting reversed when the entitlement involving
*            stock movement is reversed.
*
* 28/11/06 - CI_10045705
*            Reversal of an entitlement (RNAU) is authorised even when an override
*            is rejected.Return control to the calling pgm if override is rejected.
*
* 05/03/07 - CI_10047598
*            Cust.Amt.Outs wrongly build for optional event
*
* 30/03/07 - CI_10048158
*            The settlement records corresponding to a position transfer are not reversed
*            during reversal of the position transfer.The id of the settlement records
*            are actually built with a sequence no which wasn't considered before.
*            The correct id list is being passed to the reversal process handled in the routine.
*
* 13/04/07 - GLOBUS_CI_10048385
*            ALLOW.SHORT.POSN check is removed as it is redundant.
*
* 20/04/07 - CI_10048556
*            Removing the updation of SC.SETTLE.TXNS due to deadlock
*
* 23/04/07 - GLOBUS_EN_10003308
*            Idesc cleanup - SC
*
* 27/04/07 - CI_10048707
*            Issue with merger event,when CASH,FREE.SECURITIES,NEW.SECURITIES,FREE.SECURITIES
*             are  set to YES and OPTIONS as NO.
*
* 14/05/07 - EN_10003330
*            DB Benchmark changes to improve Corporate Action Scalability
*
* 10/07/07 - CI_10048984
*            Contractual settlement deadlocked
*
* 08/06/07 - GLOBUS_EN_10003393
*            SWIFT MT544-547 Confirmation of Delivery
*
* 28/06/07 - GLOBUS_BG_100014242
*            BR.AMT.OUTSTAND is not updated in SC.SETTLEMENT for a Stock Dividend event
*
* 18/07/07 - GLOBUS_BG_100014262 dgearing@temenos.com
*            allow for application sc.sec.trade.cust.detail
*
* 24/07/07 - GLOBUS_BG_100014693 dgearing@temenos.com
*            add thread key to record from parent txn.
*
* 26/07/07 - GLOBUS_EN_10003449
*            SWIFT MT 548 Deliver Against Payment Confirmation
*
* 24/12/07 - CI_10053098
*            Issue with Retain nominal and qualifying holding amendment functionality.
*
* 14/02/08 - BG_100017097
*            Stock split for same security updates positions incorrectly
*
* 27/08/08 - CI_10057503
*            Settlement records either in the LIVE or the $NAU file do not get deleted / reversed
*            after the transaction is reversed incase of a Position transfer.
*
* 28/10/08 - BG_100020561 - dadkinson@temenos.com
*            TTS0804121
*            Variable SELL.AMT undefined in ENTITLEMENT authorise
*
* 08/12/08 - CI_10059338
*            Stamp tax is not being debited from the customer account.
*
* 03/02/09 - GLOBUS_CI_10060389
*            Commission and charges input on ENTITLEMENT remain in suspense account
*            even after settling the Cash.
*
* 28/03/09 - GLOBUS_CI_10061717
*            Entl for TAKEOVER event is not accepting retain nominal functionality
*
* 28/03/09 - GLOBUS_EN_10004024
*            SAR-2008-11-17-0005:Position Transfer between sub accounts and nominee codes
*
* 30/04/09 - GLOBUS_CI_10062495
*            Position Transfer with more than one security wrongly updates the security position
*
* 07/10/09 - GLOBUS_CI_10066596
*            Customer and Broker Outstanding amounts are not updatred in
*            SC.SETTLEMENT record for Merger Entitlement with Zero Nominal.
*
* 10/11/09 - 7518
*            In case of service based processing from OBC till SC.SETTLEMENT, Broker side settlement
*            amount is displayed with wrong sign.
*
* 12/11/09 - 6507 (SAR-2009-09-15-0002)
*            Service based position transfer
*
* 15/02/10 - DEFECT - 21887
*            Net amount of Entitlement updated in both the settlement records on partial drips
*
* 24/02/10 - DEFECT - 23168
*            Unsettled IN position remains even after settlement for a
*            mandatory Conversion event .
*
* 23/03/10 - DEFECT - 33368
*            Drips Entitlement with Same Secuirty is not getting
*            authorised due to infinite loop .
*
* 03/10/11 - ENHANCEMENT-19497 TASK:19500
*            TRADE CONFIRMATION MESSAGE AGGREGATION & SETTLEMENT INSTRUCTION AGGREGATION.
*** </region>
************************************************************************************************
*** <region name= INSERTS>
*** <desc>INSERTS </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.USER
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.SECURITY.POSITION
    $INSERT I_F.SECURITY.TRANS
    $INSERT I_F.SC.SETTLEMENT
    $INSERT I_F.SC.SETTLE.CUST
    $INSERT I_F.SEC.TRADE
    $INSERT I_F.DIARY
    $INSERT I_F.DIARY.TYPE
    $INSERT I_F.SECURITY.TRANSFER
    $INSERT I_F.POSITION.TRANSFER
    $INSERT I_F.ENTITLEMENT
    $INSERT I_F.SC.DEL.INSTR
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SC.TRANS.TYPE
    $INSERT I_F.SC.STD.POS.TRANSF
    $INSERT I_F.CUSTOMER.SECURITY
    $INSERT I_F.REPO          ;* BG_100007901
    $INSERT I_CMM.COMMON      ;* BG_100007901
    $INSERT I_F.SC.SEC.TRADE.CUST.DETAIL          ;* BG_100014262
    $INSERT I_F.SC.MT548.MATCH.QUEUE
    $INSERT I_SC.BULK.POSITION.TRANSFER.COMMON
    $INSERT I_BATCH.FILES
    $INSERT I_F.SP.AGGREGATION
*** </region>
**********************************************************************

    GOSUB OPEN.FILES

    GOSUB INITIALISATION

    GOSUB CHECK.AGGREGATION

    GOSUB MAIN.PROCESS

    RETURN

**********************************************************************
*----------
OPEN.FILES:
*----------

    F.SC.SETTLEMENT$NAU = ''
    FN.SC.SETTLEMENT$NAU = 'F.SC.SETTLEMENT$NAU'
    CALL OPF (FN.SC.SETTLEMENT$NAU, F.SC.SETTLEMENT$NAU)

    F.SC.SETTLEMENT = ''
    FN.SC.SETTLEMENT = 'F.SC.SETTLEMENT'
    CALL OPF(FN.SC.SETTLEMENT,F.SC.SETTLEMENT)

    F.SECURITY.POSITION = '' ; R.SECURITY.POSITION = ''
    CALL OPF ('F.SECURITY.POSITION', F.SECURITY.POSITION)

    F.SECURITY.TRANS = '' ; R.SECURITY.TRANS = ''
    CALL OPF ('F.SECURITY.TRANS', F.SECURITY.TRANS)

    F.SECURITY.MASTER = ''
    CALL OPF('F.SECURITY.MASTER', F.SECURITY.MASTER)

* GB0100427S
    F.SC.SETTLE.CUST = ''
    FN.SC.SETTLE.CUST = 'F.SC.SETTLE.CUST'
    CALL OPF(FN.SC.SETTLE.CUST,F.SC.SETTLE.CUST)
* GB0100427E
    FN.CUSTOMER.SECURITY = "F.CUSTOMER.SECURITY"
    F.CUSTOMER.SECURITY = ""
    CALL OPF(FN.CUSTOMER.SECURITY,F.CUSTOMER.SECURITY)
* BG_100002242 S
    FN.ENTITLEMENT.BROKER = 'F.ENTITLEMENT.BROKER'
    FV.ENTITLEMENT.BROKER = ''
    CALL OPF(FN.ENTITLEMENT.BROKER,FV.ENTITLEMENT.BROKER)
* BG_100002242 E

    FN.SC.MT548.MATCH.QUEUE$NAU = 'F.SC.MT548.MATCH.QUEUE$NAU'
    F.SC.MT548.MATCH.QUEUE$NAU = ''
    CALL OPF(FN.SC.MT548.MATCH.QUEUE$NAU,F.SC.MT548.MATCH.QUEUE$NAU)

    FN.SC.MT548.MATCH.QUEUE$HIS = 'F.SC.MT548.MATCH.QUEUE$HIS'
    F.SC.MT548.MATCH.QUEUE$HIS = ''
    CALL OPF(FN.SC.MT548.MATCH.QUEUE$HIS,F.SC.MT548.MATCH.QUEUE$HIS)

    FN.SC.MT548.MATCH.QUEUE = 'F.SC.MT548.MATCH.QUEUE'
    F.SC.MT548.MATCH.QUEUE = ''
    CALL OPF(FN.SC.MT548.MATCH.QUEUE,F.SC.MT548.MATCH.QUEUE)

    RETURN

*--------------
INITIALISATION:
*--------------

    TRUE = 1
    FALSE = ""
    ALLOW.SHORT.FLAG = 0      ;*CI_10032018 S/E
    FLAG.UPDATE.SC.SETTLE.TXNS = ""
    FLAG.UPDATE.SC.SETTLE.CUST = ""
    PARENT.TXN.ID = ''        ;* EN_10002368/S/E
    THREAD.KEY = '' ;* BG_100014693
*EN_10002354 Start
    BORROW.AMT  =  ''
    LENT.AMT = ''
*EN_10002354 End
    BR.AUTO.SETT.ARR = ''     ;* BG_100007887 S/E
    SAO.Y.N = 'N'   ;* EN_10000088 S/E
* BG_100002242 S
    R.SC.PARAMETER = '' ; ER = ''
    CALL EB.READ.PARAMETER('F.SC.PARAMETER','N','',R.SC.PARAMETER,'','',ER)     ;* BG_100014262
    IF ER THEN
        E ='SC.RTN.MISS.F.SC.PARAMETER.10':@FM:ID.COMPANY
        GOSUB FATAL.ERR
    END
    SETT.METHOD = R.SC.PARAMETER<SC.PARAM.SETTLE.METHOD>
    CCY.MKT = R.SC.PARAMETER<SC.PARAM.DEFAULT.CCY.MARKET>

    SERVICE.BASED = ''
    IF BATCH.INFO<3> = "SC.BUILD.SECURITY.TRANS" THEN
        SERVICE.BASED = 1
        FN.SC.SETT.POS.TRANS.CONCAT = 'F.SC.SETT.POS.TRANS.CONCAT'
        F.SC.SETT.POS.TRANS.CONCAT = ''
        CALL OPF(FN.SC.SETT.POS.TRANS.CONCAT, F.SC.SETT.POS.TRANS.CONCAT)
    END

* BG_100002242 E
    GOSUB SET.SC.SETTLEMENT.VARIABLES   ;* Assign values to SC.SETTLEMENT based on the calling application and process required.

* GB0100571 /S
    GOSUB BUILD.SEC.POS.ID.LIST
* GB0100571 /E

    GOSUB GET.LIST.SC.SETTLEMENT

    RETURN
*******************
CHECK.AGGREGATION:
*****************
    VALID.PRODUCT     = ''
    PRODUCT.INSTALLED = ''
    COMPANY.HAS.PRODUCT = ''
    ERROR.TEXT        = ''
    CALL EB.VAL.PRODUCT('SP', VALID.PRODUCT, PRODUCT.INSTALLED, COMPANY.HAS.PRODUCT, ERROR.TEXT)
    AGGREGATION = ''
    IF COMPANY.HAS.PRODUCT THEN
        R.SP.AGGR = '' ; F.SP.AGGREGATION = ''
        AGG.ERR = ''
        CALL F.READ('F.SP.AGGREGATION',ID.NEW,R.SP.AGGR,F.SP.AGGREGATION,AGG.ERR)
        IF R.SP.AGGR<SP.AGGR.RECON.KEY> THEN
            AGGREGATION = 1
        END
    END

    RETURN
*------------
MAIN.PROCESS:
*------------

    BEGIN CASE
        CASE PROCESS = "INS"      ;* Settlement record is being created
            GOSUB INS.SC.SETTLEMENT
            IF NOT(AGGREGATION) THEN
                GOSUB INS.SC.MT548.MATCH.QUEUE
            END
            SETT.SEQ = FIELD(ID.SC.SETTLEMENT,'.',2)

        CASE PROCESS = "REV"      ;* Settlement record is being reversed
            GOSUB REV.SC.SETTLEMENT
            IF NOT(AGGREGATION) THEN
                GOSUB REV.SC.MT548.MATCH.QUEUE
            END
        CASE PROCESS = "CHG"      ;* Calling transaction has changed
            GOSUB CHG.SC.SETTLEMENT

    END CASE

    RETURN

*-----------------
INS.SC.SETTLEMENT:
*-----------------

* For each security involved in the transaction create a settlement
* record.

    TOT.NO.OF.SEC = DCOUNT(SECURITY.NUMBER,VM)
    YNEXT.ID = ""
    IF SERVICE.BASED THEN
        YNEXT.ID = ".":SETT.SEQ
    END
    IF TOT.NO.OF.SEC > 1 THEN
        YNEXT.ID = "." : FIELD(YNEXT.ID,".",2) + 1
    END
    FOR I.SEC = 1 TO TOT.NO.OF.SEC
        * GB0100718 /S
        * Block creation of settlements with zero nominal and zero amounts
        *
        * BG_100008213  - Check prevents the creation of SC.SETTLEMENT for entitlements from short positions      IF SUM(BROKER.NOM.OUTS<1,I.SEC>) + SUM(CUST.NOM.OUTS<1,I.SEC>) + SUM(BROKER.AMT.OUTS<1,I.SEC>) + SUM(CUST.AMT.OUTS<1,I.SEC>) # 0 THEN
        * BG_100008213 - INSTEAD
        *CI_10032018 S
        ALLOW.SHORT.FLAG = 0
        * build string of all broker/customer nominals/amounts
        TEST.STR = BROKER.NOM.OUTS<1,I.SEC>:VM:CUST.NOM.OUTS<1,I.SEC>:VM:BROKER.AMT.OUTS<1,I.SEC>   ;* CI_10036655
        TEST.STR:= VM:CUST.AMT.OUTS<1,I.SEC>      ;* CI_10036655
        IF BORROW.AMT OR LENT.AMT THEN  ;* CI_10036655 s
            * there's a borrow or lent amount so create sc.settlement record
            ALLOW.SHORT.FLAG = 1
        END
        IF ALLOW.SHORT.FLAG = 0 THEN
            * test every broker/customer settlement figure to see if there's a value
            * if there is then we should create sc.settlement record.
            LOOP
                REMOVE TEST.BIT FROM TEST.STR SETTING MORE.TESTS
            WHILE TEST.BIT:MORE.TESTS AND ALLOW.SHORT.FLAG = 0
                IF TEST.BIT THEN
                    ALLOW.SHORT.FLAG = 1
                END
            REPEAT
        END         ;* CI_10036655 e
        *CI_10032018 E
        IF ALLOW.SHORT.FLAG OR (SUM(BROKER.NOM.OUTS<1,I.SEC>) + SUM(CUST.NOM.OUTS<1,I.SEC>) + SUM(BROKER.AMT.OUTS<1,I.SEC>) + SUM(CUST.AMT.OUTS<1,I.SEC>) + BORROW.AMT + LENT.AMT # 0) THEN   ;*CI_10032018 S/E ; * CI_10036506
            * GB01000718 /E
            YSEC.NO = SECURITY.NUMBER<1,I.SEC>
            * GB0100432 S
            YDEP.NO = DEPOSITORY<1,I.SEC>
            * GB0100432 E
            GOSUB READ.SC.SETTLEMENT
            GOSUB UPDATE.SC.SETTLEMENT
            GOSUB UPDATE.CONCAT.FILES
        END ELSE
            IF APPLICATION EQ 'ENTITLEMENT' THEN
                SAVE.LOCAL1 = LOCAL1
                LOCAL1 = ''
                CALL SC.SETT.ACCOUNTING(SAO.Y.N)
                LOCAL1 = SAVE.LOCAL1
            END
        END
    NEXT I.SEC

    RETURN


*-----------------------
INS.SC.MT548.MATCH.QUEUE:
*-----------------------
* For each security involved in the transaction create a SC.MT548.MATCH.QUEUE
* record.

    R.SC.MT548.MATCH.QUEUE = '' ; ER = ''
    IF R.SC.PARAMETER<SC.PARAM.PROCESS.MT548.IN> EQ 'YES' AND ID.SETT[1,6] NE 'DIARSC' AND ID.SETT[1,6] NE 'POSTSC' THEN
        GOSUB UPDATE.AUDIT.SC.MT548.MATCH.QUEUE
        CALL F.WRITE('F.SC.MT548.MATCH.QUEUE$NAU',ID.SC.SETTLEMENT,R.SC.MT548.MATCH.QUEUE)
    END
    RETURN


*-----------------
REV.SC.SETTLEMENT:
*-----------------

* If the original transaction has been reversed...

* Delete all the SC.SETTLEMENT records pertaining to that transaction
* in the inau file.

*GB0100535 /S

    IF SERVICE.BASED THEN
        CALL F.READ(FN.SC.SETT.POS.TRANS.CONCAT, TRANS.KEY.IN.SERVICE, R.SC.SETT.CONCAT, F.SC.SETT.POS.TRANS.CONCAT, ER)

        CALL F.READ('F.SECURITY.TRANS', TRANS.KEY.IN.SERVICE, R.SECURITY.TRANS, F.SECURITY.TRANS, ER)

        IF FIELD(R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT>,"-",2) MATCHES '999':VM:'777' THEN
            * Broker / Depo trans record need not be processed
            RETURN
        END

        CALL F.READ(FN.SC.SETTLEMENT$NAU,R.SC.SETT.CONCAT,R.SC.SETTLEMENT,F.SC.SETTLEMENT$NAU,ETEXT)
        IF NOT(ETEXT) THEN
            LIST.SC.SETTLEMENT$NAU = R.SC.SETT.CONCAT
        END
        CALL F.READ(FN.SC.SETTLEMENT,R.SC.SETT.CONCAT,R.SC.SETTLEMENT,F.SC.SETTLEMENT,ETEXT)
        IF NOT(ETEXT) THEN
            LIST.SC.SETTLEMENT = R.SC.SETT.CONCAT
        END
    END

    ID.NEW.HOLD = ID.NEW
*Lines removed CI_10038182
    LIST.TEMP = LIST.SC.SETTLEMENT$NAU<1>
    LOOP
        REMOVE ID.SC.SETTLEMENT FROM LIST.TEMP SETTING MORE.SETT
    WHILE MORE.SETT:ID.SC.SETTLEMENT DO

        * Call SC.SETT.ACCOUNTING to reverse out the entries settled so far
        * It will also delete SC.SETT.ENTRIES & SC.SETT.ENTRIES.ORG

        ID.NEW = ID.SC.SETTLEMENT

        * EN_10000088 S
        * Adding parameter to SC.SETT.ACCOUNTING.  Overrides will not
        * be suppressed to a call from here.

        CALL SC.SETT.ACCOUNTING(SAO.Y.N)
        IF TEXT EQ 'NO' THEN  ;* CI_10045705 S
            GOSUB PGM.END
        END         ;* CI_10045705 E

        * EN_10000088 E

        CALL F.DELETE ("F.SC.SETTLEMENT$NAU", ID.SC.SETTLEMENT)
        GOSUB REV.CONCAT.FILES

    REPEAT


* Remove all the SC.SETTLEMENT records pertaining to that transaction
* from the live file to the history file.

    LIST.TEMP = LIST.SC.SETTLEMENT<1>
    LOOP
        REMOVE ID.SC.SETTLEMENT FROM LIST.TEMP SETTING MORE.SETT
    WHILE MORE.SETT:ID.SC.SETTLEMENT DO

        * Call SC.SETT.ACCOUNTING to reverse out the entries settled so far
        * It will also delete SC.SETT.ENTRIES & SC.SETT.ENTRIES.ORG

        ID.NEW = ID.SC.SETTLEMENT
        * Lines removed CI_10038182
        * EN_10000088 S
        * Adding parameter to SC.SETT.ACCOUNTING.  Overrides will not
        * be suppressed to a call from here.

        CALL SC.SETT.ACCOUNTING(SAO.Y.N)          ;* CI_10039279 S/E
        IF TEXT EQ 'NO' THEN  ;* CI_10045705 S
            GOSUB PGM.END
        END         ;* CI_10045705 S

        GOSUB MOVE.TO.SC.SETTLEMENT$HIS
        GOSUB REV.CONCAT.FILES
    REPEAT
* One line removed CI_10038182
    ID.NEW = ID.NEW.HOLD
*GB0100535 /E
    RETURN

*-----------------------
REV.SC.MT548.MATCH.QUEUE:
*------------------------

    IF R.SC.PARAMETER<SC.PARAM.PROCESS.MT548.IN> EQ 'YES' AND ID.SETT[1,6] NE 'DIARSC' AND ID.SETT[1,6] NE 'POSTSC' THEN

        CALL F.READ('F.SC.MT548.MATCH.QUEUE$NAU',ID.SETT,R.SC.MT548.MATCH.QUEUE,F.SC.MT548.MATCH.QUEUE,ERR)
        IF NOT(ERR) THEN
            CALL F.DELETE ("F.SC.MT548.MATCH.QUEUE$NAU",ID.SETT)
        END

        RETRY = ""
        CALL F.READU("F.SC.MT548.MATCH.QUEUE",ID.SETT,R.SC.MT548.MATCH.QUEUE,F.SC.MT548.MATCH.QUEUE,ERR1,RETRY)
        IF NOT(ERR1) THEN
            GOSUB MOVE.TO.SC.MT548.MATCH.QUEUE.HIS
        END ELSE
            CALL F.RELEASE('F.SC.MT548.MATCH.QUEUE',ID.SETT,F.SC.MT548.MATCH.QUEUE)
        END
    END

    RETURN
*-----------------
CHG.SC.SETTLEMENT:
*-----------------

* If the original transaction has been changed...

* Note: Change in Stock settlement happens only for SEC.TRADE
* Note: Change in Cash settlement happens only for SEC.TRADE
* and SECURITY.TRANSFER

* Find out if settlement has taken place

* If not, reverse the previous entries and input the new ones

* If settlement has already taken place, update the settlement
* record and the 4 files - spos, strans, ssc, sst accordingly.

* If the settlement record already exists for a security.
* For eg: It was created by one of the entitlements of a corporate
* action and you are now updating it from another entitlement of the
* same corporate action which is being authorised for the first time.

    RETURN

*----------------
REV.CONCAT.FILES:
*----------------

* Update the live file SC.SETTLE.CUST
    ID.SC.SETTLE.CUST = ID.SC.SETTLEMENT
    GOSUB READ.SC.SETTLE.CUST
* delete the SC.SETTLE.CUST
    CALL F.DELETE(FN.SC.SETTLE.CUST,ID.SC.SETTLE.CUST)
    IF SERVICE.BASED THEN
        CALL F.DELETE(FN.SC.SETT.POS.TRANS.CONCAT,TRANS.KEY.IN.SERVICE)
    END
    RETURN

*-------------------------
MOVE.TO.SC.SETTLEMENT$HIS:
*-------------------------

* Move the SC.SETTLEMENT records pertaining to the reversed
* transactions to the history file.

    RETRY = ""
    CALL F.READU("F.SC.SETTLEMENT",ID.SC.SETTLEMENT,R.SC.SETTLEMENT,F.SC.SETTLEMENT,ER,RETRY)

* If the Settlement record is generated either from SEC.TRADE or SECURITY.TRANSFER, generate a
* MT544-547 outward Cancellation delivery advice for the Customer
    IF ID.NEW[1,4] EQ 'SCTR' OR ID.NEW[1,4] EQ 'SECT' THEN
        DIM SAVE.R.NEW(C$SYSDIM)
        MAT SAVE.R.NEW = MAT R.NEW
        MATPARSE R.NEW FROM R.SC.SETTLEMENT

        REV.FLAG = 1
        CALL SC.SETTLEMENT.DELIVERY(REV.FLAG)

        MATBUILD R.SC.SETTLEMENT FROM R.NEW
        MAT R.NEW = MAT SAVE.R.NEW
    END

    CALL F.DELETE ("F.SC.SETTLEMENT", ID.SC.SETTLEMENT)
    ID.SC.SETTLEMENT$HIS = ID.SC.SETTLEMENT:";":R.SC.SETTLEMENT<SC.SETT.CURR.NO>
    GOSUB UPDATE.AUDIT.SC.SETTLEMENT
    CALL F.WRITE("F.SC.SETTLEMENT$HIS",ID.SC.SETTLEMENT$HIS,R.SC.SETTLEMENT)

    RETURN
*--------------------------------
MOVE.TO.SC.MT548.MATCH.QUEUE.HIS:
*--------------------------------
    ID.SETT$HIS = ""
    CALL F.DELETE ("F.SC.MT548.MATCH.QUEUE", ID.SETT)
    ID.SETT$HIS = ID.SETT:";":R.SC.MT548.MATCH.QUEUE<SC.MQE.CURR.NO>
    GOSUB UPDATE.AUDIT.SC.MT548.MATCH.QUEUE
    CALL F.WRITE("F.SC.MT548.MATCH.QUEUE$HIS",ID.SETT$HIS,R.SC.MT548.MATCH.QUEUE)

    RETURN

*------------------
READ.SC.SETTLEMENT:
*------------------

* Check if an SC.SETTLEMENT record exist for this particular security
* in this particular transaction otherwise create one with an
* appropriate id. when??
    IF SERVICE.BASED THEN
        ID.SC.SETTLEMENT = ID.NEW:'*':SESSION.NO:YNEXT.ID
        R.SC.SETTLEMENT = ""
        YNEXT.ID = "." : FIELD(YNEXT.ID,".",2) + 1
        RETURN
    END
    ID.POS = ""
* GB0100333 /S corrected dynamic area values which were both set to field 2
    LOCATE YSEC.NO IN LIST.SC.SETTLEMENT$NAU<2,1> SETTING ID.POS THEN
        ID.SC.SETTLEMENT = LIST.SC.SETTLEMENT$NAU<1,ID.POS>
        GOSUB READ.SC.SETTLEMENT$NAU
    END ELSE
        LOCATE YSEC.NO IN LIST.SC.SETTLEMENT<2,1> SETTING ID.POS THEN
            ID.SC.SETTLEMENT = LIST.SC.SETTLEMENT<1,ID.POS>
            GOSUB F.READ.SC.SETTLEMENT
        END ELSE
            ID.SC.SETTLEMENT = ID.SETT:YNEXT.ID
            R.SC.SETTLEMENT = ""
            YNEXT.ID = "." : FIELD(YNEXT.ID,".",2) + 1
        END
    END
* GB0100333 /E

    RETURN

*----------------------
GET.LIST.SC.SETTLEMENT:
*----------------------

* Get a list of all the SC.SETTLEMENT records which have
* been created by this transaction.

    LIST.SC.SETTLEMENT = ""
    LIST.SC.SETTLEMENT$NAU = ""
    ID.SETT = ID.NEW
    SEC.NO.TMP = ""
    YNEXT.ID = ""

    IF SERVICE.BASED THEN
        NO.SECS = 2
        RETURN
    END
    NO.SECS = 0
    IF ID.SETT[1,6] EQ 'DIARSC' THEN
        NO.SECS = DCOUNT(R.NEW(SC.ENT.SEC.NO),VM)
    END

    IF ID.SETT[1,6] EQ 'POSTSC' THEN    ;* CI_10048158 S
        POST.SEC.LIST = R.NEW(SC.PST.SECURITY.NO)
        * Form a unique list of security ids
        UNIQUE.POST.SEC.LIST = ''
        LOOP
            REMOVE POST.SEC.NO FROM POST.SEC.LIST SETTING MORE.SEC
        WHILE POST.SEC.NO : MORE.SEC DO
            LOCATE POST.SEC.NO IN UNIQUE.POST.SEC.LIST<1> SETTING POST.SEC.POS ELSE
                UNIQUE.POST.SEC.LIST<-1> = POST.SEC.NO
            END
        REPEAT
        NO.SECS = 2 * DCOUNT(UNIQUE.POST.SEC.LIST,FM)
    END   ;* CI_10048158 E

    CALL F.READV(FN.SC.SETTLEMENT$NAU,ID.SETT,SEC.NO.TMP,SC.SETT.SECURITY.NUMBER,F.SC.SETTLEMENT$NAU,ETEXT)
    IF ETEXT = "" THEN
        LIST.SC.SETTLEMENT$NAU<1> = ID.SETT
        LIST.SC.SETTLEMENT$NAU<2> = SEC.NO.TMP
    END ELSE
        IF NO.SECS > 1 THEN
            GOSUB GET.LIST.SC.SETTLEMENT.I
        END
    END

    CALL F.READV(FN.SC.SETTLEMENT,ID.SETT,SEC.NO.TMP,SC.SETT.SECURITY.NUMBER,F.SC.SETTLEMENT,ETEXT)
    IF ETEXT = "" THEN
        LIST.SC.SETTLEMENT<1> = ID.SETT
        LIST.SC.SETTLEMENT<2> = SEC.NO.TMP
    END ELSE
        IF NO.SECS > 1 THEN
            GOSUB GET.LIST.SC.SETTLEMENT.2
        END
    END

    RETURN
*------------------------
GET.LIST.SC.SETTLEMENT.I:
*------------------------
    ID.SEQ = 0 ; I = 0
    LOOP
        ID.SEQ += 1
        ID.SC.SETTLEMENT = ID.SETT:".":ID.SEQ
        CALL F.READV(FN.SC.SETTLEMENT$NAU,ID.SC.SETTLEMENT,SEC.NO.TMP,SC.SETT.SECURITY.NUMBER,F.SC.SETTLEMENT$NAU,ETEXT)
    UNTIL ID.SEQ > NO.SECS DO
        IF ETEXT THEN
            CONTINUE
        END
        I += 1
        LIST.SC.SETTLEMENT$NAU<1,I> = ID.SC.SETTLEMENT
        LIST.SC.SETTLEMENT$NAU<2,I> = SEC.NO.TMP
    REPEAT

    YNEXT.ID = ".":ID.SEQ
    RETURN
*-------------------------
GET.LIST.SC.SETTLEMENT.2:
*-------------------------
    ID.SEQ = 0 ; I = 0
    LOOP
        ID.SEQ += 1
        ID.SC.SETTLEMENT = ID.SETT:".":ID.SEQ
        CALL F.READV(FN.SC.SETTLEMENT,ID.SC.SETTLEMENT,SEC.NO.TMP,SC.SETT.SECURITY.NUMBER,F.SC.SETTLEMENT,ETEXT)
    UNTIL ID.SEQ > NO.SECS DO
        IF ETEXT THEN
            CONTINUE
        END
        I += 1
        LIST.SC.SETTLEMENT<1,I> = ID.SC.SETTLEMENT
        LIST.SC.SETTLEMENT<2,I> = SEC.NO.TMP
    REPEAT

    IF ID.SEQ > FIELD(YNEXT.ID,".",2) THEN
        YNEXT.ID = ".":ID.SEQ
    END
    RETURN
*--------------------
UPDATE.SC.SETTLEMENT:
*--------------------

    IF R.SC.SETTLEMENT = "" THEN
        GOSUB NEW.SC.SETTLEMENT
    END ELSE
        GOSUB EXISTING.SC.SETTLEMENT
    END
* CI_10008953 S
    R.SC.SETTLEMENT<SC.SETT.TOTAL.NOM.SETTLED> = SUM(R.SC.SETTLEMENT<SC.SETT.BR.NOM.SETTLED>)
    R.SC.SETTLEMENT<SC.SETT.TOTAL.NOM.REVERSED> = SUM(R.SC.SETTLEMENT<SC.SETT.BR.REVERSE.NOM>)
    R.SC.SETTLEMENT<SC.SETT.NOMINAL.TO.SETTLE> = SUM(R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND>)
    R.SC.SETTLEMENT<SC.SETT.NOMINAL.TO.REVERSE> = SUM(R.SC.SETTLEMENT<SC.SETT.CU.REVERSE.NOM>)
    R.SC.SETTLEMENT<SC.SETT.BRK.AMT.SETTLED> = SUM(R.SC.SETTLEMENT<SC.SETT.BR.AMT.SETTLED>)
    R.SC.SETTLEMENT<SC.SETT.BRK.AMT.REVERSED> = SUM(R.SC.SETTLEMENT<SC.SETT.BR.REVERSE.AMT>)
    R.SC.SETTLEMENT<SC.SETT.CUS.AMT.SETTLED> = SUM(R.SC.SETTLEMENT<SC.SETT.CU.AMT.SETTLED>)
    R.SC.SETTLEMENT<SC.SETT.CUS.AMT.REVERSED> = SUM(R.SC.SETTLEMENT<SC.SETT.CU.REVERSE.AMT>)
* CI_10008953 E

    GOSUB UPDATE.COUNTERPARTY.LIMITS
    GOSUB WRITE.SC.SETTLEMENT

    RETURN

*-----------------
NEW.SC.SETTLEMENT:
*-----------------

* If no SC.SETTLEMENT record exists for this particular security
* in this particular transaction, populate all the necessary values.

    R.SC.SETTLEMENT<SC.SETT.PARENT.TXN.ID> = PARENT.TXN.ID  ;* EN_10002368/S/E
    R.SC.SETTLEMENT<SC.SETT.THREAD.KEY> = THREAD.KEY        ;* BG_100014693
*EN_10002354 Start
    R.SC.SETTLEMENT<SC.SETT.BW.AMT.OUTSTAND> = BORROW.AMT
    R.SC.SETTLEMENT<SC.SETT.LT.AMT.OUTSTAND> = LENT.AMT
*EN_10002354 End
    R.SC.SETTLEMENT<SC.SETT.SECURITY.NUMBER> = SECURITY.NUMBER<1,I.SEC>
    R.SC.SETTLEMENT<SC.SETT.DEPOSITORY> = DEPOSITORY<1,I.SEC>
    R.SC.SETTLEMENT<SC.SETT.TRADE.DATE> = TRADE.DATE
    R.SC.SETTLEMENT<SC.SETT.VALUE.DATE> = VALUE.DATE
    R.SC.SETTLEMENT<SC.SETT.TRADE.CCY> = TRADE.CCY
    R.SC.SETTLEMENT<SC.SETT.TRANS.CODE> = SETT.TRANS.CODE<1,I.SEC>

    R.SC.SETTLEMENT<SC.SETT.BROKER.NO> = BROKER.NO<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.BROKER.NO>

    R.SC.SETTLEMENT<SC.SETT.BR.DEL.INSTR> = DEL.INSTR<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.BR.DEL.INSTR>

* GB0100571 /S

    IF STOCK.CASH = 'STOCK' THEN
        R.SC.SETTLEMENT<SC.SETT.TOTAL.NOMINAL> = SUM(BROKER.NOM.OUTS<1,I.SEC>)

        * EN_10000088 S
        * Summing up the Broker side for the SECURITY in case of POSITION.TRANSFER
        IF APPLICATION EQ 'POSITION.TRANSFER' THEN
            R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND> = SUM(BROKER.NOM.OUTS<1,I.SEC>)
        END ELSE

            * EN_10000088 E

            R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND> = BROKER.NOM.OUTS<1,I.SEC>
        END         ;* EN_10000088 S/E

        CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND>
        IF APPLICATION EQ 'POSITION.TRANSFER' AND (DEPOSITORY<1,I.SEC> = R.NEW(SC.PST.DEPOSITORY.TO)) AND (CUST.PORTFOLIO<1,I.SEC> = R.NEW(SC.PST.SECURITY.ACCT)<1,I.SEC>) THEN
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> = SUM(CUST.NOM.OUTS<1,I.SEC>)
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> = CUST.NOM.OUTS<1,I.SEC>
        END
        CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND>

        R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND> = ''
        R.SC.SETTLEMENT<SC.SETT.BR.EXPOSURE> = '' ;* CI_10005687
        R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND> = ''
        R.SC.SETTLEMENT<SC.SETT.TOTAL.BROKER.AMT> = ''
        R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> = ''

    END ELSE

        R.SC.SETTLEMENT<SC.SETT.TOTAL.NOMINAL> = ''
        R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND> = ''
        R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> = ''

        IF STOCK.CASH = 'BOTH' THEN
            R.SC.SETTLEMENT<SC.SETT.TOTAL.NOMINAL> = SUM(BROKER.NOM.OUTS<1,I.SEC>)

            R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND> = BROKER.NOM.OUTS<1,I.SEC>
            CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND>

            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> = CUST.NOM.OUTS<1,I.SEC>
            CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND>

        END

        IF ID.NEW[1,4] EQ 'DIAR' THEN   ;* BG_100009749d S
            R.SC.SETTLEMENT<SC.SETT.TOTAL.BROKER.AMT> = SUM(BROKER.AMT.OUTS<1,I.SEC>)
            R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> = SUM(CUST.AMT.OUTS<1,I.SEC>)
        END ELSE    ;* BG_100009749d E
            IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
                IF SUM(BROKER.AMT.OUTS<1,I.SEC>) LE 0 THEN
                    YSIGN = -1
                END ELSE
                    YSIGN = 1
                END
                R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> = -SUM(CUST.AMT.OUTS<1,I.SEC>)
            END ELSE
                IF SUM(BROKER.AMT.OUTS<1,I.SEC>) LE 0 THEN
                    YSIGN = 1
                END ELSE
                    YSIGN = -1
                END
                R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> = SUM(CUST.AMT.OUTS<1,I.SEC>)
            END
            R.SC.SETTLEMENT<SC.SETT.TOTAL.BROKER.AMT> = YSIGN * SUM(BROKER.AMT.OUTS<1,I.SEC>)       ;* CI_10028961 S/E
        END         ;* BG_100009749d S/E

        MAX.BROKER = DCOUNT(BROKER.AMT.OUTS<1,I.SEC>, SM)
        FOR BROKER.COUNT = 1 TO MAX.BROKER
            GOSUB NEW.SC.SETTLEMENT.I
        NEXT BROKER.COUNT

        MAX.CUSTOMER = DCOUNT(CUST.AMT.OUTS<1,I.SEC>, SM)
        FOR CUSTOMER.COUNT = 1 TO MAX.CUSTOMER
            GOSUB NEW.SC.SETTLEMENT.2
        NEXT CUSTOMER.COUNT

    END

    R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO> = CUST.PORTFOLIO<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO>

* GB0101512/S
* Need to update CU.AUTO.SETT too - Lately introduced!!!
    R.SC.SETTLEMENT<SC.SETT.CU.AUTO.SETT> = CUST.AUTO.SETT<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.CU.AUTO.SETT>
* GB0101512/E
* GLOBUS_EN_10000419 s
    R.SC.SETTLEMENT<SC.SETT.BR.AUTO.SETT> = BROK.AUTO.SETT<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.BR.AUTO.SETT>
* GLOBUS_EN_10000419 e
    R.SC.SETTLEMENT<SC.SETT.CU.NOMINEE> = CUST.NOMINEE<1,I.SEC>
    CONVERT SM TO VM IN R.SC.SETTLEMENT<SC.SETT.CU.NOMINEE>

* Update the GEN.SETT.DEL flag in SC.SETTLEMENT record
    IF ID.NEW[1,4] EQ 'SCTR' OR ID.NEW[1,4] EQ 'SECT' THEN
        NO.OF.CUST = DCOUNT(R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO>,VM)
        FOR I = 1 TO NO.OF.CUST
            CUST.NO = FIELD(R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO, I>, '-', 1)
            CALL F.READ(FN.CUSTOMER.SECURITY, CUST.NO, R.CUST.SECURITY, F.CUSTOMER.SECURITY, CUS.ER)
            R.SC.SETTLEMENT<SC.SETT.GEN.SETT.DEL, I> = R.CUST.SECURITY<SC.CSC.GEN.SETT.DEL>
        NEXT I
    END

    GOSUB UPDATE.AUDIT.SC.SETTLEMENT

    RETURN
*--------------------
NEW.SC.SETTLEMENT.I:
*--------------------
* EN_10001266 - START ; * Deleting contents to this CD and reqriting in CI_10005687
* CI_10005687 - START
    EXP.AMT = ''
    IF TRADE.CCY NE LCCY THEN
        MY.AMT = BROKER.AMT.OUTS<1,I.SEC, BROKER.COUNT>
        EXCH.RATE = '' ; AMOUNT.LCY = ''
        CALL MIDDLE.RATE.CONV.CHECK(MY.AMT,TRADE.CCY,EXCH.RATE,'1',AMOUNT.LCY,'','')
        EXP.AMT = AMOUNT.LCY
    END ELSE
        EXP.AMT = BROKER.AMT.OUTS<1,I.SEC, BROKER.COUNT>
    END
    R.SC.SETTLEMENT<SC.SETT.BR.EXPOSURE, BROKER.COUNT> = ABS(EXP.AMT) ;* CI_10005687
* CI_10005687 - END
* EN_10001266 - END
    IF ID.NEW[1,4] EQ 'DIAR' THEN       ;* BG_100009749d S
        R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND, BROKER.COUNT> = BROKER.AMT.OUTS<1,I.SEC, BROKER.COUNT>
    END ELSE        ;* BG_100009749d E
        R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND, BROKER.COUNT> = YSIGN * BROKER.AMT.OUTS<1,I.SEC, BROKER.COUNT>         ;* CI_10028961 S/E
    END   ;* BG_100009749d S/E
    RETURN
*--------------------
NEW.SC.SETTLEMENT.2:
*--------------------
    IF ID.NEW[1,4] EQ 'DIAR' THEN       ;* BG_100009749d S
        R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND, CUSTOMER.COUNT> = CUST.AMT.OUTS<1,I.SEC, CUSTOMER.COUNT>
    END ELSE        ;* BG_100009749d E
        IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND, CUSTOMER.COUNT> = -CUST.AMT.OUTS<1,I.SEC, CUSTOMER.COUNT>
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND, CUSTOMER.COUNT> = CUST.AMT.OUTS<1,I.SEC, CUSTOMER.COUNT>
        END
    END   ;* BG_100009749d S/E

*
* GB0100329
* CU.AMT.ACY was trying to pick up the value in CU.ACC.CCY, but that part of
* code was wriiten after the CU.XRATE.ACY, so it couldn't track it down
* immediately. So, in the place of Enrichment we had "RECORD NOT FOUND" against
* all the fields of CU.AMT.ACY.
*

    R.SC.SETTLEMENT<SC.SETT.CU.ACC.CCY, CUSTOMER.COUNT> = CUST.ACCOUNT.CCY<1,I.SEC, CUSTOMER.COUNT>

    IF ID.NEW[1,4] EQ 'DIAR' THEN       ;* BG_100009749d S
        IF CUST.AMT.OUTS<1,I.SEC, CUSTOMER.COUNT> GE 0 THEN
            * This condition is because CUST.AMT.ACY will be a absolute value.Hence obtain sign from CUST.AMT.OUTS.
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.ACY, CUSTOMER.COUNT> = CUST.AMT.ACY<1,I.SEC, CUSTOMER.COUNT>
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.ACY, CUSTOMER.COUNT> = -CUST.AMT.ACY<1,I.SEC, CUSTOMER.COUNT>
        END
    END ELSE        ;* BG_100009749d E
        IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.ACY, CUSTOMER.COUNT> = -CUST.AMT.ACY<1,I.SEC, CUSTOMER.COUNT>
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.CU.AMT.ACY, CUSTOMER.COUNT> = CUST.AMT.ACY<1,I.SEC, CUSTOMER.COUNT>
        END
        R.SC.SETTLEMENT<SC.SETT.CU.XRATE.ACY, CUSTOMER.COUNT> = CUST.EXCH.RATE<1,I.SEC, CUSTOMER.COUNT>
    END   ;* BG_100009749d S/E
    RETURN
*----------------------
EXISTING.SC.SETTLEMENT:
*----------------------

* If the settlement record already exists for a security.
* For eg: It was created by one of the entitlements of a corporate
* action and you are now updating it from another entitlement of the
* same corporate action which is being authorised for the first time.

* GB0100571 /S Add logic for STOCK.CASH checking

    MAX.BROKER = DCOUNT(BROKER.NO<1,I.SEC>,SM)
    FOR I.BR = 1 TO MAX.BROKER
        GOSUB EXISTING.SC.SETTLEMENT.I
    NEXT I.BR

    MAX.CUST = DCOUNT(CUST.PORTFOLIO<1,I.SEC>,SM)
    FOR I.CU = 1 TO MAX.CUST
        GOSUB EXISTING.SC.SETTLEMENT.2
    NEXT I.CU
* GB0100571 /E

    GOSUB UPDATE.AUDIT.SC.SETTLEMENT

    RETURN
*-------------------------
EXISTING.SC.SETTLEMENT.I:
*-------------------------
    LOCATE BROKER.NO<1,I.SEC,I.BR> IN R.SC.SETTLEMENT<SC.SETT.BROKER.NO,1> BY "AR" SETTING BR.POS THEN

        IF STOCK.CASH = 'STOCK' THEN
            R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND,BR.POS> += BROKER.NOM.OUTS<1,I.SEC,I.BR>
        END ELSE
            IF STOCK.CASH = 'BOTH' THEN
                R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND,BR.POS> += BROKER.NOM.OUTS<1,I.SEC,I.BR>
            END

            * EN_10001266 - START ; * Deleting contents of this CD and re-writing in CI_10005687
            * CI_10005687 - START
            EXP.AMT = ''
            IF TRADE.CCY NE LCCY THEN
                MY.AMT = BROKER.AMT.OUTS<1,I.SEC, I.BR>
                EXCH.RATE = '' ; AMOUNT.LCY = ''
                CALL MIDDLE.RATE.CONV.CHECK(MY.AMT,TRADE.CCY,EXCH.RATE,'1',AMOUNT.LCY,'','')
                EXP.AMT = AMOUNT.LCY
            END ELSE
                EXP.AMT = BROKER.AMT.OUTS<1,I.SEC, I.BR>
            END
            R.SC.SETTLEMENT<SC.SETT.BR.EXPOSURE, BR.POS> = ABS(EXP.AMT)         ;* CI_10005687
            * CI_10005687 - END
            * EN_10001266 - END
            IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
                R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND,BR.POS> += BROKER.AMT.OUTS<1,I.SEC,I.BR>
            END ELSE
                R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND,BR.POS> -= BROKER.AMT.OUTS<1,I.SEC,I.BR>
            END

        END

    END ELSE

        INS BROKER.NO<1,I.SEC,I.BR> BEFORE R.SC.SETTLEMENT<SC.SETT.BROKER.NO,BR.POS>      ;* GB0100333 ",0" removed
        INS DEL.INSTR<1,I.SEC,I.BR> BEFORE R.SC.SETTLEMENT<SC.SETT.BR.DEL.INSTR,BR.POS>   ;* GB0100333 ",0" removed
        INS '' BEFORE R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND,BR.POS> ;* GB0100333 ",0" removed
        INS '' BEFORE R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND,BR.POS> ;* GB0100333 ",0" removed
        INS '' BEFORE R.SC.SETTLEMENT<SC.SETT.BR.EXPOSURE,BR.POS>     ;* CI_10005687

        IF STOCK.CASH = 'STOCK' THEN
            R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND,BR.POS> = BROKER.NOM.OUTS<1,I.SEC,I.BR>
        END ELSE
            IF STOCK.CASH = 'BOTH' THEN
                R.SC.SETTLEMENT<SC.SETT.BR.NOM.OUTSTAND,BR.POS> = BROKER.NOM.OUTS<1,I.SEC,I.BR>
            END

            * EN_10001266 - START ; * Deleting contents of this CD and rewriting in CI_10005687
            EXP.AMT = ''
            IF TRADE.CCY NE LCCY THEN
                MY.AMT = BROKER.AMT.OUTS<1,I.SEC, BR.POS>
                EXCH.RATE = '' ; AMOUNT.LCY = ''
                CALL MIDDLE.RATE.CONV.CHECK(MY.AMT,TRADE.CCY,EXCH.RATE,'1',AMOUNT.LCY,'','')
                EXP.AMT = AMOUNT.LCY
            END ELSE
                EXP.AMT = BROKER.AMT.OUTS<1,I.SEC, BR.POS>
            END
            R.SC.SETTLEMENT<SC.SETT.BR.EXPOSURE, BR.POS> = ABS(EXP.AMT)         ;* CI_10005687
            * CI_10005687 - END
            * EN_10001266 - END
            IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
                R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND,BR.POS> = BROKER.AMT.OUTS<1,I.SEC,I.BR>
            END ELSE
                R.SC.SETTLEMENT<SC.SETT.BR.AMT.OUTSTAND,BR.POS> = -BROKER.AMT.OUTS<1,I.SEC,I.BR>
            END

        END

    END

    IF STOCK.CASH = 'STOCK' THEN
        R.SC.SETTLEMENT<SC.SETT.TOTAL.NOMINAL> += BROKER.NOM.OUTS<1,I.SEC,I.BR>
    END ELSE
        IF STOCK.CASH = 'BOTH' THEN
            R.SC.SETTLEMENT<SC.SETT.TOTAL.NOMINAL> += BROKER.NOM.OUTS<1,I.SEC,I.BR>
        END

        IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
            R.SC.SETTLEMENT<SC.SETT.TOTAL.BROKER.AMT> += BROKER.AMT.OUTS<1,I.SEC,I.BR>
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.TOTAL.BROKER.AMT> -= BROKER.AMT.OUTS<1,I.SEC,I.BR>
        END

    END
    RETURN
*--------------------------
EXISTING.SC.SETTLEMENT.2:
*--------------------------
    LOCATE CUST.PORTFOLIO<1,I.SEC,I.CU> IN R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO,1> BY "AR" SETTING CU.POS THEN

        IF STOCK.CASH = 'STOCK' THEN
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> += CUST.NOM.OUTS<1,I.SEC,I.CU>
        END ELSE
            IF STOCK.CASH = 'BOTH' THEN
                R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND> += CUST.NOM.OUTS<1,I.SEC,I.CU>
            END

            IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
                R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND> -= CUST.AMT.OUTS<1,I.SEC,I.CU>
            END ELSE
                R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND> += CUST.AMT.OUTS<1,I.SEC,I.CU>
            END

        END

    END ELSE

        INS CUST.PORTFOLIO<1,I.SEC,I.CU> BEFORE R.SC.SETTLEMENT<SC.SETT.CU.PORTFOLIO,CU.POS>        ;* GB0100333 ",0" removed
        * GB0100385 /S NOM and AMT mixed up
        INS '' BEFORE R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND,CU.POS> ;* GB0100333 ",0" removed
        INS '' BEFORE R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND,CU.POS> ;* GB0100333 ",0" removed

        IF STOCK.CASH = 'STOCK' THEN
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND,CU.POS> = CUST.NOM.OUTS<1,I.SEC,I.CU>
        END ELSE
            IF STOCK.CASH = 'BOTH' THEN
                R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND,CU.POS> = CUST.NOM.OUTS<1,I.SEC,I.CU>
            END

            IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
                R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND,CU.POS> = -CUST.AMT.OUTS<1,I.SEC,I.CU>
            END ELSE
                R.SC.SETTLEMENT<SC.SETT.CU.AMT.OUTSTAND,CU.POS> = CUST.AMT.OUTS<1,I.SEC,I.CU>
            END

        END

        * GB0100385 /E
    END

    IF STOCK.CASH # 'STOCK' THEN

        IF SETT.TRANS.TYPE<1, I.SEC> = 'CREDIT' THEN
            R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> -= CUST.AMT.OUTS<1,I.SEC,I.CU>
        END ELSE
            R.SC.SETTLEMENT<SC.SETT.TOTAL.CUST.AMT> += CUST.AMT.OUTS<1,I.SEC,I.CU>
        END

    END
    RETURN
*--------------------------
UPDATE.AUDIT.SC.SETTLEMENT:
*--------------------------

* Add audit details to the records as required.

    TIME.STAMP = TIMEDATE()
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]

    R.SC.SETTLEMENT<SC.SETT.DATE.TIME> = X
    R.SC.SETTLEMENT<SC.SETT.CO.CODE> = ID.COMPANY
    R.SC.SETTLEMENT<SC.SETT.INPUTTER> = TNO:"_":OPERATOR

    BEGIN CASE

        CASE PROCESS = "INS"
            R.SC.SETTLEMENT<SC.SETT.RECORD.STATUS> = "FHLD"

        CASE PROCESS = "REV"
            R.SC.SETTLEMENT<SC.SETT.RECORD.STATUS> = "REVE"
            R.SC.SETTLEMENT<SC.SETT.AUTHORISER> = TNO:"_":OPERATOR
            R.SC.SETTLEMENT<SC.SETT.DEPT.CODE> = R.USER<EB.USE.DEPARTMENT.CODE>

    END CASE

    RETURN
*---------------------------------
UPDATE.AUDIT.SC.MT548.MATCH.QUEUE:
*---------------------------------
    TIME.STAMP = TIMEDATE()
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]

    R.SC.MT548.MATCH.QUEUE<SC.MQE.DATE.TIME> = X
    R.SC.MT548.MATCH.QUEUE<SC.MQE.CO.CODE> = ID.COMPANY
    R.SC.MT548.MATCH.QUEUE<SC.MQE.INPUTTER> = TNO:"_":OPERATOR

    BEGIN CASE

        CASE PROCESS = "INS"
            R.SC.MT548.MATCH.QUEUE<SC.MQE.RECORD.STATUS> = "IHLD"
        CASE PROCESS = "REV"
            R.SC.MT548.MATCH.QUEUE<SC.MQE.RECORD.STATUS> = "REVE"
            R.SC.MT548.MATCH.QUEUE<SC.MQE.AUTHORISER> = TNO:"_":OPERATOR
            R.SC.MT548.MATCH.QUEUE<SC.MQE.DEPT.CODE> = R.USER<EB.USE.DEPARTMENT.CODE>
    END CASE

    RETURN

*-------------------
WRITE.SC.SETTLEMENT:
*-------------------

**G10110425-S
    IF APPLICATION = 'DIARY' THEN
        ID.SC.SETTLEMENT = ID.NEW :".":DEPOSITORY
    END
**G10110425 -E
    CALL F.WRITE ("F.SC.SETTLEMENT$NAU", ID.SC.SETTLEMENT, R.SC.SETTLEMENT)

    RETURN

*******************************************************************
* If the Customer is set to be Auto Settled, Nominal should not be shown
* as Outstanding. This is even if Value Date is greater then TODAY
*
SETTLE.AUTO.SETT:
*----------------
    ALL.AUTO.SETT = R.SC.SETTLEMENT<SC.SETT.CU.AUTO.SETT>
    AUTO.SETT.CNT = DCOUNT(ALL.AUTO.SETT,VM)
    FOR I = 1 TO AUTO.SETT.CNT
        AUTO.SETT = FIELD(ALL.AUTO.SETT,VM,I)
        IF AUTO.SETT = 'YES' THEN
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.SETTLED,I> = R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND,I>
            R.SC.SETTLEMENT<SC.SETT.CU.NOM.OUTSTAND,I> = 0
        END
    NEXT I

    RETURN
*
* BG_100001472 - END

*--------------------
WRITE.SC.SETTLE.CUST:
*--------------------

    CALL F.WRITE ("F.SC.SETTLE.CUST", ID.SC.SETTLE.CUST, R.SC.SETTLE.CUST)

    RETURN

*-------------------
UPDATE.CONCAT.FILES:
*-------------------

* Identify the SECURITY.TRANS for this particular security.

    ID.SEQ = 0      ;* GB0100818 Start at 0, increment before read
    ID.TEMP = FIELD(ID.NEW,".",1)

    IF ID.NEW[1,4] EQ 'DIAR' THEN
        * Get the Security Trans ID for the particular Entitlement from the
        * concat file ENT.SEC.TRANS.REF
        FN.ENT.SEC.TRANS.REF = 'F.ENT.SEC.TRANS.REF'
        F.ENT.SEC.TRANS.REF = ''
        CALL OPF(FN.ENT.SEC.TRANS.REF, F.ENT.SEC.TRANS.REF)
        CALL F.READ(FN.ENT.SEC.TRANS.REF, ID.NEW, R.SEC.TRANS.REF, F.ENT.SEC.TRANS.REF, READ.ER)
    END

    IF SERVICE.BASED THEN
        ID.SEQ = TRANS.CNT    ;* as ID.SEQ is incremented in the next line
    END
    EXIT.LOOP = 0
    LOOP
        ID.SEQ += 1 ;* GB0100818
        ID.SECURITY.TRANS = ID.TEMP:".":ID.SEQ

        IF ID.NEW[1,4] EQ 'DIAR' THEN
            ID.SECURITY.TRANS = R.SEC.TRANS.REF<ID.SEQ>
        END
        IF SERVICE.BASED THEN
            ID.SECURITY.TRANS = ID.NEW:'*':SESSION.NO:'.':ID.SEQ
        END

        GOSUB READ.SECURITY.TRANS
    UNTIL R.SECURITY.TRANS = "" OR EXIT.LOOP DO

        SEC.TRANS.REF = R.SECURITY.TRANS<SC.SCT.REF.NO.SEQUENCE>
        *
        IF APPLICATION MATCHES "POSITION.TRANSFER":VM:"DIARY" THEN
            SEC.TRANS.REF = FIELD(SEC.TRANS.REF,".",1)
        END
        *
        * BG_100017097 S
        * If stock split with same security, check that transaction code is same
        * otherwise, it updates trans record of both the sale and purchase.
        *
        IF ID.NEW = SEC.TRANS.REF AND (YSEC.NO = R.SECURITY.TRANS<SC.SCT.SECURITY.NUMBER>) AND NOT(FIELD(R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT>,"-",2) MATCHES '999':VM:'777' ) AND R.SC.SETTLEMENT<SC.SETT.TRANS.CODE> EQ R.SECURITY.TRANS<SC.SCT.TRANS.TYPE> THEN        ;* BG_100017097
            *
            * Position transfer has 2 sets of records for depository from and depository to
            * we only need to update the concat files for 1 set of these.
            *
            IF APPLICATION <> "POSITION.TRANSFER" OR (YDEP.NO = R.SECURITY.TRANS<SC.SCT.DEPOSITORY>) THEN
                IF APPLICATION <> "DIARY" OR (R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT> = CUST.PORTFOLIO AND YDEP.NO = R.SECURITY.TRANS<SC.SCT.DEPOSITORY>) THEN
                    IF NOT(SERVICE.BASED) OR (R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT> = CUST.PORTFOLIO<1,I.SEC>) THEN
                        GOSUB BUILD.ID.SECURITY.POSITION
                        GOSUB READ.SECURITY.POSITION
                        IF ER THEN
                            E = ER ; GOSUB FATAL.ERR
                        END
                        GOSUB GET.UNSETTLED.STOCK.AMOUNT
                        GOSUB UPDATE.SC.SETTLE.CUST
                        IF SERVICE.BASED THEN
                            * Through service, no need to process the next record because there will be only one Security trans record which matches with the Settlement
                            GOSUB UPD.SC.SETT.POS.TRANS.CONCAT
                            EXIT.LOOP = 1
                        END
                    END
                END
            END
        END
    REPEAT

    IF R.SECURITY.TRANS = "" AND ID.SEQ = 1 THEN
        NO.SECS = DCOUNT(CUST.PORTFOLIO<1,I.SEC>,SM)
        FOR S2 = 1 TO NO.SECS
            MATURITY.DATE = ''
            INTEREST.RATE = ''
            ID.SECURITY.POSITION = CUST.PORTFOLIO<1,I.SEC,S2> :"."
            ID.SECURITY.POSITION := SECURITY.NUMBER<1,I.SEC,S2> :"."
            ID.SECURITY.POSITION := DEPOSITORY<1,I.SEC,S2> :"."
            ID.SECURITY.POSITION := CUST.NOMINEE<1,I.SEC,S2> :"."
            ID.SECURITY.POSITION := MATURITY.DATE :".": INTEREST.RATE :"."      ;* Information is not available
            ID.SECURITY.POSITION := SUB.ACCOUNT

            GOSUB READ.SECURITY.POSITION
            IF ER THEN
                E = ER ; GOSUB FATAL.ERR
            END

            GOSUB GET.UNSETTLED.STOCK.AMOUNT
            GOSUB UPDATE.SC.SETTLE.CUST
        NEXT S2
    END

    RETURN

*----------------------------
UPD.SC.SETT.POS.TRANS.CONCAT:
*----------------------------

    CALL F.WRITE (FN.SC.SETT.POS.TRANS.CONCAT, ID.SECURITY.TRANS, ID.SC.SETTLEMENT)

    RETURN

*-------------------
READ.SECURITY.TRANS:
*-------------------

    ER = ""
    CALL F.READ("F.SECURITY.TRANS", ID.SECURITY.TRANS, R.SECURITY.TRANS, F.SECURITY.TRANS, ER)
    IF ER THEN
        R.SECURITY.TRANS = ""
    END

    RETURN

*--------------------------
BUILD.ID.SECURITY.POSITION:
*--------------------------

* The first six fields of the SECURITY.TRANS record build up to the id
* of the SECURITY.POSITION that it is updating.

    ID.SAT = ""
    FLAG.KO = ""
    ID.SECURITY.POSITION = ""
    MATURITY.DATE = ""
    INTEREST.RATE = ""
    ACCRUAL.START.DATE = ""   ;* GB0100483 S/E
* Find out if the security involved is of the type kassenobligationen.
    ID.SM = R.SECURITY.TRANS<SC.SCT.SECURITY.NUMBER>
    CALL F.READ('F.SECURITY.MASTER',ID.SM,R.SM,F.SECURITY.MASTER,'')  ;* BG_100007901 s
    ID.SAT = R.SM<SC.SCM.SUB.ASSET.TYPE>
    ACCRUAL.START.DATE = R.SM<SC.SCM.ACCRUAL.START.DATE>    ;* BG_100007901
    CALL CACHE.READ('F.SUB.ASSET.TYPE',ID.SAT,R.SUB.ASSET.TYPE,YERR)  ;* BG_100011580
    FLAG.KO = R.SUB.ASSET.TYPE<SC.CSG.KASSENOBLIGATIONEN>   ;* BG_100011580

* If it is, populate the maturity date and interest rate with values
* from the corresponding fields in SECURITY.TRANS else keep them null
* valued.

* The KO processing is usually done only when the FLAG.KO
* is set to "YES"  and when the ACCRUAL.START.DATE is NULL in the
* SECURITY.MASTER file. But there was no check for
* ACCRUAL.START.DATE, so that's been included now.
    IF FLAG.KO = 'YES' & ACCRUAL.START.DATE EQ '' THEN
        MATURITY.DATE = R.SECURITY.TRANS<SC.SCT.MATURITY.DATE>
        INTEREST.RATE = R.SECURITY.TRANS<SC.SCT.INTEREST.RATE>
        CONVERT '.' TO '' IN INTEREST.RATE
        IF NOT(INTEREST.RATE) THEN
            INTEREST.RATE = ''
        END
    END

* Build the security position id.

    ID.SECURITY.POSITION = R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT> :"."
    ID.SECURITY.POSITION := R.SECURITY.TRANS<SC.SCT.SECURITY.NUMBER> :"."
    ID.SECURITY.POSITION := R.SECURITY.TRANS<SC.SCT.DEPOSITORY> :"."
    ID.SECURITY.POSITION := R.SECURITY.TRANS<SC.SCT.NOMINEE.CODE> :"."
    ID.SECURITY.POSITION := MATURITY.DATE :".": INTEREST.RATE : "."
    ID.SECURITY.POSITION := R.SECURITY.TRANS<SC.SCT.SUB.ACCOUNT>


    RETURN
*
*---------------------
UPDATE.SC.SETTLE.CUST:
*---------------------

    ID.SC.SETTLE.CUST = ID.SC.SETTLEMENT
    FIRST.SEC.POS.FLD = FIELD(ID.SECURITY.POSITION,'.',1)
    BROK.POS.CHK = ''
    BROK.POS.CHK = FIELD(FIRST.SEC.POS.FLD,'-',2)
    IF BROK.POS.CHK NE '777' THEN
        GOSUB UPDATE.SC.SETTLE.CUST.I
    END   ;* BG_100001183

    RETURN
*------------------------
UPDATE.SC.SETTLE.CUST.I:
*------------------------
    GOSUB READ.SC.SETTLE.CUST

* GB0100424 - TRADE.CCY is now single valued. Test if the record is blank, therefore,
*             new and add the TRADE.CCY.

    IF R.SC.SETTLE.CUST = '' THEN
        R.SC.SETTLE.CUST<SC.SET.CUS.TRADE.CCY> = TRADE.CCY
    END

* find the multivalue set in the SC.SETTLE.CUST record which corresponds
* to this SC.SETTLEMENT record and update the unsettled positions.

    LOCATE ID.SECURITY.POSITION IN R.SC.SETTLE.CUST<SC.SET.CUS.SEC.POS.KEY,1> SETTING POSN THEN     ;* GB0100335

        IF SETT.TRANS.TYPE<1,I.SEC> = 'DEBIT' THEN

            R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.DR,POSN> += YUNSETTLED.NOM
            R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.DR,POSN> += YUNSETTLED.AMT

        END ELSE

            R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.CR,POSN> += YUNSETTLED.NOM
            R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.CR,POSN> += YUNSETTLED.AMT

        END

    END ELSE

        * if it does not exist, create a multivalue set for this security position
        * and populate it.

        PORTFOLIO = R.SECURITY.TRANS<SC.SCT.SECURITY.ACCOUNT>
        IF NOT(FIELD(PORTFOLIO,'-',2) MATCHES '999':VM:'777') THEN

            INS ID.SECURITY.POSITION BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.SEC.POS.KEY,POSN> ;* GB0100333 ",0" removed
            INS "" BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.DR,POSN>
            INS "" BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.DR,POSN>
            INS "" BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.CR,POSN>
            INS "" BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.CR,POSN>

            IF SETT.TRANS.TYPE<1,I.SEC> = 'DEBIT' THEN

                R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.DR,POSN> = YUNSETTLED.NOM
                R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.DR,POSN> = YUNSETTLED.AMT

            END ELSE

                R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.NOM.CR,POSN> = YUNSETTLED.NOM
                R.SC.SETTLE.CUST<SC.SET.CUS.UNSETT.AMT.CR,POSN> = YUNSETTLED.AMT

            END

        END

    END
* GB0100718 /S SECURITY.TRANS must be added even if the settlement concat record already existed
*              as this is a multivalue field.
    LOCATE ID.SECURITY.TRANS IN R.SC.SETTLE.CUST<SC.SET.CUS.SEC.TRANS.ID,POSN,1> BY "AR" SETTING POSN.SV ELSE
        IF NOT(FIELD(PORTFOLIO,'-',2) MATCHES '999':VM:'777') THEN
            INS ID.SECURITY.TRANS BEFORE R.SC.SETTLE.CUST<SC.SET.CUS.SEC.TRANS.ID,POSN,POSN.SV>
        END
    END

    R.SC.SETTLE.CUST<SC.SET.CUS.SECURITY.NUMBER> = R.SC.SETTLEMENT<SC.SETT.SECURITY.NUMBER>
    R.SC.SETTLE.CUST<SC.SET.CUS.VALUE.DATE> = R.SC.SETTLEMENT<SC.SETT.VALUE.DATE>
    R.SC.SETTLE.CUST<SC.SET.CUS.SETTLED.Y.N> = "N"

    GOSUB WRITE.SC.SETTLE.CUST

    RETURN

************************************************************
*--------------------------
GET.UNSETTLED.STOCK.AMOUNT:
*--------------------------

    ID.SEC.POS = ID.SECURITY.POSITION[".",1,4]
    LOCATE ID.SEC.POS IN SEC.POS.ID.LIST<1,I.SEC,1> SETTING PP THEN
        * Check to see if we have already taken the amount value for this ID.SEC.POS
        LOCATE ID.SEC.POS IN USED.SEC.POS.ID.LIST<1,1> SETTING POSN THEN
            YUNSETTLED.NOM = ""
            YUNSETTLED.AMT = ""
        END ELSE
            BEGIN CASE
                CASE STOCK.CASH = "CASH"
                    YUNSETTLED.NOM = ""
                    YUNSETTLED.AMT = CUST.AMT.OUTS<1,I.SEC,PP>
                CASE STOCK.CASH = "STOCK"
                    YUNSETTLED.NOM = CUST.NOM.OUTS<1,I.SEC,PP>
                    YUNSETTLED.AMT = ""
                CASE STOCK.CASH = "BOTH"
                    YUNSETTLED.AMT = CUST.AMT.OUTS<1,I.SEC,PP>
                    YUNSETTLED.NOM = CUST.NOM.OUTS<1,I.SEC,PP>
            END CASE
            USED.SEC.POS.ID.LIST<1,-1> = ID.SEC.POS
        END
    END ELSE
        BEGIN CASE

            CASE STOCK.CASH = "CASH"
                YUNSETTLED.NOM = ""
                YUNSETTLED.AMT = R.SECURITY.TRANS<SC.SCT.NET.AMT.TRADE>
                * In case of a CASH ENTITLEMENT, no SECURITY.TRANS will be present
                * pick the amount from ENTITLEMETN itself!!!
                *
                IF NOT(YUNSETTLED.AMT) AND APPLICATION EQ 'ENTITLEMENT' THEN
                    YUNSETTLED.AMT = R.NEW(SC.ENT.NET.AMOUNT)
                END

            CASE STOCK.CASH = "STOCK"
                YUNSETTLED.NOM = R.SECURITY.TRANS<SC.SCT.NO.NOMINAL.TOTAL>
                IF SETT.METHOD = 'US' THEN
                    YUNSETTLED.NOM = R.SECURITY.TRANS<SC.SCT.UNSETTLED.NOMINAL>
                END
                YUNSETTLED.AMT = ""

            CASE STOCK.CASH = "BOTH"
                YUNSETTLED.NOM = R.SECURITY.TRANS<SC.SCT.NO.NOMINAL.TOTAL>
                IF SETT.METHOD = 'US' THEN
                    YUNSETTLED.NOM = R.SECURITY.TRANS<SC.SCT.UNSETTLED.NOMINAL>
                    IF NOT(YUNSETTLED.NOM) THEN
                        YUNSETTLED.NOM = 0
                    END
                END
                YUNSETTLED.AMT = R.SECURITY.TRANS<SC.SCT.NET.AMT.TRADE>

                * In case of a CASH ENTITLEMENT, no SECURITY.TRANS will be present
                * pick the amount from ENTITLEMETN itself!!!
                *
                IF NOT(YUNSETTLED.AMT) AND APPLICATION EQ 'ENTITLEMENT' THEN
                    YUNSETTLED.AMT = R.NEW(SC.ENT.NET.AMOUNT)
                END
        END CASE
    END

    RETURN

*--------------------------
UPDATE.COUNTERPARTY.LIMITS:
*--------------------------
* set counterparty limits,
* sec.trade supported
* security.transfer supported, but will only be set if generated from repo
*  and it is a particular repo type.

    BEGIN CASE      ;* EN_10002721
        CASE APPLICATION = "SEC.TRADE"      ;* EN_10002721
            IF R.NEW(SC.SBS.CPTY.LIMIT.REF) THEN
                MAX.BROKER = DCOUNT(R.SC.SETTLEMENT<SC.SETT.BROKER.NO>,VM)
                FOR I.BR = 1 TO MAX.BROKER
                    MY.DEL.INSTR = R.SC.SETTLEMENT<SC.SETT.BR.DEL.INSTR,I.BR>
                    CALL CACHE.READ('F.SC.DEL.INSTR',MY.DEL.INSTR,R.SC.DEL.INSTR,'')          ;* EN_10002721
                    COUNTERPARTY.LIMIT = R.SC.DEL.INSTR<SC.DLI.COUNTERPARTY.LIMIT>  ;* EN_10002721
                    R.SC.SETTLEMENT<SC.SETT.CPTY.LIMIT,I.BR> = COUNTERPARTY.LIMIT
                    R.SC.SETTLEMENT<SC.SETT.CPTY.LIMIT.REF,I.BR> = R.NEW(SC.SBS.CPTY.LIMIT.REF)
                NEXT I.BR
            END

        CASE APPLICATION = 'SECURITY.TRANSFER'        ;* EN_10002721 s
            IF R.NEW(SC.STR.CPTY.LIMIT.REF) THEN
                MY.DEL.INSTR = R.SC.SETTLEMENT<SC.SETT.BR.DEL.INSTR>
                CALL CACHE.READ('F.SC.DEL.INSTR',MY.DEL.INSTR,R.SC.DEL.INSTR,'')    ;* EN_10002721
                COUNTERPARTY.LIMIT = R.SC.DEL.INSTR<SC.DLI.COUNTERPARTY.LIMIT>      ;* EN_10002721
                R.SC.SETTLEMENT<SC.SETT.CPTY.LIMIT> = COUNTERPARTY.LIMIT
                R.SC.SETTLEMENT<SC.SETT.CPTY.LIMIT.REF> = R.NEW(SC.STR.CPTY.LIMIT.REF)
            END         ;* EN_10002721 e

    END CASE        ;* EN_10002721

    RETURN

*------------------------
READ.SC.SETTLEMENT$NAU:
*------------------------

    RETRY = ""
    IF APPLICATION = 'DIARY' THEN
        ID.SC.SETTLEMENT = ID.NEW :".":DEPOSITORY
    END
    CALL F.READU("F.SC.SETTLEMENT$NAU", ID.SC.SETTLEMENT, R.SC.SETTLEMENT, F.SC.SETTLEMENT$NAU, ER, RETRY)

    RETURN

*--------------------
F.READ.SC.SETTLEMENT:
*--------------------

    RETRY = ""
    IF APPLICATION = 'DIARY' THEN
        ID.SC.SETTLEMENT = ID.NEW :".":DEPOSITORY
    END
    CALL F.READU("F.SC.SETTLEMENT", ID.SC.SETTLEMENT, R.SC.SETTLEMENT, F.SC.SETTLEMENT, ER,RETRY)

    RETURN

*----------------------
READ.SECURITY.POSITION:
*----------------------
    SP.ID = ID.SECURITY.POSITION
    LOCK.RECORD = 0
    PROCESS.MAIN.SP = 0
    IF FIELD((FIELD(SP.ID,'.',1)),'-',2) MATCHES '777':VM:'999' THEN
        ER = ''
        RETURN
    END
    GOSUB READ.SEC.POSITION
    R.SECURITY.POSITION = SP.RECORD
    ER = READ.ERROR

    RETURN
*--------------------------------------------------------------------------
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
    IF APPLICATION = 'ENTITLEMENT' THEN
        READ.ERROR = ''       ;* CI_10027246 S/E
    END

    RETURN

*-------------------
READ.SC.SETTLE.CUST:
*-------------------

    RETRY = ""
    CALL F.READU("F.SC.SETTLE.CUST", ID.SC.SETTLE.CUST, R.SC.SETTLE.CUST, F.SC.SETTLE.CUST, ER,RETRY)

    RETURN

*---------
FATAL.ERR:
*---------

* Call FATAL.ERR procedure with program name
*
    TEXT = E
    IF RUNNING.UNDER.BATCH THEN
        BATCH.DETAILS<2> = 3
        BATCH.DETAILS<3> = ETEXT
    END
    CALL FATAL.ERROR("SC.SETTLEMENT.BUILD")

    RETURN

*================================================================================
SET.SC.SETTLEMENT.VARIABLES:
* Assign values to SC.SETTLEMENT based on the calling application and process required.
* Set parameters, previously passed to the subroutine by the calling application, from
* the values in the R.NEW record instead.
*
    BEGIN CASE
            *
        CASE PROCESS = "REV"
            GOSUB SET.REV.VARIABLES

        CASE APPLICATION = "DIARY"
            GOSUB SET.DIARY.VARIABLES
            GOSUB SET.SETT.TRANS.CODE

        CASE APPLICATION = "ENTITLEMENT"
            GOSUB SET.ENTITLEMENT.VARIABLES

        CASE APPLICATION = "POSITION.TRANSFER"
            GOSUB SET.PT.VARIABLES
            GOSUB SET.SETT.TRANS.CODE

        CASE APPLICATION = "SEC.TRADE"
            GOSUB SET.SEC.TRADE.VARIABLES
            GOSUB SET.SETT.TRANS.CODE

        CASE APPLICATION = "SECURITY.TRANSFER"        ;* All fields single-value
            GOSUB SET.SEC.TRANSFER.VARIABLES
            GOSUB SET.SETT.TRANS.CODE

        CASE APPLICATION = 'SC.SEC.TRADE.CUST.DETAIL' ;* BG_100014262
            GOSUB SET.SC.SEC.TRADE.CUST.DETAIL.VARIABLES
            GOSUB SET.SETT.TRANS.CODE

    END CASE

    RETURN
*================================================================================

SET.SETT.TRANS.CODE:
* Find out if the transaction is debit or credit for the customer.
* ONLY USED WITH INS.SC.SETTLEMENT subr. therefore not necessary here?

    SETT.TRANS.TYPE = ""
    IF SETT.TRANS.CODE THEN
        NO.II = DCOUNT(SETT.TRANS.CODE,VM)        ;* BG_100011580
        FOR II = 1 TO NO.II   ;* BG_100011580
            ID.SC.TRA.CODE = SETT.TRANS.CODE<1,II>          ;* BG_100011580
            DR.CODE = "" ; CR.CODE = ""
            GOSUB READ.SC.TRA.CODE
            TRANS.KEY = R.SC.TRA.CODE<1>          ;* concat file, BG_100011580
            * 1 for the first and only field in sc.tra.code
            GOSUB READ.SC.TRANS.TYPE    ;* BG_100007901
            IF ID.SC.TRA.CODE = DR.CODE THEN      ;* BG_100011580
                SETT.TRANS.TYPE<1,II> = 'DEBIT'
            END ELSE
                SETT.TRANS.TYPE<1,II> = 'CREDIT'
            END
        NEXT II
        CR.CODE = '' ; DR.CODE = ''
    END

    RETURN
*================================================================================

SET.REV.VARIABLES:

    SETT.TRANS.CODE = ""
    STOCK.CASH = ""
    SECURITY.NUMBER = ""
    DEPOSITORY = ""
    TRADE.DATE = ""
    VALUE.DATE = ""
    TRADE.CCY = ""
    BROKER.NO = ""
    DEL.INSTR = ""
* New Fields
    BROKER.NOM.OUTS = ''
    BROKER.AMT.OUTS = ''
    CUST.NOM.OUTS = ''
    CUST.AMT.OUTS = ''
    SUM.CUST.AMT.OUTS = ''
    CUST.PORTFOLIO = ''
* Need to update CU.AUTO.SETT too - Lately introduced!!!
* And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
*
    CUST.AUTO.SETT = ''
    VAL.DATE = ''
    BROK.AUTO.SETT = ''       ;* GLOBUS_EN_10000419 s/e
    CUST.NOMINEE = ''
    SUB.ACCOUNT = ''          ;* BG_100000586 - Start and End
    CUST.ACCOUNT.CCY = ''
    CUST.AMT.ACY = ''
    CUST.EXCH.RATE = ''
*
    RETURN
*================================================================================

SET.DIARY.VARIABLES:
*
* R.NEW is Entitlement record
* R.NEW.LAST is DIARY
*
    SETT.TRANS.CODE = ""

    EVENT.TYPE = R.NEW.LAST(SC.DIA.EVENT.TYPE)
    R.DIARY.TYPE = ''
    CALL CACHE.READ('F.DIARY.TYPE', EVENT.TYPE, R.DIARY.TYPE, ER)     ;* BG_100011580
    IF ER THEN
        E ="SC.RTN.MISS.DIARY.TYPE.REC.1":FM:EVENT.TYPE
        CALL ERR ; V$ERROR = 1
    END
    DRIPS.FLAG = 0  ;* CI_10029146 S
    IF (R.DIARY.TYPE<SC.DRY.DRIPS> EQ 'YES') THEN
        DRIPS.FLAG = 1        ;* CI_10029146 E
    END

    TRANS.KEY = R.DIARY.TYPE<SC.DRY.TRANSACTION.TYPE>
    GOSUB READ.SC.TRANS.TYPE  ;* BG_100007901

* All Entitlements are Credit
    SETT.TRANS.CODE = CR.CODE
    SETT.TRANS.TYPE = 'CREDIT'

    STOCK.CASH = ""
    TRANS.REF = ID.NEW
    SECURITY.NUMBER = ''
    SECURITY.NUMBER = R.NEW.LAST(SC.DIA.RIGHTS.NO)<1,1>     ;* Multi-value field /Although assume single
    DEPOSITORY = R.NEW(SC.ENT.DEPOSITORY)
    TRADE.DATE = R.NEW.LAST(SC.DIA.PAY.DATE)      ;* Single-value field
    VALUE.DATE = R.NEW.LAST(SC.DIA.VALUE.DATE)    ;* Single-value field
    TRADE.CCY = R.NEW.LAST(SC.DIA.CURRENCY)       ;* Single-value field
    BROKER.NO = R.NEW(SC.ENT.DEPOSITORY)          ;* Single-value field
    DEL.INSTR = ''
* New Fields
    BROKER.NOM.OUTS = R.NEW(SC.ENT.EVENT.NOMINAL) ;* Single-value field
    BROKER.AMT.OUTS = ''
    CUST.NOM.OUTS = BROKER.NOM.OUTS
    CUST.AMT.OUTS = ''
    CUST.PORTFOLIO = R.NEW(SC.ENT.PORTFOLIO.NO)   ;* Single-value field
* Need to update CU.AUTO.SETT too - Lately introduced!!!
* And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
*
    CUST.AUTO.SETT = R.NEW(SC.ENT.AUTO.CUST.SETT)
    VAL.DATE = R.NEW(SC.ENT.VALUE.DATE)
    BROK.AUTO.SETT = R.NEW(SC.ENT.AUTO.BROK.SETT) ;* GLOBUS_EN_10000419 s/e
    CUST.NOMINEE = ''
    SUB.ACCOUNT = ''          ;* BG_100000586 - Start and End
    CUST.ACCOUNT.CCY = ''
    CUST.AMT.ACY = ''
    CUST.EXCH.RATE = ''
*
    STOCK.CASH = 'STOCK'

    RETURN
*================================================================================
SET.ENTITLEMENT.VARIABLES:
*
*
* Better to read the entire Diary record in than multiple DBR calls.
*
* BG_100008213 CHARGE.LEVIED varible replaced with CUST.CHARGE.LEVIED  and BROK.CHARGE.LEVIED
*
    GOSUB SET.ENTITLEMENT.VARIABLES.I
    FOR SS = 1 TO NO.SECS
        RIGHT.COND.CHK = ''   ;* CI_10009239 S
        IF R.DIARY.TYPE<SC.DRY.RIGHTS> EQ 'Y' AND R.NEW(SC.ENT.OPTION.DESC)<1,SS> EQ 'LAPSE' THEN
            RIGHT.COND.CHK = 'YES'
        END
        IF RIGHT.COND.CHK NE 'YES' THEN ;* CI_10009239 E
            *
            IF R.NEW(SC.ENT.NEW.SECURITY)<1,SS> = "" THEN
                *
                * GB0100495 /S If there is no NEW.SECURITY use OPTION.NOM instead of NOMINAL
                * GB0100396 /S Only generate a settlement record if nominals and amounts are not zero
                *
                IF (ABS(R.NEW(SC.ENT.OPTION.NOM)<1,SS>) + ABS(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>) + ABS(R.NEW(SC.ENT.BORROW.AMT)) + ABS(R.NEW(SC.ENT.LENT.AMT))) # 0 OR PROC.ENT.BROKER THEN ;*CI_10031973 S/E ; * CI_10036655
                    *
                    * GB0100718 /S Need to LOCATE security to net amounts and ensure no duplicates. Otherwise
                    *              this impacts upon the UPDATE.CONCAT.FILEs processing.
                    *
                    * All the amounts and nominals are now correctly signed and will require ABS function at the
                    * end of setting up the variables.
                    *
                    LOCATE R.NEW(SC.ENT.SECURITY.NO) IN SECURITY.NUMBER<1,1> SETTING SEC.POS THEN
                        *
                        * BG_100008213 - Below code changed considerably to cater to ENTITLEMENT.BROKER changes transaction wise

                        IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                            CUST.AMT.OUTS<1,SEC.POS> = R.NEW(SC.ENT.NET.AMOUNT)
                        END
                        IF NOT(PROC.ENT.BROKER) THEN
                            IF R.NEW(SC.ENT.OPTION.NOM)<1,SS> THEN
                                BROKER.NOM.OUTS<1,SEC.POS> += R.NEW(SC.ENT.OPTION.NOM)<1,SS>
                            END
                            *
                            IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                                BROKER.AMT.OUTS<1,SEC.POS> += NEG(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>)        ;* BG_100009749d S/E
                            END
                        END ELSE
                            GOSUB SET.ENTITLEMENT.VARIABLES.II
                        END
                    END ELSE
                        *
                        ITEM.CNT += 1
                        SECURITY.NUMBER<1,ITEM.CNT> = R.NEW(SC.ENT.SECURITY.NO)
                        *
                        * Don't put in the nominal if there is no stock movement
                        * Assume REDEMPTION if SEC.NOMINAL + OPTION.NOM = 0
                        * Allocate the value in SEC.NOMINAL as opposed to OPTION.NOM as it is signed
                        * The field RETAIN.ORIGINAL in the DIARY.TYPE should be NO.
                        *
                        * BG_100008213 - Code changed to cater to ENTITLEMENT.BROKER txn wise
                        * BG_100009749a - for Entitlement.broker txn wise use OPTION.NOM instead of SEC.NOMINAL
                        CUST.AMT.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.NET.AMOUNT)
                        LOCATE SECURITY.NUMBER<1,ITEM.CNT> IN R.NEW(SC.ENT.SEC.NO)<1,1> SETTING POS THEN
                            GOSUB SET.ENTITLEMENT.VARIABLES.III
                        END ELSE
                            GOSUB SET.ENTITLEMENT.VARIABLES.IV
                        END
                        IF ITEM.CNT GT 0 AND (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(CUST.CHARGE.LEVIED) THEN
                            CUST.CHARGE.LEVIED = TRUE
                            * Charges added to the first cash amount encountered, even if charges are zero. Therefore
                            * use this logic to apply the currency amounts to the settlement record.
                            CUST.ACCOUNT.CCY<1,ITEM.CNT> = R.NEW(SC.ENT.ACCOUNT.CURR)     ;* Single-value
                            CUST.AMT.ACY<1,ITEM.CNT> = ABS(R.NEW(SC.ENT.NET.AMT.ACC.CUR)) ;* Single-value
                            CUST.EXCH.RATE<1,ITEM.CNT> = R.NEW(SC.ENT.ACC.EXCH.RATE)      ;* Single-value
                        END

                        * All Entitlements are Credit
                        * Singing ENTITLEMENT amounts as they were originally
                        ENT.AMT = R.NEW(SC.ENT.NET.AMT.ACC.CUR)

                        DEPOSITORY<1,ITEM.CNT> = R.NEW(SC.ENT.DEPOSITORY)       ;* GB0100317
                        IF R.DIARY.TYPE<SC.DRY.ACCUM.INCOME> = "YES" THEN
                            BROKER.AMT.OUTS<1,ITEM.CNT> = 0
                        END
                    END       ;* BG_100008213
                END ;* BG_100008213 ; *CI_10031973 S/E
            END ELSE
                *
                NO.SUB.SECS = DCOUNT(R.NEW(SC.ENT.NEW.SECURITY)<1,SS>,SM)
                TOT.PRICE = SUM(R.NEW(SC.ENT.PRICE)<1,SS>)

                FOR S2 = 1 TO NO.SUB.SECS         ;* Assumed that there is only one security per option group
                    * GB0100396 /S Only generate a settlement record if nominals and amounts are not zero

                    IF TOT.PRICE AND R.NEW(SC.ENT.PRICE)<1,SS,S2> THEN
                        CASH.RATIO = R.NEW(SC.ENT.PRICE)<1,SS,S2>/TOT.PRICE
                    END ELSE
                        CASH.RATIO = 1
                    END

                    IF ABS(R.NEW(SC.ENT.NOMINAL)<1,SS,S2>) + ABS(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>) # 0 THEN
                        * GB0100718 /S Need to LOCATE security to net amounts and ensure no duplicates. Otherwise
                        *              this impacts upon the UPDATE.CONCAT.FILEs processing.

                        LOCATE R.NEW(SC.ENT.NEW.SECURITY)<1,SS,S2> IN SECURITY.NUMBER<1,1> SETTING SEC.POS THEN
                            *
                            CUST.NOM.OUTS<1,SEC.POS> = R.NEW(SC.ENT.NOMINAL)<1,SS,S2>     ;* BG_100008648 S/E
                            IF NOT(PROC.ENT.BROKER) THEN    ;* CI_10029462 S/E
                                BROKER.NOM.OUTS<1,SEC.POS> += R.NEW(SC.ENT.NOMINAL)<1,SS,S2>
                                BROKER.AMT.OUTS<1,SEC.POS> += NEG(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>) * CASH.RATIO     ;* Multi-value ;* BG_100009749d S/E

                                FORMAT.AMT = BROKER.AMT.OUTS<1,SEC.POS>
                                CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
                                BROKER.AMT.OUTS<1,SEC.POS> = FORMAT.AMT
                            END ELSE    ;* CI_10029462 S
                                GOSUB SET.ENTITLEMENT.VARIABLES.V
                            END         ;* CI_10029462 E
                            IF NOT(DRIPS.FLAG) THEN         ;* CI_10029146
                                * CI_10041821 Adding prorated amount
                                IF R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS> THEN
                                    CUST.AMT.OUTS<1,SEC.POS> += R.NEW(SC.ENT.NET.AMOUNT) * CASH.RATIO         ;* CI_10041112
                                END
                            END ELSE    ;* CI_10029146 S
                                CASH.REMAIN = 0
                                IF R.DIARY.TYPE<SC.DRY.CUST.OR.BANK> EQ 'BANK' THEN
                                    IF R.NEW(SC.ENT.GROSS.OR.NET)<1,SS> EQ 'NET' THEN
                                        CASH.REMAIN = R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS> - (R.NEW(SC.ENT.OPT.LOCAL.TAX)<1,SS> + R.NEW(SC.ENT.OPT.SOURCE.TAX)<1,SS>)
                                    END ELSE
                                        CASH.REMAIN = R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>
                                    END
                                END
                                IF CASH.REMAIN THEN         ;* CI_10036840
                                    CUST.AMT.OUTS<1,SEC.POS> += R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS> - CASH.REMAIN
                                END ELSE
                                    CUST.AMT.OUTS<1,SEC.POS> = R.NEW(SC.ENT.NET.AMOUNT)
                                END
                            END         ;* CI_10029146 E
                            FORMAT.AMT = CUST.AMT.OUTS<1,SEC.POS>
                            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
                            CUST.AMT.OUTS<1,SEC.POS> = FORMAT.AMT
                            * CI_10029146 source tax deduction moved outside the loop
                        END ELSE
                            *
                            ITEM.CNT += 1
                            SECURITY.NUMBER<1,ITEM.CNT> = R.NEW(SC.ENT.NEW.SECURITY)<1,SS,S2>       ;* Sub-Multi-value

                            * BG_100008213 - Code changed to process ENTITLEMENT.BROKER txn wise
                            CUST.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.NOMINAL)<1,SS,S2>

                            * When Conversion of stock involves more than one new securities , the Commission is getting updated
                            * in all Settlement records .To prevent that, always first Security in the sub value set will hold the
                            * Commission in Settlement record . However, this should be blocked for partial Drips event with cash remaining
                            * As the cash will be updated only in the cash settlement.

                            IF R.NEW(SC.ENT.NET.AMOUNT) AND S2 = 1 AND NOT(POST.STOCK.TO.CASH) THEN
                                CUST.AMT.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.NET.AMOUNT) * CASH.RATIO
                            END ELSE
                                CUST.AMT.OUTS<1,ITEM.CNT> = 0
                            END
                            FORMAT.AMT = CUST.AMT.OUTS<1,ITEM.CNT>
                            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
                            CUST.AMT.OUTS<1,ITEM.CNT> = FORMAT.AMT

                            IF NOT(PROC.ENT.BROKER) THEN

                                BROKER.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.NOMINAL)<1,SS,S2>

                                BROKER.AMT.OUTS<1,ITEM.CNT> = NEG(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>) * CASH.RATIO     ;* CI_10041112     ;* BG_100009749d S/E

                                * CI_10029146 source tax deduction moved outside the loop
                                IF ITEM.CNT GT 0 THEN
                                    IF (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(BROK.CHARGE.LEVIED) THEN
                                        IF R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS> < 0 THEN

                                            BROKER.AMT.OUTS<1,ITEM.CNT> += R.NEW(SC.ENT.FGN.CHARGES.AMT) * CASH.RATIO   ;* CI_10041112

                                        END ELSE

                                            BROKER.AMT.OUTS<1,ITEM.CNT> -= R.NEW(SC.ENT.FGN.CHARGES.AMT) * CASH.RATIO   ;* CI_10041112

                                        END
                                        BROK.CHARGE.LEVIED = TRUE
                                    END
                                END
                                FORMAT.AMT = BROKER.AMT.OUTS<1,ITEM.CNT>
                                CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
                                BROKER.AMT.OUTS<1,ITEM.CNT> = FORMAT.AMT
                            END ELSE
                                GOSUB SET.ENTITLEMENT.VARIABLES.VI
                            END

                            * All Entitlements are Credit
                            * ENTITLEMENTs need not always be credit - Getting them as they are
                            ENT.AMT1 = R.NEW(SC.ENT.NET.AMT.ACC.CUR)

                            DEPOSITORY<1,ITEM.CNT> = R.NEW(SC.ENT.DEPOSITORY)   ;* GB0100317
                            *
                            * Amounts do not correspond to the submultivalued Nominal, use the subvalues so that only the
                            * first settlement generated will have the amount.
                            *
                            * GB0100414 /S Remove negative sign on ENTITLEMENT.AMT with ABS, charges need to reflect signing

                            * Add charges
                            IF ITEM.CNT GT 0 THEN ;* GLOBUS_EN_10000419 e
                                IF (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(CUST.CHARGE.LEVIED) THEN       ;* BG_100008213 variable changed to CUST.CHARGE.LEVIED
                                    *
                                    CUST.CHARGE.LEVIED = TRUE         ;* BG_100008213 - variable changed to CUST.CHARGE.LEVIED
                                    *
                                    * Charges added to the first cash amount encountered, even if charges are zero. Therefore
                                    * use this logic to apply the currency amounts to the settlement record.
                                    CCY1 = R.NEW(SC.ENT.CURRENCY)
                                    CCY2 = R.NEW(SC.ENT.ACCOUNT.CURR)
                                    IF CCY1 NE CCY2 THEN
                                        Y1 = CUST.AMT.OUTS<1,ITEM.CNT>
                                        Y2 = ''   ;* BG_100020561 S/E
                                        Y4 = R.NEW(SC.ENT.ACC.EXCH.RATE)
                                        GOSUB CALC.EXCHRATE
                                        CUST.AMT.ACY<1,ITEM.CNT> = ABS(Y2)
                                    END ELSE
                                        CUST.AMT.ACY<1,ITEM.CNT> = ABS(CUST.AMT.OUTS<1,ITEM.CNT>)
                                    END
                                    CUST.ACCOUNT.CCY<1,ITEM.CNT> = R.NEW(SC.ENT.ACCOUNT.CURR)       ;* Single-value
                                    CUST.AMT.ACY<1,ITEM.CNT> = ABS(R.NEW(SC.ENT.NET.AMT.ACC.CUR))   ;* Single-value
                                    CUST.EXCH.RATE<1,ITEM.CNT> = R.NEW(SC.ENT.ACC.EXCH.RATE)        ;* Single-value
                                END
                            END
                        END
                    END ELSE  ;* CI_10039476 S
                        GOSUB SET.ENTITLEMENT.VARIABLES.VII
                    END       ;* CI_10039476 E
                NEXT S2
            END
        END         ;* CI_10009239 S/E
    NEXT SS

    IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' AND R.DIARY<SC.DIA.RATE.TYPE> = 'GROSS' THEN
        IF NOT(PROC.ENT.BROKER) AND R.NEW(SC.ENT.SOURCE.TAX.AMT) THEN
            BROKER.AMT.OUTS<1,1> += R.NEW(SC.ENT.SOURCE.TAX.AMT)      ;* BG_100009749e S/E
        END ELSE
            BROKER.AMT.OUTS = RAISE(BROKER.AMT.OUTS)
            FOR B.CTR = 1 TO ENT.BROK.COUNT
                ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
                GOSUB READ.ENTITLEMENT.BROKER
                EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)
                LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN
                    BROKER.AMT.OUTS<1,EB.POS> += R.ENT.BROK.REC<SC.ENT.SOURCE.TAX.AMT>    ;* BG_100009749e S/E
                END
            NEXT B.CTR
            BROKER.AMT.OUTS = LOWER(BROKER.AMT.OUTS)
        END
    END
*
    SECS = ''
    SECS.NOM = ''
    TMP.SEC = ''
*
* Net Securities and nominals
* applicable for RIGHTS only
*
* BG_100017097 S
* Decide if this action is a Stock Split
    STOCK.SPLIT = R.DIARY.TYPE<SC.DRY.RETAIN.ORIGINAL>[1,1]:R.DIARY.TYPE<SC.DRY.FREE.SECURITIES>[1,1] = "NY"
    STOCK.SPLIT.SAME.SEC = ''
    IF STOCK.SPLIT THEN
        * Determine whether stock split with same security
        FINDSTR R.NEW(SC.ENT.SECURITY.NO) IN R.NEW(SC.ENT.NEW.SECURITY) SETTING POS1,POS2,POS3 THEN
        STOCK.SPLIT.SAME.SEC = 1
    END
    END
* BG_100017097 E

    NO.SECS = DCOUNT(R.NEW(SC.ENT.SEC.NO),VM)
    FOR SS = 1 TO NO.SECS
        *
        TMP.SEC = R.NEW(SC.ENT.SEC.NO)<1,SS>
        IF NOT(STOCK.SPLIT.SAME.SEC) THEN         ;* BG_100017097
            LOCATE TMP.SEC IN SECS<1,1> SETTING POSN THEN
                SECS.NOM<1,POSN> += R.NEW(SC.ENT.SEC.NOMINAL)<1,SS>
                IF SECS.NOM<1,POSN> = 0 THEN
                    DEL SECS<1,POSN>
                    DEL SECS.NOM<1,POSN>
                END
            END ELSE
                GOSUB ASSIGN.SEC.NO
            END
            *BG_100017097 S
        END ELSE
            * If stock split with same security, then 2 settlements should be created one for sale out and other for purchase
            * Hence Security number to be assigned directly without locating.
            GOSUB ASSIGN.SEC.NO
        END
        * BG_100017097 E
        *
    NEXT SS
*
* Compare securities and nominals with those already in our setup
* arrays. If it exists and the nominal is different, overwrite the
* existing nominal with the new. If doesn't exist, append new MV set
*
    NO.SECS = DCOUNT(SECS,VM)
    FOR SS = 1 TO NO.SECS
        BROKER.NOMINAL.OUTS = ''        ;* BG_100009749c
        BROKER.AMOUNT.OUTS = ''         ;* BG_100009749c
        *
        * BG_100017097 S
        * If stock split with same security, then 2 settlements should be created. one for sale out and other for purchase

        IF NOT(STOCK.SPLIT.SAME.SEC) THEN
            LOCATE SECS<1,SS> IN SECURITY.NUMBER<1,1> SETTING POSN ELSE POSN = ''
            END ELSE
                * Determine position of security in variable SECURITY.NUMBER
                * For sale out, POSN should be zero inorder to get appended to variable SECURITY.NUMBER
                * For Purchase, POSN will be 1 as sec no in field NEW.SECURITY is already appended in first position of variable
                * SECURITY.NUMBER
                POSN = SS - 1
            END
            IF POSN THEN
                * BG_100017097 E

                * If BROKER.NOM.OUTS<1,POSN> is null assume that this is a cash only
                * settlement record.
                * Apply SEC.NOM<1,SS> regardless of cash only record
                * now that we are netting amounts and nominals.
                *
                IF NOT(PROC.ENT.BROKER) THEN          ;* CI_10030022 S/E
                    IF R.NEW(SC.ENT.EVENT.NOMINAL) GT 0 THEN    ;* BG_100009749c S/E
                        BROKER.NOM.OUTS<1,POSN> = ABS(SECS.NOM<1,SS>)
                    END ELSE      ;* BG_100009749c S
                        BROKER.NOM.OUTS<1,POSN> = NEG(ABS(SECS.NOM<1,SS>))
                    END ;* BG_100009749c E

                END ELSE
                    GOSUB SET.ENTITLEMENT.VARIABLES.VIII
                    CONVERT VM TO SM IN BROKER.NOMINAL.OUTS
                    BROKER.NOM.OUTS<1,POSN> = BROKER.NOMINAL.OUTS
                END
            END ELSE
                * For RIGHTS and STOCK, RETAIN.ORIGINAL = NO
                ITEM.CNT += 1
                SECURITY.NUMBER<1,ITEM.CNT> = SECS<1,SS>
                IF NOT(PROC.ENT.BROKER) THEN          ;* CI_10031638 S
                    BROKER.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.EVENT.NOMINAL) - R.NEW(SC.ENT.RETAIN.NOMINAL)      ;* BG_100009749c S/E
                END ELSE          ;* CI_10031638 E
                    GOSUB SET.ENTITLEMENT.VARIABLES.IX
                    CONVERT VM TO SM IN BROKER.NOMINAL.OUTS
                    CONVERT VM TO SM IN BROKER.AMOUNT.OUTS
                    BROKER.NOM.OUTS<1,ITEM.CNT> = BROKER.NOMINAL.OUTS
                    BROKER.AMT.OUTS<1,ITEM.CNT> = BROKER.AMOUNT.OUTS
                END     ;* CI_10031638 S/E
                CUST.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.EVENT.NOMINAL) - R.NEW(SC.ENT.RETAIN.NOMINAL)
                DEPOSITORY<1,ITEM.CNT> = R.NEW(SC.ENT.DEPOSITORY)
                CUST.AMT.OUTS<1,ITEM.CNT> = 0

            END
        NEXT SS

        * If Charges exist and are still not levied on completing the loop of all values
        * a settlement record should be generated to hold just the charges.
        *
        * Only generate new record for charges if CASH settlement is selected. Prevents a
        * record with 0 nominal being created.
        * Need to LOCATE any outstanding charge to the original security number settlement
        * record or generate new.

        IF CUST.CHARGE.LEVIED = FALSE AND (R.NEW(SC.ENT.FGN.CHARGES.AMT) > 0 OR R.NEW(SC.ENT.COMMISSION.AMT) > 0) THEN      ;* No cash part found generate SC.SETTLEMENT for charge only
            * BG_100008213 - Variable CHARGE.LEVIED changed to CUST.CHARGE.LEVIED
            *
            GOSUB SET.ENTITLEMENT.VARIABLES.X
        END
        IF NOT(PROC.ENT.BROKER) THEN        ;* BG_100008213
            CUST.NOM.OUTS = BROKER.NOM.OUTS
        END   ;* BG_100008213 ends - CUST.NOM.OUTS should be calculated along with broker nom.outs

        IF R.DIARY<SC.DIA.SEC.HOLD.SETTLE> = 'YES' THEN
            STOCK.CASH = 'STOCK'
            IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                STOCK.CASH = 'BOTH'
            END
        END ELSE
            IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                STOCK.CASH = 'CASH'
            END
        END
        *
        * GB0100571 /S Broker No and Nominee must be forced to multi-value
        *
        BROKER.NO = ''
        CUST.PORTFOLIO = ''
        BROK.AUTO.SETT = ''       ;* GLOBUS_EN_10000419 s/e
        BROKER.NOMINAL.OUTS = ''  ;* BG_100002242
        * GB0101512/S
        * Need to update CU.AUTO.SETT too - Lately introduced!!!
        * And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
        *
        CUST.AUTO.SETT = ''
        VAL.DATE = ''
        CUST.NOMINEE = ''
        *
        IF NOT(BROKER.NUMBER) THEN
            BROKER.NUMBER = R.NEW(SC.ENT.DEPOSITORY)
        END

        NO.SECS = DCOUNT(SECURITY.NUMBER,VM)
        FOR SS = 1 TO NO.SECS

            IF SETT.METHOD = 'US' AND NOT(PROC.ENT.BROKER) AND ENT.BROK.COUNT THEN  ;* BG_100008509 S/E ;
                GOSUB SET.ENTITLEMENT.VARIABLES.XI
                CONVERT VM TO SM IN BROKER.NUMBER
                CONVERT VM TO SM IN BROKER.NOMINAL.OUTS
                CONVERT VM TO SM IN BR.AUTO.SETT.ARR  ;* BG_100007887 S/E
                BROK.AUTO.SETT<1,SS> = BR.AUTO.SETT.ARR         ;* BG_100007887 S/E

                BROKER.NO<1,SS> = BROKER.NUMBER
                BROKER.NOM.OUTS<1,SS> = BROKER.NOMINAL.OUTS
            END ELSE
                CONVERT VM TO SM IN BROKER.NUMBER     ;* BG_100008213
                BROKER.NO<1,SS> = BROKER.NUMBER       ;* BG_100008213
                * BROK.AUTO.SETT has to be built based on flag set in CUSTOMER.SECURITY
                * Incase SC.ENT.AUTO.BROK.SETT becomes Multi Value, change the subroutine
                * "SET.ENTL.BROKER.AUTO.SETT"
                TOTAL.NO.BROK = DCOUNT(BROKER.NO<1,SS>,SM)      ;* BG_100008213 s
                FOR S.NO = 1 TO TOTAL.NO.BROK
                    THIS.BROKER = BROKER.NO<1,SS,S.NO>          ;* S.NO Variable added
                    GOSUB SET.ENTL.BROKER.AUTO.SETT
                    BROK.AUTO.SETT<1,SS,S.NO> = THIS.BR.AUTO.SETT
                NEXT S.NO
            END
            CUST.PORTFOLIO<1,SS> = R.NEW(SC.ENT.PORTFOLIO.NO)   ;* Single-value
            * Need to update CU.AUTO.SETT too - Lately introduced!!!
            * And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
            *
            CUST.AUTO.SETT<1,SS> = R.NEW(SC.ENT.AUTO.CUST.SETT)
            VAL.DATE<1,SS> = R.NEW(SC.ENT.VALUE.DATE)
            CUST.NOMINEE<1,SS> = R.NEW(SC.ENT.NOMINEE)          ;* Single-value
            SUB.ACCOUNT<1,SS> = R.NEW(SC.ENT.SUB.ACCOUNT)       ;* BG_100000586 - Start and End
            * Remove Signing from amounts
            SETT.TRANS.CODE<1,SS> = CR.CODE
            SETT.TRANS.TYPE<1,SS> = 'CREDIT'
            * BG_100017097 S
            * Variable SECURITY.NUMBER will hold security number in NEW.SECURITY followed by security number in field
            * SECURITY.NO. In case of stock split with same security, both the field values will be same.
            * So, additionaly check for loop variable SS equal to 2(i.e sale out) and assign DR.CODE
            IF SECURITY.NUMBER<1,SS> = R.NEW(SC.ENT.SECURITY.NO) AND R.DIARY.TYPE<SC.DRY.RETAIN.ORIGINAL> = 'NO' AND (NOT(STOCK.SPLIT.SAME.SEC) OR (STOCK.SPLIT.SAME.SEC AND SS EQ NO.SECS)) THEN
                * BG_100017097 E
                SETT.TRANS.CODE<1,SS> = DR.CODE
                SETT.TRANS.TYPE<1,SS> = 'DEBIT'
            END
            IF R.DIARY.TYPE<SC.DRY.CASH> EQ 'Y' AND R.DIARY.TYPE<SC.DRY.SECURITY.UPDATE> NE 'Y' AND R.NEW(SC.ENT.NET.AMT.ACC.CUR) GT 0 THEN
                SETT.TRANS.CODE<1,SS> = DR.CODE
                SETT.TRANS.TYPE<1,SS> = 'DEBIT'
            END
        NEXT SS
        *
        TRANS.REF = ID.NEW
        TRADE.DATE = R.DIARY<SC.DIA.PAY.DATE>         ;* Single-value
        VALUE.DATE = R.NEW(SC.ENT.VALUE.DATE)         ;* Single-value
        TRADE.CCY = R.NEW(SC.ENT.CURRENCY)  ;* Single-valuue
        DEL.INSTR = ''
        *
        IF POST.STOCK.TO.CASH THEN
            * Restore R.NEW
            R.NEW(SC.ENT.ENTITLEMENT.AMT) = SAVE.ENTITLEMENT.AMT
        END

        RETURN
        *---------------------------
SET.ENTITLEMENT.VARIABLES.I:
        *---------------------------
        CUST.CHARGE.LEVIED = FALSE          ;* BG_100008213
        BROK.CHARGE.LEVIED = FALSE          ;* BG_100008213
        DIARY.ID = FIELD(ID.NEW, ".", 1)
        F.DIARY = '' ; FN.DIARY = 'F.DIARY'
        CALL OPF(FN.DIARY,F.DIARY)
        R.DIARY = ''
        CALL F.READ(FN.DIARY,DIARY.ID,R.DIARY,F.DIARY,ER)
        IF ER THEN
            E ="SC.RTN.MISS.DIARY.REC"
            CALL ERR ; V$ERROR = 1
        END
        *
        EVENT.TYPE = R.DIARY<SC.DIA.EVENT.TYPE>
        R.DIARY.TYPE = ''
        CALL CACHE.READ('F.DIARY.TYPE', EVENT.TYPE, R.DIARY.TYPE, ER)     ;* BG_100011580
        IF ER THEN
            E ="SC.RTN.MISS.DIARY.TYPE.REC.1":FM:EVENT.TYPE
            CALL ERR ; V$ERROR = 1
        END
        DRIPS.FLAG = 0  ;* BG_100008648  S
        IF (R.DIARY.TYPE<SC.DRY.DRIPS> EQ 'YES') THEN
            DRIPS.FLAG = 1        ;* BG_100008648 E
        END
        *
        TRANS.KEY = R.DIARY.TYPE<SC.DRY.TRANSACTION.TYPE>
        GOSUB READ.SC.TRANS.TYPE  ;* BG_100007901
        *
        SETT.TRANS.CODE = ''
        SETT.TRANS.TYPE = ''
        *
        * NEW.SECURITY is submultivalued
        *
        SECURITY.NUMBER = ''
        BROKER.NOM.OUTS = ''
        BROKER.AMT.OUTS = ''
        CUST.AMT.OUTS = ''
        CUST.NOM.OUTS = ''
        DEPOSITORY = ''
        SUB.ACCOUNT = ''          ;* BG_100000586 - Start and End
        CUST.ACCOUNT.CCY = ''
        CUST.AMT.ACY = ''
        CUST.EXCH.RATE = ''
        ENT.BROK.COUNT = DCOUNT(R.NEW(SC.ENT.BR.ENT.KEY), VM)   ;* BG_100002242
        NO.SECS = DCOUNT(R.NEW(SC.ENT.OPTION.DESC),VM)          ;*CI_10036543 S/E
        BORROW.AMT = R.NEW(SC.ENT.BORROW.AMT)
        LENT.AMT = R.NEW(SC.ENT.LENT.AMT)
        ITEM.CNT = 0
        *
        * BG_100008213 - Building ENTITLEMENT.BROKER key list
        * BG_100008213 - exclude BORROW and LENDS from ENTITLEMENT.BROKER keys
        BROKER.NUMBER = ''
        BROKER.NUMBER = R.NEW(SC.ENT.BROKER.NO)
        ENT.BROK.COUNT = 0
        PROC.ENT.BROKER = 0
        TOTAL.EB.COUNT = DCOUNT(R.NEW(SC.ENT.BR.ENT.KEY),VM)

        BR.ENT.KEY.LIST = ''
        FOR EB.CTR = 1 TO TOTAL.EB.COUNT
            IF FIELD(R.NEW(SC.ENT.BR.ENT.KEY)<1,EB.CTR>,'.',7,1)[1,2] NE 'RP' THEN  ;* CI_10036655
                ENT.BROK.COUNT += 1
                PROC.ENT.BROKER = 1
                BR.ENT.KEY.LIST<1,ENT.BROK.COUNT> = R.NEW(SC.ENT.BR.ENT.KEY)<1,EB.CTR>
            END
        NEXT EB.CTR

        POST.STOCK.TO.CASH = ''
        IF DRIPS.FLAG AND R.DIARY.TYPE<SC.DRY.CASH.REMAIN> EQ 'Y' AND NOT(R.NEW(SC.ENT.OPTION)) THEN
            * Determine whether cash remaining from stock are to be assigned to cash settlement record
            NEW.SEC.LIST = R.NEW(SC.ENT.NEW.SECURITY)
            CONVERT SM TO VM IN NEW.SEC.LIST
            LOOP
            WHILE NEW.SEC.LIST
                NEW.SEC.NO = NEW.SEC.LIST<1,1>
                IF NEW.SEC.NO AND NEW.SEC.NO NE R.NEW(SC.ENT.SECURITY.NO) THEN
                    POST.STOCK.TO.CASH = 1
                END
                DEL NEW.SEC.LIST<1,1>
            REPEAT
            IF POST.STOCK.TO.CASH THEN      ;* Assign cash remains of new security to old security to enable nostro posting
                SAVE.ENTITLEMENT.AMT = R.NEW(SC.ENT.ENTITLEMENT.AMT)
                TOTAL.ENT.AMT = SUM(R.NEW(SC.ENT.ENTITLEMENT.AMT))
                FOR I = 1 TO NO.SECS
                    IF R.NEW(SC.ENT.NEW.SECURITY)<1,I> EQ '' THEN         ;* Assign all cash to old security
                        R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,I> = TOTAL.ENT.AMT
                        CASH.POS = I
                    END ELSE      ;* Only stock of new security to be settled
                        R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,I> = 0
                    END
                NEXT I
            END
        END

        RETURN
        *----------------------------
SET.ENTITLEMENT.VARIABLES.II:
        *----------------------------
        FOR B.CTR = 1 TO ENT.BROK.COUNT
            ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
            GOSUB READ.ENTITLEMENT.BROKER
            IF REPO.TRANS THEN
                CONTINUE          ;* repo txns will not be processed txn wise in entitlement
            END
            EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)    ;* BG_100008213
            LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN    ;*BG_100008213
                IF R.NEW(SC.ENT.OPTION.NOM)<1,SS> THEN
                    BROKER.NOM.OUTS<1,SEC.POS,EB.POS> += R.ENT.BROK.REC<SC.ENT.OPTION.NOM,SS>
                END
                *
                IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                    BROKER.AMT.OUTS<1,SEC.POS,EB.POS> += NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) ;* BG_100009749d S/E
                END
            END ELSE
                BROKER.NUMBER<1,EB.POS> = EB.BROKER   ;* BG_100008213
                IF R.NEW(SC.ENT.OPTION.NOM)<1,SS> THEN
                    BROKER.NOM.OUTS<1,SEC.POS,EB.POS> = R.ENT.BROK.REC<SC.ENT.OPTION.NOM,SS>
                END
                *
                IF R.DIARY<SC.DIA.CASH.HOLD.SETTLE> = 'YES' THEN
                    BROKER.AMT.OUTS<1,SEC.POS,EB.POS> = NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>)  ;* BG_100009749d S/E
                END

            END         ;* BG_100008213
            * CI_10029146 source tax deduction moved outside the loop
        NEXT B.CTR
        RETURN
        *-----------------------------
SET.ENTITLEMENT.VARIABLES.III:
        *-----------------------------
        IF NOT(PROC.ENT.BROKER) THEN
            IF (R.NEW(SC.ENT.SEC.NOMINAL)<1,POS> + R.NEW(SC.ENT.OPTION.NOM)<1,SS>) = 0 THEN
                BROKER.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.SEC.NOMINAL)<1,POS>
            END ELSE
                BROKER.NOM.OUTS<1,ITEM.CNT> = ''      ;* Cash Only
            END
            BROKER.AMT.OUTS<1,ITEM.CNT> +=  NEG(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>)          ;* CI_10029146 S/E ; * BG_100009749d S/E
        END ELSE
            IF (R.NEW(SC.ENT.SEC.NOMINAL)<1,POS> + R.NEW(SC.ENT.OPTION.NOM)<1,SS>) = 0 THEN   ;* BG_100009749a S
                CUST.NOM.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.OPTION.NOM)<1,POS>
            END         ;* BG_100009749a E
            FOR B.CTR = 1 TO ENT.BROK.COUNT
                ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
                GOSUB READ.ENTITLEMENT.BROKER
                IF REPO.TRANS THEN
                    CONTINUE
                END
                EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)          ;* BG_100008213
                LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN
                    IF (R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,POS> + R.ENT.BROK.REC<SC.ENT.OPTION.NOM,SS>) = 0 THEN
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> += R.ENT.BROK.REC<SC.ENT.OPTION.NOM,POS>     ;* BG_100009749a S/E
                    END ELSE
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> = '' ;* Cash Only
                    END
                    BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> += NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>)          ;* CI_10029146 S/E ;* BG_100009749d S/E
                END ELSE
                    BROKER.NUMBER<1,EB.POS> = EB.BROKER
                    IF (R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,POS> + R.ENT.BROK.REC<SC.ENT.OPTION.NOM,SS>) = 0 THEN
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> += R.ENT.BROK.REC<SC.ENT.OPTION.NOM,POS>     ;* BG_100009749a S/E
                    END ELSE
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> = '' ;* Cash Only
                    END
                    BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) ;* CI_10029146 S/E ;* BG_100009749d S/E
                END
            NEXT B.CTR
        END
        RETURN
        *----------------------------
SET.ENTITLEMENT.VARIABLES.IV:
        *----------------------------
        IF NOT(PROC.ENT.BROKER) THEN
            BROKER.AMT.OUTS<1,ITEM.CNT> = NEG(R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS>)  ;* BG_100009749d S/E
            * CI_10029146 source tax deduction moved outside the loop
            IF ITEM.CNT GT 0 THEN
                IF (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(BROK.CHARGE.LEVIED) THEN
                    IF R.NEW(SC.ENT.ENTITLEMENT.AMT)<1,SS> < 0 THEN
                        BROKER.AMT.OUTS<1,ITEM.CNT> += R.NEW(SC.ENT.FGN.CHARGES.AMT)
                    END ELSE
                        BROKER.AMT.OUTS<1,ITEM.CNT> -= R.NEW(SC.ENT.FGN.CHARGES.AMT)
                    END
                    BROK.CHARGE.LEVIED = TRUE
                END
            END
        END ELSE
            FOR B.CTR = 1 TO ENT.BROK.COUNT
                ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
                GOSUB READ.ENTITLEMENT.BROKER
                IF REPO.TRANS THEN
                    CONTINUE
                END
                EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)          ;* BG_100008213
                LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN
                    BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> += NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>)          ;* BG_100009749d S/E

                END ELSE
                    BROKER.NUMBER<1,EB.POS> = EB.BROKER
                    BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) ;* BG_100008213 ;* BG_100009749d S/E
                END
                * CI_10029146 source tax deduction moved outside the loop
                IF ITEM.CNT GT 0 AND (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(BROK.CHARGE.LEVIED) THEN
                    IF R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS> < 0 THEN
                        BROKER.AMT.OUTS<1,ITEM.CNT> += R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT>
                    END ELSE
                        BROKER.AMT.OUTS<1,ITEM.CNT> -= R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT>
                    END
                    IF B.CTR = ENT.BROK.COUNT THEN
                        BROK.CHARGE.LEVIED = TRUE
                    END
                END
            NEXT B.CTR
        END
        RETURN
        *---------------------------
SET.ENTITLEMENT.VARIABLES.V:
        *---------------------------
        FOR B.CTR = 1 TO ENT.BROK.COUNT
            ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
            GOSUB READ.ENTITLEMENT.BROKER
            IF REPO.TRANS THEN
                CONTINUE
            END
            EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)    ;* BG_100008213
            LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN

                BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> += R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>

                BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> += NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) * CASH.RATIO ;* CI_10041112  ;* BG_100009749d S/E

            END ELSE
                BROKER.NUMBER<1,EB.POS> = EB.BROKER
                BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> = R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>

                BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>)  * CASH.RATIO ;* CI_10041112  ;* BG_100009749d S/E

            END
            FORMAT.AMT = BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS>
            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
            BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = FORMAT.AMT
            * CI_10029146 source tax deduction moved outside the loop
            IF ITEM.CNT GT 0 THEN
                IF (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(BROK.CHARGE.LEVIED) THEN
                    IF R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS> < 0 THEN ;* CI_10041112

                        BROKER.AMT.OUTS<1,ITEM.CNT> += R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT> * CASH.RATIO        ;* CI_10041112

                    END ELSE

                        BROKER.AMT.OUTS<1,ITEM.CNT> -= R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT> * CASH.RATIO        ;* CI_10041112

                    END
                    IF B.CTR = ENT.BROK.COUNT THEN
                        BROK.CHARGE.LEVIED = TRUE
                    END
                END
            END
            FORMAT.AMT = BROKER.AMT.OUTS<1,ITEM.CNT>
            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
            BROKER.AMT.OUTS<1,ITEM.CNT> = FORMAT.AMT
        NEXT B.CTR
        RETURN
        *----------------------------
SET.ENTITLEMENT.VARIABLES.VI:
        *----------------------------
        FOR B.CTR = 1 TO ENT.BROK.COUNT
            ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
            GOSUB READ.ENTITLEMENT.BROKER
            IF REPO.TRANS THEN
                CONTINUE
            END
            EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)    ;* BG_100008213
            LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN

                BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> += R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>

                BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> += NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) * CASH.RATIO ;* CI_10041112   ;* BG_100009749d S/E

            END ELSE
                BROKER.NUMBER<1,EB.POS> = EB.BROKER
                BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> = R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>

                BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = NEG(R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS>) * CASH.RATIO  ;* CI_10041112    ;* BG_100009749d S/E

            END

            FORMAT.AMT = BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS>
            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
            BROKER.AMT.OUTS<1,ITEM.CNT,EB.POS> = FORMAT.AMT

            * CI_10029146 source tax deduction moved outside the loop
            IF ITEM.CNT GT 0 THEN
                IF (CUST.AMT.OUTS<1,ITEM.CNT> + 0) # 0 AND NOT(BROK.CHARGE.LEVIED) THEN
                    IF R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,SS> < 0 THEN ;* CI_10041112

                        BROKER.AMT.OUTS<1,ITEM.CNT> += R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT> * CASH.RATIO        ;* CI_10041112

                    END ELSE

                        BROKER.AMT.OUTS<1,ITEM.CNT> -= R.ENT.BROK.REC<SC.ENT.FGN.CHARGES.AMT> * CASH.RATIO        ;* CI_10041112

                    END
                    IF B.CTR = ENT.BROK.COUNT THEN
                        BROK.CHARGE.LEVIED = TRUE
                    END
                END
            END

            FORMAT.AMT = BROKER.AMT.OUTS<1,ITEM.CNT>
            CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ENT.CURRENCY),FORMAT.AMT)
            BROKER.AMT.OUTS<1,ITEM.CNT> = FORMAT.AMT
        NEXT B.CTR

        RETURN
        *-----------------------------
SET.ENTITLEMENT.VARIABLES.VII:
        *-----------------------------
        LOCATE R.NEW(SC.ENT.NEW.SECURITY)<1,SS,S2> IN SECURITY.NUMBER<1,1> SETTING SEC.POS ELSE
            ITEM.CNT += 1
            SECURITY.NUMBER<1,ITEM.CNT> = R.NEW(SC.ENT.NEW.SECURITY)<1,SS,S2>
            DEPOSITORY<1,ITEM.CNT> = R.NEW(SC.ENT.DEPOSITORY)
            IF NOT(PROC.ENT.BROKER) ELSE
                FOR B.CTR = 1 TO ENT.BROK.COUNT
                    ENT.BROK.ID = BR.ENT.KEY.LIST<1,B.CTR>
                    GOSUB READ.ENTITLEMENT.BROKER
                    IF REPO.TRANS THEN
                        CONTINUE
                    END
                    EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)
                    LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING EB.POS THEN
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> += R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>
                    END ELSE
                        BROKER.NUMBER<1,EB.POS> = EB.BROKER
                        BROKER.NOM.OUTS<1,ITEM.CNT,EB.POS> = R.ENT.BROK.REC<SC.ENT.NOMINAL,SS,S2>
                    END
                NEXT B.CTR
            END
        END
        RETURN
        *-------------------------------
SET.ENTITLEMENT.VARIABLES.VIII:
        *-------------------------------
        FOR EB.BROK = 1 TO ENT.BROK.COUNT
            * BG_100017097 S
            * In case of stock split with same security determine the position by using loop variable SS
            IF NOT(STOCK.SPLIT.SAME.SEC) THEN
                * BG_100017097 E
                LOCATE SECS<1,SS> IN R.NEW(SC.ENT.SEC.NO)<1,1> SETTING SS.POS THEN ELSE
                    SS.POS = ''
                END
                * BG_100017097 S
            END ELSE
                SS.POS = SS
            END
            * BG_100017097 E
            IF SS.POS THEN
                IF R.NEW(SC.ENT.EVENT.NOMINAL) GT 0 THEN        ;* BG_100009749c S/E
                    CUST.NOM.OUTS<1,POSN> = ABS(R.NEW(SC.ENT.SEC.NOMINAL)<1,SS.POS>)
                END ELSE
                    CUST.NOM.OUTS<1,POSN> = NEG(ABS(R.NEW(SC.ENT.SEC.NOMINAL)<1,SS.POS>))
                END
            END
            ENT.BROK.ID = BR.ENT.KEY.LIST<1,EB.BROK>
            GOSUB READ.ENTITLEMENT.BROKER
            IF REPO.TRANS THEN
                CONTINUE
            END
            EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)
            LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING S.BROK THEN ELSE
                S.BROK = 1
            END
            IF S.BROK = 1 THEN
                BROKER.NUMBER<1,S.BROK> = EB.BROKER
            END
            SNO.POS = ''
            * BG_100017097 S
            * In case of stock split with same security determine the position by using loop variable SS
            IF NOT(STOCK.SPLIT.SAME.SEC) THEN
                LOCATE SECS<1,SS> IN R.ENT.BROK.REC<SC.ENT.SEC.NO,1> SETTING SNO.POS THEN ELSE SNO.POS = ''
                END ELSE
                    SNO.POS = SS
                END
                IF SNO.POS THEN
                    * BG_100017097 E
                    IF R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS> THEN
                        IF R.ENT.BROK.REC<SC.ENT.EVENT.NOMINAL> GT 0 THEN
                            BROKER.NOMINAL.OUTS<1,S.BROK> += ABS(R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>)
                        END ELSE
                            BROKER.NOMINAL.OUTS<1,S.BROK> += NEG(ABS(R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>))
                        END
                    END
                END
            NEXT EB.BROK
            RETURN
            *----------------------------
SET.ENTITLEMENT.VARIABLES.IX:
            *----------------------------
            FOR EB.BROK = 1 TO ENT.BROK.COUNT
                ENT.BROK.ID = BR.ENT.KEY.LIST<1,EB.BROK>
                GOSUB READ.ENTITLEMENT.BROKER
                IF REPO.TRANS THEN
                    CONTINUE
                END
                EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)
                S.BROK.FND = @TRUE    ;* CI_10036655 s
                LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING S.BROK ELSE
                    S.BROK.FND = @FALSE
                END
                IF NOT(S.BROK.FND) THEN
                    BROKER.NUMBER = INSERT(BROKER.NUMBER,1,S.BROK;EB.BROKER)
                    BROKER.NOMINAL.OUTS = INSERT(BROKER.NOMINAL.OUTS,1,S.BROK;0)
                    BROKER.AMT.OUTS = INSERT(BROKER.AMT.OUTS,1,S.BROK;0)
                END         ;* CI_10036655 e
                SNO.POS = ''
                *BG_100017097 S
                * In case of stock split with same security determine the position by using loop variable SS
                IF NOT(STOCK.SPLIT.SAME.SEC) THEN
                    LOCATE SECURITY.NUMBER<1,ITEM.CNT> IN R.ENT.BROK.REC<SC.ENT.SEC.NO,1> SETTING SNO.POS THEN ELSE SNO.POS = ''
                    END ELSE
                        SNO.POS = SS
                    END
                    IF SNO.POS THEN
                        * BG_100017097 E
                        * Qualify Holding less than zero,implies the underlying txn is a sale and the
                        * broker is unsettled.Considering this case the Entitlement Broker record would be
                        * QUALIFY.HOLDING ->  -300
                        * SEC.NOMINAL     ->   300 ( Old Sec )
                        * SEC.NOMINAL     ->  -600 ( New Sec ) Old:New Ratio is 1:2
                        IF R.ENT.BROK.REC<SC.ENT.QUALIFY.HOLDING> GT 0 THEN       ;* CI_10037338 - S
                            BROKER.NOMINAL.OUTS<1,S.BROK> += ABS(R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>)
                        END ELSE
                            IF R.ENT.BROK.REC<SC.ENT.SECURITY.NO> EQ R.ENT.BROK.REC<SC.ENT.SEC.NO,SNO.POS> THEN
                                BROKER.NOMINAL.OUTS<1,S.BROK> += NEG(R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>)
                            END ELSE
                                BROKER.NOMINAL.OUTS<1,S.BROK> += R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>
                            END
                        END     ;* CI_10037338 - E
                        BROKER.AMOUNT.OUTS<1,S.BROK> = 0
                    END

                NEXT EB.BROK
                RETURN
                *---------------------------
SET.ENTITLEMENT.VARIABLES.X:
                *---------------------------
                LOCATE R.NEW(SC.ENT.SECURITY.NO) IN SECURITY.NUMBER<1,1> SETTING POS THEN
                    IF CUST.AMT.OUTS<1,POS> < 0 THEN
                        BROKER.AMT.OUTS<1,POS> += R.NEW(SC.ENT.FGN.CHARGES.AMT)
                    END ELSE
                        BROKER.AMT.OUTS<1,POS> -= R.NEW(SC.ENT.FGN.CHARGES.AMT)
                    END
                    *
                    * Charges added to the first cash amount encountered, even if charges are zero. Therefore
                    * use this logic to apply the currency amounts to the settlement record.
                    *
                    CUST.ACCOUNT.CCY<1,POS> = R.NEW(SC.ENT.ACCOUNT.CURR)          ;* Single-value
                    CUST.AMT.ACY<1,POS> = ABS(R.NEW(SC.ENT.NET.AMT.ACC.CUR))      ;* Single-value
                    CUST.EXCH.RATE<1,POS> = R.NEW(SC.ENT.ACC.EXCH.RATE) ;* Single-value
                    *
                END ELSE
                    ITEM.CNT += 1
                    SECURITY.NUMBER<1,ITEM.CNT> = R.NEW(SC.ENT.SECURITY.NO)
                    BROKER.NOM.OUTS<1,ITEM.CNT> = 0

                    DEPOSITORY<1,ITEM.CNT> = R.NEW(SC.ENT.DEPOSITORY)
                    BROKER.AMT.OUTS<1,ITEM.CNT> = R.NEW(SC.ENT.FGN.CHARGES.AMT)
                    *
                    * Charges added to the first cash amount encountered, even if charges are zero. Therefore
                    * use this logic to apply the currency amounts to the settlement record.
                    *
                    CUST.ACCOUNT.CCY<1,ITEM.CNT> = R.NEW(SC.ENT.ACCOUNT.CURR)     ;* Single-value
                    CUST.AMT.ACY<1,ITEM.CNT> = ABS(R.NEW(SC.ENT.NET.AMT.ACC.CUR)) ;* Single-value
                    CUST.EXCH.RATE<1,ITEM.CNT> = R.NEW(SC.ENT.ACC.EXCH.RATE)      ;* Single-value
                END
                RETURN
                *----------------------------
SET.ENTITLEMENT.VARIABLES.XI:
                *----------------------------
                FOR EB.BROK = 1 TO ENT.BROK.COUNT   ;* BG_100008213 variable S.BROK replaced with EB.BROK
                    ENT.BROK.ID = BR.ENT.KEY.LIST<1,EB.BROK>
                    GOSUB READ.ENTITLEMENT.BROKER
                    IF REPO.TRANS THEN
                        CONTINUE
                    END
                    EB.BROKER = FIELD(ENT.BROK.ID,'.',3,1)
                    LOCATE EB.BROKER IN BROKER.NUMBER<1,1> SETTING S.BROK THEN ELSE
                        S.BROK = 1
                    END
                    IF S.BROK = 1 THEN
                        BROKER.NUMBER<1,S.BROK> = EB.BROKER
                    END
                    SNO.POS = ''
                    * BG_100017097 S
                    * Variable SECURITY.NUMBER will hold security number in field NEW.SECURITY followed by security number in field
                    * SECURITY.NO. In case of stock split with same security, both the field values will be same.

                    IF NOT(STOCK.SPLIT.SAME.SEC) THEN
                        LOCATE SECURITY.NUMBER<1,SS> IN R.ENT.BROK.REC<SC.ENT.SEC.NO,1> SETTING SNO.POS THEN ELSE SNO.POS = ''
                        END ELSE
                            IF SS EQ 1 THEN
                                SNO.POS = 2
                            END
                            IF SS EQ 2 THEN
                                SNO.POS = 1
                            END
                        END
                        IF SNO.POS THEN
                            * BG_100017097 E

                            IF R.ENT.BROK.REC<SC.ENT.QUALIFY.HOLDING> GT 0 THEN       ;* BG_100007911 S/E
                                BROKER.NOMINAL.OUTS<1,S.BROK> = ABS(R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>)
                            END ELSE
                                BROKER.NOMINAL.OUTS<1,S.BROK> = R.ENT.BROK.REC<SC.ENT.SEC.NOMINAL,SNO.POS>
                            END
                        END

                        * BROK.AUTO.SETT has to be built based on flag set in CUSTOMER.SECURITY
                        * Incase SC.ENT.AUTO.BROK.SETT becomes Multi Value, change the subroutine
                        * "SET.ENTL.BROKER.AUTO.SETT"
                        THIS.BROKER = FIELD(ENT.BROK.ID,'.',3)
                        GOSUB SET.ENTL.BROKER.AUTO.SETT
                        IF BR.AUTO.SETT.ARR THEN
                            BR.AUTO.SETT.ARR := VM:THIS.BR.AUTO.SETT
                        END ELSE
                            BR.AUTO.SETT.ARR = THIS.BR.AUTO.SETT
                        END
                    NEXT EB.BROK    ;* BG_100008213 varible S.BROK replaced with EB.BROK
                    RETURN

                    *================================================================================

SET.PT.VARIABLES:

                    SETT.TRANS.CODE = ""
                    STOCK.CASH = 'STOCK'
                    SECURITY.NUMBER = R.NEW(SC.PST.SECURITY.NO)   ;* Multi-value
                    DEPOSITORY = '' ;* GB0100317
                    TRADE.DATE = R.NEW(SC.PST.TRADE.DATE)         ;* Single-value
                    VALUE.DATE = R.NEW(SC.PST.VALUE.DATE)         ;* Single-value
                    TRADE.CCY = ""

                    CALL EB.READ.PARAMETER('F.SC.STD.POS.TRANSF','N','',R.SC.STD.POS.TRANSF,'','','')     ;* BG_100014262
                    TMP.DEL.INSTR = R.SC.STD.POS.TRANSF<SC.SPT.DELIVERY.INSTR>
                    CREDIT.TRANS = R.SC.STD.POS.TRANSF<SC.SPT.SEC.CR.TRANS.CODE>
                    DEBIT.TRANS = R.SC.STD.POS.TRANSF<SC.SPT.SEC.DR.TRANS.CODE>       ;* BG_100007901 e

                    DEL.INSTR = ''  ;* required as multi value of TMP.DEL.INSTR, insert in loop below
                    BROKER.AMT.OUTS = ''
                    CUST.AMT.OUTS = ''
                    BROKER.NOM.OUTS = ''
                    BROKER.NO = ''
                    CUST.PORTFOLIO = ''
                    BROK.AUTO.SETT = ''       ;* CI_10034188 - S/E
                    CUST.PORTFOLIO.TO = ''
                    BROKER.NOM.OUTS.TO = ''
                    CUST.NOMINEE.TO = ''
                    SUB.ACCOUNT.TO = ''
                    * Need to update CU.AUTO.SETT too - Lately introduced!!!
                    * And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
                    * Initializing the same here.
                    *
                    CUST.AUTO.SETT = ''
                    VAL.DATE = ''
                    CUST.NOMINEE = ''
                    SUB.ACCOUNT = ''          ;* BG_100000586 - Start and End
                    *
                    * Position Transfer requires 2 settlement records per security number
                    * Repeat Multivalues For Depostitory From and To.
                    *
                    SEC.NO = DCOUNT(SECURITY.NUMBER,VM)
                    * EN_10000088 E
                    *            Resetting the logic for POSITION.TRANSFER, for every
                    *            POSITION transferred, there was a SC.SETTLEMENT and
                    *            an SC.SETTLE.CUST - Now we are making for every
                    *            SECURITY transferred, we will grouo them together.
                    *            Ex : 3 POSITIONS for Share - A and 2 Position for
                    *            Share - B are transferred - We will 1 SC.SETTLEMENT
                    *            and 1 SC.SETTLE.CUST record for Share - A containing
                    *            all the 3 positions and 1 record for Share - B.
                    *
                    SEC.NO.CNT = DCOUNT(SECURITY.NUMBER,VM)
                    NEW.SEC.NO = ''
                    FOR III = 1 TO SEC.NO.CNT

                        LOCATE SECURITY.NUMBER<1,III> IN NEW.SEC.NO<1,1> SETTING POS THEN

                            BROKER.NOM.OUTS<1,POS,-1> = R.NEW(SC.PST.NO.NOMINAL)<1,III>
                            CUST.PORTFOLIO<1,POS,-1> = R.NEW(SC.PST.SECURITY.ACCT)<1,III>
                            TEMP = ' '
                            IF R.NEW(SC.PST.NOMINEE)<1,III> = '' THEN
                                CUST.NOMINEE<1,POS,-1> = TEMP
                            END ELSE
                                CUST.NOMINEE<1,POS,-1> = R.NEW(SC.PST.NOMINEE)<1,III>
                            END
                            * SUB.ACCOUNT missed previously - adding thesame back
                            IF R.NEW(SC.PST.SUB.ACCOUNT)<1,III> = '' THEN
                                SUB.ACCOUNT<1,POS,-1> = TEMP
                            END ELSE
                                SUB.ACCOUNT<1,POS,-1> = R.NEW(SC.PST.SUB.ACCOUNT)<1,III>
                            END
                            LOCATE CUST.PORTFOLIO<1,POS,III> IN CUST.PORTFOLIO.TO<1,POS,1> SETTING PORT.POS THEN
                                BROKER.NOM.OUTS.TO<1,POS,PORT.POS> += R.NEW(SC.PST.NO.NOMINAL)<1,III>
                            END ELSE
                                INS R.NEW(SC.PST.SECURITY.ACCT)<1,III> BEFORE CUST.PORTFOLIO.TO<1,POS,PORT.POS>
                                INS R.NEW(SC.PST.NO.NOMINAL)<1,III> BEFORE BROKER.NOM.OUTS.TO<1,POS,PORT.POS>
                                IF R.NEW(SC.PST.TO.NOMINEE)<1,III> = '' THEN
                                    TEMP = ''
                                    CUST.NOMINEE.TO<1,POS,PORT.POS> = TEMP
                                END ELSE
                                    CUST.NOMINEE.TO<1,POS,PORT.POS> = R.NEW(SC.PST.TO.NOMINEE)<1,III>
                                END
                                IF R.NEW(SC.PST.SUB.ACC.TO)<1,III> = '' THEN
                                    TEMP = ''
                                    SUB.ACCOUNT.TO<1,POS,PORT.POS> = TEMP
                                END ELSE
                                    SUB.ACCOUNT.TO<1,POS,PORT.POS> = R.NEW(SC.PST.SUB.ACC.TO)<1,III>
                                END
                            END
                        END ELSE
                            INS SECURITY.NUMBER<1,III> BEFORE NEW.SEC.NO<1,POS>
                            INS R.NEW(SC.PST.NO.NOMINAL)<1,III> BEFORE BROKER.NOM.OUTS<1,POS>
                            INS R.NEW(SC.PST.NO.NOMINAL)<1,III> BEFORE BROKER.NOM.OUTS.TO<1,POS>
                            INS R.NEW(SC.PST.SECURITY.ACCT)<1,III> BEFORE CUST.PORTFOLIO<1,POS>
                            INS R.NEW(SC.PST.SECURITY.ACCT)<1,III> BEFORE CUST.PORTFOLIO.TO<1,POS>
                            IF R.NEW(SC.PST.NOMINEE)<1,III> = '' THEN
                                TEMP = ' '
                                INS TEMP BEFORE CUST.NOMINEE<1,POS>
                            END ELSE
                                INS R.NEW(SC.PST.NOMINEE)<1,III> BEFORE CUST.NOMINEE<1,POS>
                            END
                            IF R.NEW(SC.PST.SUB.ACCOUNT)<1,III> = '' THEN
                                TEMP = ' '
                                INS TEMP BEFORE SUB.ACCOUNT<1,POS>
                            END ELSE
                                INS R.NEW(SC.PST.SUB.ACCOUNT)<1,III> BEFORE SUB.ACCOUNT<1,POS>
                            END
                            IF R.NEW(SC.PST.TO.NOMINEE)<1,III> = '' THEN
                                TEMP = ''
                                CUST.NOMINEE.TO<1,POS,1> = TEMP
                            END ELSE
                                CUST.NOMINEE.TO<1,POS,1> = R.NEW(SC.PST.TO.NOMINEE)<1,III>
                            END
                            IF R.NEW(SC.PST.SUB.ACC.TO)<1,III> = '' THEN
                                TEMP = ' '
                                INS TEMP BEFORE SUB.ACCOUNT.TO<1,POS>
                            END ELSE
                                INS R.NEW(SC.PST.SUB.ACC.TO)<1,III> BEFORE SUB.ACCOUNT.TO<1,POS>
                            END
                            INS R.NEW(SC.PST.DEPOSITORY.FROM) BEFORE DEPOSITORY<1,POS>
                            INS R.NEW(SC.PST.DEPOSITORY.TO) BEFORE BROKER.NO<1,POS>
                            INS DEBIT.TRANS BEFORE SETT.TRANS.CODE<1,POS>
                            INS TMP.DEL.INSTR BEFORE DEL.INSTR<1,POS>
                        END
                    NEXT III

                    * DEP.TO / CREDIT.TRANS
                    SEC.CNT = DCOUNT(NEW.SEC.NO,VM)
                    FOR III = 1 TO SEC.CNT
                        DEPOSITORY<1,III+SEC.CNT> = R.NEW(SC.PST.DEPOSITORY.TO)
                        BROKER.NO<1,III+SEC.CNT> = R.NEW(SC.PST.DEPOSITORY.FROM)
                        SETT.TRANS.CODE<1,III+SEC.CNT> = CREDIT.TRANS

                    NEXT III

                    SECURITY.NUMBER = NEW.SEC.NO

                    SECURITY.NUMBER := VM:SECURITY.NUMBER

                    BROKER.NOM.OUTS := VM: BROKER.NOM.OUTS.TO
                    CUST.PORTFOLIO := VM : CUST.PORTFOLIO.TO
                    DEL.INSTR := VM : DEL.INSTR
                    CUST.NOMINEE := VM : CUST.NOMINEE.TO
                    CONVERT ' ' TO '' IN CUST.NOMINEE
                    * SUB.ACCOUNT missed previously
                    SUB.ACCOUNT := VM :SUB.ACCOUNT.TO
                    CONVERT ' ' TO '' IN SUB.ACCOUNT
                    CUST.NOM.OUTS = BROKER.NOM.OUTS     ;*Multi-value
                    CUST.ACCOUNT.CCY = ''
                    CUST.AMT.ACY = ''
                    CUST.EXCH.RATE = ''

                    RETURN
                    *================================================================================

SET.SEC.TRADE.VARIABLES:

                    THREAD.KEY = R.NEW(SC.SBS.THREAD.KEY)         ;* single value
                    IF THREAD.KEY THEN
                        ID.SC.TRA.CODE = ""
                        DR.CODE = ""
                        CR.CODE = ""
                        ID.SC.TRA.CODE = R.NEW(SC.SBS.BR.TRANS.CODE)<1,1>
                        GOSUB READ.SC.TRA.CODE
                        TRANS.KEY = R.SC.TRA.CODE<1>    ;* concat file
                        *        first and only field in sc.tra.code
                        GOSUB READ.SC.TRANS.TYPE
                        IF ID.SC.TRA.CODE = DR.CODE THEN
                            SETT.TRANS.CODE = CR.CODE
                        END ELSE
                            SETT.TRANS.CODE = DR.CODE
                        END
                    END ELSE
                        SETT.TRANS.CODE = R.NEW(SC.SBS.CUST.TRANS.CODE)<1,1>
                    END

                    BROKER.AMT.OUTS = ''
                    CUST.AMT.OUTS = ''
                    BROKER.NOM.OUTS = ''
                    CUST.NOM.OUTS = ''

                    IF R.NEW(SC.SBS.SEC.HOLD.SETTLE) = 'YES' THEN

                        STOCK.CASH = 'STOCK'
                        BROKER.NOM.OUTS = LOWER(R.NEW(SC.SBS.BR.TOT.NOM))   ;* Multi-value
                        CUST.NOM.OUTS = LOWER(R.NEW(SC.SBS.CUST.TOT.NOM))   ;* Multi-value

                        IF R.NEW(SC.SBS.CASH.HOLD.SETTLE) = 'YES' THEN

                            STOCK.CASH = 'BOTH'
                            BROKER.AMT.OUTS = LOWER(R.NEW(SC.SBS.BR.NET.AM.TRD))      ;* Multi-value
                            CUST.AMT.OUTS = LOWER(R.NEW(SC.SBS.CU.NET.AM.TRD))        ;* Multi-value
                        END
                    END ELSE

                        IF R.NEW(SC.SBS.CASH.HOLD.SETTLE) = 'YES' THEN
                            STOCK.CASH = 'CASH'
                            BROKER.AMT.OUTS = LOWER(R.NEW(SC.SBS.BR.NET.AM.TRD))      ;* Multi-value
                            CUST.AMT.OUTS = LOWER(R.NEW(SC.SBS.CU.NET.AM.TRD))        ;* Multi-value
                        END

                    END

                    SECURITY.NUMBER = R.NEW(SC.SBS.SECURITY.CODE) ;* Single-Value
                    DEPOSITORY = R.NEW(SC.SBS.DEPOSITORY)         ;* Single-Value
                    TRADE.DATE = R.NEW(SC.SBS.TRADE.DATE)         ;* Single-Value
                    VALUE.DATE = R.NEW(SC.SBS.VALUE.DATE)         ;* Single-Value
                    TRADE.CCY = R.NEW(SC.SBS.TRADE.CCY) ;* Single-Value
                    BROKER.NO = LOWER(R.NEW(SC.SBS.BROKER.NO))    ;* Multi-value
                    DEL.INSTR = R.NEW(SC.SBS.BR.DELIV.INSTR)      ;* Multi-value
                    SUB.ACCOUNT = R.NEW(SC.SBS.SUB.ACCOUNT)       ;* BG_100000586 - Start and End

                    * Need to update CU.AUTO.SETT too - Lately introduced!!!
                    * And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
                    *
                    CUST.AUTO.SETT = LOWER(R.NEW(SC.SBS.AUTO.CUST.SETT))
                    BROK.AUTO.SETT = LOWER(R.NEW(SC.SBS.AUTO.BROK.SETT))    ;* GLOBUS_EN _10000419 s/e
                    VAL.DATE = R.NEW(SC.SBS.VALUE.DATE)

                    CUST.PORTFOLIO = LOWER(R.NEW(SC.SBS.CUST.SEC.ACC))      ;* Multi-value
                    CUST.NOMINEE = LOWER(R.NEW(SC.SBS.CUST.NOMINEE))        ;* Multi-value
                    SUB.ACCOUNT = LOWER(R.NEW(SC.SBS.SUB.ACCOUNT))          ;* BG_100000586 - Start and End
                    CUST.ACCOUNT.CCY = LOWER(R.NEW(SC.SBS.CU.ACCOUNT.CCY))  ;* Multi-value
                    CUST.AMT.ACY = LOWER(R.NEW(SC.SBS.CU.AMOUNT.DUE))       ;* Multi-value
                    CUST.EXCH.RATE = LOWER(R.NEW(SC.SBS.CU.EX.RATE.ACC))    ;* Multi-value

                    RETURN
                    *================================================================================

SET.SEC.TRANSFER.VARIABLES:

                    CUST.AMT.OUTS = ''
                    CUST.NOM.OUTS = ''
                    BROKER.AMT.OUTS = ''
                    BROKER.NOM.OUTS = ''

                    SETT.TRANS.CODE = R.NEW(SC.STR.TRANSACTION.TYPE)

                    IF R.NEW(SC.STR.SEC.HOLD.SETTLE) = 'YES' THEN
                        STOCK.CASH = 'STOCK'
                        BROKER.NOM.OUTS = R.NEW(SC.STR.NO.NOMINAL)
                        CUST.NOM.OUTS = BROKER.NOM.OUTS

                        IF R.NEW(SC.STR.CASH.HOLD.SETTLE) = 'YES' THEN
                            STOCK.CASH = 'BOTH'
                            BROKER.AMT.OUTS = R.NEW(SC.STR.BR.NET.AMT)      ;* GB0100262
                            CUST.AMT.OUTS = R.NEW(SC.STR.CUST.NET.AMT)
                        END

                    END ELSE
                        IF R.NEW(SC.STR.CASH.HOLD.SETTLE) = 'YES' THEN
                            STOCK.CASH = 'CASH'
                            BROKER.AMT.OUTS = R.NEW(SC.STR.BR.NET.AMT)      ;* GB0100262
                            CUST.AMT.OUTS = R.NEW(SC.STR.CUST.NET.AMT)
                        END
                    END
                    *
                    PARENT.TXN.ID = R.NEW(SC.STR.PARENT.TXN.ID)   ;* EN_10002368/S/E
                    SECURITY.NUMBER = R.NEW(SC.STR.SECURITY.NO)
                    DEPOSITORY = R.NEW(SC.STR.DEPOSITORY)
                    TRADE.DATE = R.NEW(SC.STR.TRADE.DATE)
                    VALUE.DATE = R.NEW(SC.STR.VALUE.DATE)
                    TRADE.CCY = R.NEW(SC.STR.SECURITY.CCY)
                    BROKER.NO = R.NEW(SC.STR.BROKER.NO)
                    DEL.INSTR = R.NEW(SC.STR.DELIVERY.INSTR)
                    IF CMM$PARENT.ID = '' THEN          ;* BG_100007901 s
                        * not a repo security.transfer so use the security.account
                        CUST.PORTFOLIO = R.NEW(SC.STR.SECURITY.ACC)
                    END ELSE
                        * this is from REPO so can follow a couple of routes, for an INTERNAL
                        * repo everything is OK, but otherwise we have badly frigged security
                        * transfer record where the broker & customer are the same so get the
                        * customer from the repo contract details.
                        IF CMM$R.NEW(RP.RT.DEAL.TYPE) = 'INTERNAL' THEN
                            CUST.PORTFOLIO = R.NEW(SC.STR.SECURITY.ACC)
                        END ELSE
                            CUST.PORTFOLIO = CMM$R.NEW(RP.BANK.PORTFOLIO)
                        END
                    END   ;* BG_10007901 e
                    SUB.ACCOUNT = R.NEW(SC.STR.SUB.ACCOUNT)       ;* BG_100000587 - Start and End

                    * Need to update CU.AUTO.SETT too - Lately introduced!!!
                    * And check the VALUE.DATE for calling AUTO.SETTLEMENT!!!
                    *
                    CUST.AUTO.SETT = R.NEW(SC.STR.AUTO.CUST.SETT)
                    BROK.AUTO.SETT = R.NEW(SC.STR.AUTO.BROK.SETT) ;* GLOBUS_EN_10000419 s/e
                    VAL.DATE = R.NEW(SC.STR.VALUE.DATE)
                    CUST.NOMINEE = R.NEW(SC.STR.NOMINEE.CODE)
                    CUST.ACCOUNT.CCY = R.NEW(SC.STR.CU.ACCOUNT.CCY)
                    CUST.AMT.ACY = R.NEW(SC.STR.CUST.NET.AMT)
                    CUST.EXCH.RATE = R.NEW(SC.STR.CU.ACC.EX.RATE)
                    BR.ACCOUNT.CCY = R.NEW(SC.STR.BR.ACCOUNT.CCY)
                    BR.AMT.ACY = R.NEW(SC.STR.BR.NET.AMT)
                    BR.EXCH.RATE = R.NEW(SC.STR.BR.ACC.EX.RATE)

                    *
                    * Conversion only applies to SECURITY.TRANSFER
                    * Convert CUST.AMT.OUTS from Account Ccy to Security Ccy if different
                    *
                    * CUST.AMT.OUTS can be multivalued. ; * GB0100264

                    IF TRADE.CCY THEN
                        IF CUST.ACCOUNT.CCY AND CUST.EXCH.RATE AND TRADE.CCY NE CUST.ACCOUNT.CCY THEN
                            CCY1 = TRADE.CCY
                            CCY2 = CUST.ACCOUNT.CCY
                            Y1 = ''
                            Y2 = CUST.AMT.OUTS
                            Y4 = CUST.EXCH.RATE
                            GOSUB CALC.EXCHRATE
                            CALL SC.FORMAT.CCY.AMT(TRADE.CCY,Y1)
                            CUST.AMT.OUTS = Y1
                        END
                        IF BR.ACCOUNT.CCY AND BR.EXCH.RATE AND TRADE.CCY NE BR.ACCOUNT.CCY THEN
                            CCY1 = TRADE.CCY
                            CCY2 = BR.ACCOUNT.CCY
                            Y1 = ''
                            Y2 = BROKER.AMT.OUTS
                            Y4 = BR.EXCH.RATE
                            GOSUB CALC.EXCHRATE
                            CALL SC.FORMAT.CCY.AMT(TRADE.CCY,Y1)
                            BROKER.AMT.OUTS = Y1
                        END
                    END
                    *
                    RETURN

                    *================================================================================
SET.SC.SEC.TRADE.CUST.DETAIL.VARIABLES:
                    * set variables from sc.sec.trade.cust.detail application
                    * BG_100014262 new subroutine,

                    SETT.TRANS.CODE = R.NEW(SC.STD.TRANS.CODE)
                    BROKER.AMT.OUTS = ''
                    CUST.AMT.OUTS = ''
                    BROKER.NOM.OUTS = ''
                    CUST.NOM.OUTS = ''
                    IF R.NEW(SC.STD.SEC.HOLD.SETTLE) = 'YES' THEN
                        STOCK.CASH = 'STOCK'
                        CUST.NOM.OUTS = LOWER(R.NEW(SC.STD.CUST.TOT.NOM))   ;* Multi-value
                        IF R.NEW(SC.STD.CASH.HOLD.SETTLE) = 'YES' THEN
                            STOCK.CASH = 'BOTH'
                            CUST.AMT.OUTS = LOWER(R.NEW(SC.STD.CU.NET.AM.TRD))        ;* Multi-value
                        END
                    END ELSE
                        IF R.NEW(SC.STD.CASH.HOLD.SETTLE) = 'YES' THEN
                            STOCK.CASH = 'CASH'
                            CUST.AMT.OUTS = LOWER(R.NEW(SC.STD.CU.NET.AM.TRD))        ;* Multi-value
                        END
                    END
                    SECURITY.NUMBER = R.NEW(SC.STD.SECURITY.NO)   ;* Single-Value
                    DEPOSITORY = R.NEW(SC.STD.DEPOSITORY)         ;* Single-Value
                    TRADE.DATE = R.NEW(SC.STD.TRADE.DATE)         ;* Single-Value
                    VALUE.DATE = R.NEW(SC.STD.VALUE.DATE)         ;* Single-Value
                    TRADE.CCY = R.NEW(SC.STD.TRADE.CCY) ;* Single-Value
                    DEL.INSTR = R.NEW(SC.STD.CU.DELIV.INSTR)      ;* Single-value
                    SUB.ACCOUNT = R.NEW(SC.STD.SUB.ACCOUNT)       ;* Single-value
                    CUST.AUTO.SETT = R.NEW(SC.STD.AUTO.CUST.SETT)
                    VAL.DATE = R.NEW(SC.STD.VALUE.DATE)
                    CUST.PORTFOLIO = R.NEW(SC.STD.CUST.SEC.ACC)   ;* Single-value
                    CUST.NOMINEE = R.NEW(SC.STD.CUST.NOMINEE)     ;* Single-value
                    SUB.ACCOUNT = R.NEW(SC.STD.SUB.ACCOUNT)       ;* * Single-value
                    CUST.ACCOUNT.CCY = R.NEW(SC.STD.CU.ACCOUNT.CCY)         ;* Single-value
                    CUST.AMT.ACY = R.NEW(SC.STD.CU.AMOUNT.DUE)    ;* Single-value
                    CUST.EXCH.RATE = R.NEW(SC.STD.CU.EX.RATE.ACC) ;* Single-value
                    BROKER.NO = ''  ;* no brokers
                    BROK.AUTO.SETT = ''
                    THREAD.KEY = R.NEW(SC.STD.THREAD.KEY)         ;* single value ; * BG_100014693

                    RETURN
                    *================================================================================
CALC.EXCHRATE:
                    *--------------
                    *
                    E = "" ; ETEXT = "" ; RET.CODE = ""
                    Y3 = '' ; Y5 = '' ; Y6 = ''
                    *
                    IF CCY1 = '' OR CCY2 = '' THEN
                        ETEXT ='SC.RTN.BUY.OR.SELL.CCY.MISS.9'
                    END ELSE
                        CALL EXCHRATE("1", CCY1, Y1, CCY2, Y2, Y3, Y4, Y5, Y6, RET.CODE)
                    END
                    IF ETEXT > "" THEN
                        E = ETEXT
                    END
                    *
                    RETURN
                    *================================================================================

BUILD.SEC.POS.ID.LIST:
                    * GB0100571 Lookup array for SEC.TRANS.ID

                    SEC.POS.ID.LIST = ''
                    USED.SEC.POS.ID.LIST = '' ;* GB0100718 Use amounts in array only once
                    SEC.NO = DCOUNT(SECURITY.NUMBER,VM)
                    FOR SS = 1 TO SEC.NO
                        PORT.NO = DCOUNT(CUST.PORTFOLIO<1,SS>,SM)
                        FOR II = 1 TO PORT.NO
                            * Each security has one depository and can have multiple portfolio and nominee.

                            SEC.POS.ID.LIST<1,SS,II> = CUST.PORTFOLIO<1,SS,II>
                            SEC.POS.ID.LIST<1,SS,II>:= ".":SECURITY.NUMBER<1,SS>
                            SEC.POS.ID.LIST<1,SS,II>:= ".":DEPOSITORY<1,SS>
                            SEC.POS.ID.LIST<1,SS,II>:= ".":CUST.NOMINEE<1,SS,II>
                            SEC.POS.ID.LIST<1,SS,II>:= "...":SUB.ACCOUNT<1,SS,II>     ;* BG_100007998 S/E    ; * BG_100000587 - Start and End
                        NEXT II
                    NEXT SS

                    RETURN

                    *================================================================================
SET.ENTL.BROKER.AUTO.SETT:

                    IF THIS.BROKER THEN
                        THIS.BR.AUTO.SETT = ''
                        IF THIS.BROKER EQ R.NEW(SC.ENT.DEPOSITORY) THEN     ;* CI_10036048 S
                            THIS.BR.AUTO.SETT = R.NEW(SC.ENT.AUTO.BROK.SETT)
                        END ELSE    ;* CI_10036048 E
                            CALL F.READV(FN.CUSTOMER.SECURITY, THIS.BROKER, THIS.BR.AUTO.SETT, SC.CSC.AUTO.BROK.SETT, F.CUSTOMER.SECURITY, ERR.CUSTOMER.SECURITY)
                        END         ;* CI_10036048 S/E
                        IF NOT(THIS.BR.AUTO.SETT) THEN
                            THIS.BR.AUTO.SETT = 'NO'
                        END
                    END ELSE
                        THIS.BR.AUTO.SETT = 'NO'
                    END
                    RETURN
                    *================================================================================
READ.SC.TRA.CODE:
                    * Read the SC.TRA.CODE concat file

                    YERR = ''
                    R.SC.TRA.CODE = ''
                    CALL CACHE.READ('F.SC.TRA.CODE',ID.SC.TRA.CODE,R.SC.TRA.CODE,YERR)
                    RETURN
                    *================================================================================

READ.SC.TRANS.TYPE:
                    * Read the SC.TRANS.TYPE record

                    CALL CACHE.READ('F.SC.TRANS.TYPE',TRANS.KEY,R.SC.TRANS.TYPE,'')   ;* BG_100011580
                    DR.CODE = R.SC.TRANS.TYPE<SC.TRN.SECURITY.DR.CODE>
                    CR.CODE = R.SC.TRANS.TYPE<SC.TRN.SECURITY.CR.CODE>

                    RETURN
                    *==================================================================================
READ.ENTITLEMENT.BROKER:

                    ENT.ERR = ''
                    REPO.TRANS = 0
                    IF FIELD(ENT.BROK.ID,'.',7,1)[1,2] = 'RP' THEN
                        REPO.TRANS = 1
                    END
                    IF REPO.TRANS THEN
                        RETURN
                    END
                    R.ENT.BROK.REC = ''
                    CALL F.READ(FN.ENTITLEMENT.BROKER,ENT.BROK.ID,R.ENT.BROK.REC,FV.ENTITLEMENT.BROKER,ENT.ERR)
                    IF ENT.ERR THEN
                        GOSUB FATAL.ERR
                    END ELSE
                        IF POST.STOCK.TO.CASH THEN
                            TOTAL.ENT.AMT = 0
                            FOR I = 1 TO NO.SECS
                                TOTAL.ENT.AMT += R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,I>
                                R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,I> = 0
                            NEXT I
                            R.ENT.BROK.REC<SC.ENT.ENTITLEMENT.AMT,CASH.POS> = TOTAL.ENT.AMT
                        END
                    END
                    RETURN
*****************
ASSIGN.SEC.NO:
**************
                    SECS<1,-1> = TMP.SEC
                    IF R.NEW(SC.ENT.SEC.NOMINAL)<1,SS> THEN
                        SECS.NOM<1,-1> = R.NEW(SC.ENT.SEC.NOMINAL)<1,SS>
                    END ELSE
                        SECS.NOM<1,-1> = 0
                    END
                    RETURN
                    *================================================================================
PGM.END:

                END

