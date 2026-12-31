*-----------------------------------------------------------------------------
* <Rating>12260</Rating>
*-----------------------------------------------------------------------------
* Version 97 15/05/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.49.2 released on 07/04/90
    SUBROUTINE EOD.FX(FX.ID,SOD.MAT)
*
*                          FOREIGN.EXCHANGE END OF DAY
*
*                          AUTHOR  :-   UNKNOWN
*                          AMENDED :-   C PIUMARTA
*
*------------------------------------------------------------------------
*
* 02/05/91 - GB9100107
*            Redimension account record array to AC.AUDIT.DATE.TIME
*
* 15/10/92 - GB9200941
*            Replace EOD.ACCOUNTING calls with EB.ACCOUNTING.
*
* 07/01/93 - GB9300047
*            Call EB.ACCOUNTING with SAO not SYS - otherwise ACCOUNTING
*            is invoked no EOD.ACCOUNTING.
*
* 10/02/94 - GB9400151
*            Use a call indicator of 'U' rather than 'E' in call to
*            LIMIT.CHECK
*
* 27/04/94 - GB9400547
*            Two more arguments added to  FX.ACCRUAL.CALC which return
*            the Number of Days that have been used for accrual. This
*            has to be passed to EOD.ACCRUALS.PRINT when printing the
*            report.
*
* 22/08/94 - GB9400964
*            Ensure that the first leg of a swap deal is written to
*            history if the second leg is reversed.
*
* 04/05/95 - GB9500566
*            Modified to fix problem with updating of the CUSTOMER.FOREX
*            link file when a fx spot deal has one side back-valued
*            and the other side is forward from today and a static change
*            is done to the counterparty on the entry date of the deal.
*            Since the deal is normally moved to history due to the
*            value defined in FX.PARAMETERS, the modification now
*            removes the link from the customer forex file when the
*            deal is new and either side has a value date > than
*            the number of days required for moving to history.
*            Modified in local routine FX.CONSOLIDATION.
*
* 16/05/95 - GB9500584
*            The FX.COUNTERPARTY file was always being chosen irrespective of a Broker/
*            Cparty verification. This has been altered to use the Cparty/Broker
*            file appropriately by choosing the F.FX.UNCONF variable insted of
*            F.FX.UNCONF.CPARTY file that was earlier being deleted
*
* 23/11/95 - GB9501427.
*            Move the restore of the saved Moved and Matured markers
*            after the call to Accum Balances subroutine to within
*            the Interest Hedge processing. This will stop unwanted
*            CRB entries for future delivery dates being raised.
*
* 03/05/96 - GB9600556.
*            Utilise the new Forex status field for movement from FWD to
*            SPT for any reason. This will keep the CRF in step.
*            Also use the new field for MAT or REV.
*
* 17/06/97 - GB9700727
*            The previous change introducing the status field could not
*            initially rely on it being there. This has caused a problem
*            where mismatches still occur.
*            The field can be relied on now.
*
* 03/09/97 - GB9701010
*            Populate FX.STATUS to either SPT or FWD if it hasn't been
*            set before.
*
* 18/09/97 - GB9500180
*            Call FX.CONF.DELIVERY to raise a confirmation intruction
*            whenever a takedown happens
*            For Multi-Rate option contracts the forward rate must be set
*            to the OPTION.RATE when the OPTION.RATE.DATE is reached.
*
*            Raise a consol entry for any outstanding amounts
*
* 20/10/97 - GB9701178
*            Change the value dates used in raising unused amount spot date
*            Call FX.LIMITS if the outstanding amounts have changed
*            as a result of change in the rate.
*
* 23/10/97 - GB9701231
*            Update the outstanding option amount only if option deal
*
* 28/10/97 - GB9701254
*            The limits call when the other side of the outstanding
*            amount changed fell in the batch because of R.OLD not
*            being set before the call was being made and FX.LIMITS
*            was using R.OLD
*            The CRF link was not being removed
*
* 29/10/97 - GB9701260
*            Rolling of the forward rate from the option rate table
*            was not occuring on the correct date.
*            The call to LIMITS for any outstanding amount was being
*            initiated even when there was no outstanding amounts.
*            Consol entries for outstanding amount were being raised
*            for the wrong date.
*
* 10/11/97 - GB9701316
*            Reversals of delivery amounts from CRF relating to the
*            contract must determine the old status from a status
*            field on the file RE.FOREX.OPTION
*
* 09/12/97 - GB9701444
*            On moving the forex record to the history file the program
*            overwrites the status field on all the delivery legs by
*            performing a field level move instead of value level move.
*            This move was redundant in any case and needs to be removed
*            from the code.
*            SPT does not get changed to MAT when delivery changes happen
*            to coincide with a delivery leg maturing.
*
* 10/12/97 - GB9701452
*            The status on the delivery legs on the lastest record in
*            the history file must be set to 'REV' if the deal was
*            reversed.
*
* 18/12/97 - GB9701430
*            This program checks for a change in the fields
*            SPOT.REVAL.BOOKING & FWD.REVAL.BOOKING and if changed
*            calls EOD.CHANGE.REVAL.PARAMS to do further processing
*            with regards to these changes. Since these two fields
*            have a more generic meaning the processing for changes
*            to these fields has been moved to another program in the
*            batch and hence does not need to be performed here.
*
* 02/03/98 - GB9800193
*            The fix done by PIF GB9701316 has created a bug in non-option
*            forex spot deals. The fix should have addressed both types
*            of deals.
*            The history record update in the forex file
*            is incomplete. Must use the sub-routine AUTH.AND.HIST.WRITE
*
* 09/03/98 - GB9800226
*            Still haveing problems with the STATUS field. When the
*            Status field is null and the deal matures the next day. The
*            Status is being set to FWD rather than SPT.
*
* 21/05/98 - GB9800535
*            When writing a history record do not increase the Curr
*            No within this program as it is done in the called routine
*            and therefore it is increased by two.
*            Also the History record write is done within the routine
*
* 10/07/98 - GB9800836
*            Introduce new revaluation type - SF.
*
* 09/07/98 - GB9800872
*            Cannot use AUTH.AND.HIST.WRITE to write the history recs
*            as it overwrite EXTERN fields.So we need to do the writes
*            within this program.
*
* 23/07/98 - GB9800921
*            Make accrual processing a callable routine
*
* 30/07/98 - GB9800968
*            Ordinary Option Contracts raise consol entries every day
*
* 03/06/98 - GB9801002
*            If the contract used a treasury rate the program must
*            create a reversal entry for the marketing suspense a/c
*            Also adjust the local equivalent amount on the CRF entry
*            with the exchange profit subtracted from the local equiv
*            side of the deal.
*
* 07/08/98 - GB9801032
*            Check for the existence of FX.OLD.MKT.DEALS before deciding
*            whether or not the reversing mkt entry needs to be raised.
*
* 28/08/98 - GB9801091
*            An un-initialised variable causes a message in the end of day
*
* 03/12/98 - GB9801520
*            Marketing Exchange not being revrsed at value date
*            for on FOREX deals.
*
* 09/12/98 - GB9801551
*            Program needs to use the earlier date of the delivery dates
*            if they happen to be different in a delivery tranche.
*
* 03/02/99 - GB9900140
*            A reversal of a forex contract does not reverse out
*            marketing exchange entry for the suspense account.
*
* 16/06/99 - GB9900809
*            A call to EB.ACCOUNTING added by PIF GB9900140 was creating
*            double entries being passed for marketing exchange P&L
*
* 08/07/99 - GB9900385
*            Removing the FORWARD entry for the later leg of
*            the contract, as real entries for the both legs has been
*            created on the earlier leg of the contract.
*
* 16/12/99 - GB9901817
*            In the select statement the file name is hard-coded.
*
* 24/02/00 - GB0000286
*            Remove select of STMT.ENTRY and simply call EB.ACCOUNTING
*            to reverse forward entries.
*
* 02/07/00 - GB0001562
*            Fix dynamic array bug
*
* 07/11/01 - CI-10000450/GB0001572
*            FX delivery charges stipulated on option date does not
*            produce stmt.entry.
*
* 12/02/02 - CI_10000965 / GB0101359
*            EOD crash in batch FX.END.OF.DAY, job FX.END.OF.DAY with no
*            error  message
*
* 10/03/02 - CI_10001154
*            Reversing FX Option deal on Spot Date generates
*            SWIFT/Advice (300) on EOD.
*
* 02/05/02 - CI_10001739
*            To check holiday when SOD.MAT is set to 'YES'
*
* 09/05/02 - CI-101855 / GB0101855
*            Takeover of GB0101855
*            Changes has been made so that on reversal of an
*            FW deal type contract the REC.CONSOL.SPEC.ENTRY
*            is updated with the correct contract ID
*
* 02/09/02 - CI_10003451
*            Option Outstanding amount Wrongly Updated (FX FWD)
*            It should show 0 when the contract is matured, it is now show
*            ing negative amount.
*
* 23/09/02 - GLOBUS_EN_10001203
*            Conversion Of all Error Messages to Error Codes
*
* 21/11/02 - CI_10004844
*          - Included the insert of STANDARD.SELECTION & DAO
*
* 06/01/03 - EN_10001563
*            I_RE.INIT.CON insert routine is made obsolete
*            modifications are done to make a call to
*            RE.INIT.CON
*
* 12/03/03 - CI_10007286/GB0300122
*            Option Outstanding amount Wrongly Updated (FX FWD)
*            CI_10003451 forgot array index of delivery status FX.STATUS
*
* 30/05/03 - CI_10009542
*          - Error with FX accounting.
*          - Raises the entries with asset type fxfwd instead of fxspot.
*
* 04/06/03 - BG_100004342
*            As a result of m/t the batch job FRA.EOD.PROCESSING and
*            FRA.SOD.PROCESSING this routine has been modified to
*            processes the following aspects of the contract life
*            cylcle for a single contract. Hereafter this routine
*            acccepts two arguments:
*            1-  FX.ID - FX Contract Id to be processed.
*            2 - SOD.MAT - '1' if called by FRA.SOD.PROCESSING.
*                        - '0' if called by FRA.EOD.PROCESSING.
*
* 28/07/03 - CI_10011190
*            FX Deals movement to History
*
* 07/08/03 - CI_10009974
*            Imbalance in GL.
*
* 19/08/03 - CI_10011820
*            EB.SYSTEM.SUMMARY imbalance in Forward FX deal
*            NOREVAL to be passed to RE.CONSOL.UPDATE
*
* 11/09/03 - EN_10002012
*            Spot contract and multiple rates for same day takedown
*
* 29/09/03 - CI_10013065
*            FX MISSING IN BASE FILE ERROR - HK environment
*
* 07/10/03 - CI_10013270
*            Mismatch created when an FX deal matured on holiday date.
*
* 14/10/03 - CI_10013552
*            LIMIT.DAILY.OS records missing
*            when run the FX.END.OF.DAY program
*
* 14/11/03 - BG_100005642
*          - Multiple take up FX option contract.
*
* 01/12/03 - CI_10015372
*          - GL difference due to Mkt Exchange profit.
*
* 26/12/03 - CI_10016147
*            FX forward deals double entries
*
* 20/01/04 - CI_10016720
*            Option Outstanding amount Wrongly Updated
*
* 19/02/04 - BG_100006254
*            Transaction Management and Performance Fixes
*            Fix applied on the usage of RELEASE and F.RELEASE Commands
*
* 11/03/04 - CI_10017916
*            Option Outstanding amount Wrongly Updated
*            Removed the assignment statement for the Variable NEXT.DATE and
*            the same is assigned in I_FX.EOD.PROCESSING.COMMON with NEXT.WORKING.DAY
*
* 12/04/04 - CI_10018690
*            Wrong RE.CONSOL.SPEC.ENTRY generated after upgrade
*
* 21/04/04 - CI_10019200
*            Status of FX Forward Contract is not updated as FWD
*            after COB.
*
* 21/05/04 - CI_10020046
*            FX Limit at EOD Not Released.
*
* 25/05/04 - EN_100002282
*            Non Stop processing for FX
*
* 13/08/04 - CI_10022149
*            COB Hangs while processing Multi Rate Contract
*
* 27/08/04 - CI_10022623
*            Problems in updation of FX FWD OPTION OS.AMT
*
* 07/09/04 - CI_10022909
*            Memory errors during COB in FX EOD
*
* 08/09/04 - CI_10022941
*            Contingent entries are not getting reversed if
*            FX contract is reversed
*
* 28/09/04 - BG_100007335
*            Bug Fixes for G15.0.02 - Variable undefined problem
*
* 30/09/04 - GLOBUS_BG_100007236
*            Replacement of all the READ's and DBR's with CACHE.READ for
*            performance enhancement.
*
* 21/10/04 - CI_10024096
*            Wrong Mkt.Exchg.profit posted when DEAL date is backdated
*            and less than VALUE date.
*
* 25/10/04 - CI_10024150
*            SPEC.ENTERIES not getting generated for option contracts
*
* 28/10/04 - CI_10024283
*            When FX contracts moves to history, status of the contract moves
*            from MAT to REV
*            Moved the Deletion of FX.HISTORY.TODAY related code
*            from PROCESS.CONTRACT para to READ.HIST.TODAY para
*
* 08/11/04 - CI_10024584
*            OS.AMT was not getting updated on the Delivery date
*
* 09/11/04 - BG_100007593
*            YCURR.NO Was Not Intialised.
*
* 19/11/04 - CI_10024805
*            Performance changes - moving updation of CUSTOMER.FOREX
*            to a POST job to avoid locking
*
* 04/01/05 - CI_10026066
*            No CRF entries generated- back value/sell dated FX deals
*            and option deals
*
* 21/06/05 - CI_10031422
*            Report FX.EXCEPTIONS is not showing details of
*            unauthorised FX contracts.
*
* 27/06/05 - CI_10031626
*            Problem with int.A/C reversal entry for MKT.EXCH
*
* 30/06/05 - CI_10031758
*            System updated the wrong exchange rate in the RE.CONSOL.SPEC.ENTRY
*            for the FX contract.
*
* 04/07/05 - BG_100009025
*            Changes done in the cd CI_10031758 has been reverted due to EOD crash.
*
* 05/07/05 - CI_10031910
*            Unassigned Variables in cob - Forex exception processing
*
* 07/07/05 - CI_10032054
*            Reversed Contracts still exist in RE.CONSOL.FOREX and
*            Mismatch report reports this key without any amount.
*
* 05/08/05 - CI_10033111
*            COB Variable(SORT.DATA) previously undefined in EOD.FX
*
* 17/08/05 - CI_10033535
*            Mismatch created for the matured FX deals when SOD.MAT
*            is set to 'YES'. Amount.Lcy is populated incorrectly in Spec.
*
* 24/08/05 - CI_10033815
*            Incorrect MKT.EXCH.PROFIT posted- to int A/C in STMT.ENTRY
*
* 30/08/05 - CI_10034036
*            Accounting issue in Split Value forex Deals-Contract not
*            maturing on earliest value date
*
* 07/09/05 - CI_10034356
*            COB crash in Sys.End.of.Day5, for the backdated deals moved
*            to history on the same day's COB.
*
* 13/09/05 - CI_10034573
*            When a FX time option is input with multiple deliveries and
*            with SOD.MAT set to YES, the respective deliveries doesn't
*            get matured during the start of the day.
*
* 29/09/05 - CI_10035125
*            On Maturity Reverse the FWD entries first, then generate the
*            real entries. This change was a result of the override in
*            contract showing doubled amount for Overdraft balance.
*
* 27/01/06 - BG_100010112
*            Deals with MAT.SOD as 'yes' generates duplicate spec. entries
*            during split month end.
*
* 17/02/06 - CI_10039079
*            Mismatch report displays cal key with missing from base file
*            error for reversed contracts. Reverse out the changes under
*            CI_10032054.
*
* 17/03/06 - CI_10039800
*            Mismatch in FX after the maturity of the contract for a multi
*            rate option with no delivery instruction specified .
*
* 24/05/06 - CI_10041380
*            RE.CONSOL.FOREX does not get cleared even after reversing
*            the contract,which leads to "MISSING IN BASE FILE" error
*            in the mismatch report
*
* 14/07/06 - BG_100011667
*            Initialise variables RESFWDCR,DR,SWAPCR,DR. Here these
*            variables are not part of the common I_EU.REPOST.CURR.FX.COMMON.
*
* 23/08/06 - CI_10043539
*            Exception log error when FX is kept in $NAU
*
* 19/09/06 - CI_10044167
*            For split value dated contracts,CUSTOMER.FOREX is not deleted
*            even after it moved to history.
*
* 17/10/06 - BG_100012254
*            Un-initialised Variables in cob - Fx.sod processing
*
* 17/10/06 - BG_100012258
*            FX-contract status changed to MAT before Maturity date
*
* 01/11/06 - CI_10045201
*            System moves fx records to history before raising the spec entry
*            which results in a crash in SYSTEM.END.OF.DAY5
*
* 31/01/07 - BG_100012865
*            When Accrual category fields are changed in FX.PARAMETERS,
*            todays accrual entries has to be posted to the new reserved category fields
*            during EOD.
*
* 22/02/07 - BG_100013003
*            Splitting of EOD.FX partially for compiler Rating.
*
* 08/03/07 - CI_10047693
*            Un-initialised variable error for the variable NEW.RECORD.
*
* 26/03/07 - EN_10003186
*            Re-Write of FX Multi-Rate Option Contracts.
*
* 20/04/07 - BG_100013632
*            The transaction code is incorrect for FXOPTnnn and FXFWDmmm asset types.
*
* 15/05/07 - CI_10049034
*            For option deals(FW,FWSR and FWMR) the file RE.FOREX.OPTION is not
*            getting deleted except during reversal.
*            - Changes have been made to delete the file as and when the consol
*              file RE.CONSOL.FOREX is deleted.
*
* 31/05/07 - BG_100013760
*            The defaulting of Accounts for a multi-rate during insertion of
*            last unscheduled delivery is not happening correctly.
*
*  01/06/07 - CI_10049391
*            Changing the ID of FX.REPORTING.LIST
*
* 27/06/07 - CI_10050091
*            Move the FX contracts to history based on farthest of value dates
*            in a split value dated FX contract.
*
* 17/07/07 - BG_100014641
*            Balancing entries generated for FX with REVAL.TYPE = SL or IN or IH or SF
*
* 07/08/07 - BG_100014850
*            POS.TRANSACTION file is not deleted when AMORT.POSITION = BOTH or Y
*
* 18/09/07 - BG_100015210
*            Position Accounting  - Generation of Accounting
*            The new routine EB.POS.ACCOUNTING is getting called on Mat date
*            and whenever the position gets updated
*            Ref:SAR-2007-03-14-0005
*
* 27/09/07 - EN_10003479
*            FX to update the crf balance file EB.CONTRACT.BALANCES.
*
* 22/10/07 - BG_100015516
*            Mismatch in Fx Multi-Rate option contract when crossing the delivery date.
*            The FWD to SPT movement does not happen on the day of maturity for a
*            cross currency contract with a long holiday setup.
*
* 26/11/07 - BG_100016014
*            The FWD to SPT movement does not happen on the day of maturity for a
*            cross currency contract with a long holiday setup for a normal FX FW contract.
*            Rating Reduction
*
* 03/12/07 - BG_100015236
*            Changes were made not to process the option FWD contracts for a
*            split month and with SOD.MAT as 'Y'.It is processed by EOD.FX.1
*
* 10/12/07 - BG_100016233
*            Mismatch for FWMR contracts after a partial delivery.
*            The condition to remove the contract from link file is
*            added for option contracts with split deliveries.
*
* 10/12/07 - BG_100016233
*            Rate Reduction.
*
* 19/12/07 - BG_100016394
*            Spec entry for reversal is not raised when an option contract
*            with out any deleiveries is reversed.
*
* 29/01/08 - BG_100016867
*            Check if Consol.key exist before calling Re.update.link.file
*
* 17/03/08 - BG_100017755
*            Changes done to fix FX mismatch bacause of dummy ECB record
*            with stmt entry ids.
*
* 08/04/08 - BG_100009100
*            For FX.MULTI.RATE option position entries are not raised correctly.
*            Changes done to call EB.POS.ACCOUNTING at the end of processing.
*
* 13/11/08 - BG_100020820
*            New field CONTRACT.VALUE.DATE is introduced in STATIC.CHANGE.TODAY to update
*            Value date in EB.CONTRACT.BALANCES
*
* 16/03/09 - BG_100022703
*            FX.UNCONF.CPARTY, FX.UNCONF.BROKER files are causing locking problems
*
* 29/04/09 - EN_10004064
*            Moving Link file update from Application process to Core.
*            Update STATIC.CHANGE.TODAY with txn.code as 'STA'
*
* 20/05/09 - CI_10063023
*            COB crash in FX.START.OF.DAY due to "UNIQUE CONSTRAINT ERROR" in oracle database.
*
* 01/06/09 - BG_100023864
*            After upgrade process, forex option contract with SOD.MAT set to YES
*            is not matured during start of day.
*
* 26/06/09 - BG_100024288
*            Revaluation for Multi Rate Option deal does not seem to be correct
*            after intorducing delivery
*
* 10/10/09 - EN_10004353
*            Removal of EOD.FX.1 and FX.START.OF.DAY routines.
*
* 27/10/09 - BG_100025617
*            On a split month end marketing exchange profit
*            is carried over without been cleared.
*
* 03/11/09 - BG_100025691
*            FX Accruals in split month end is not taking place.
*
* 05/11/09 - BG_100025723
*            In a FX multi rate option contract during the split month end
*            if there is any option bucket movement, System fails to rebuild
*            the position for the next option bucket and update the forward rate
*            field in sink with the option bucket movement.
*
* 06/11/09 - Limit is not updated for the contracts maturing
*            on the first day of the month.
*
* 18/11/09 - BG_100025842
*            Problem with position accoutning during SOD.
*
* 25/11/09 - BG_100025898
*            1. System fails to do the Option bucket movement for the SOD.MAT
*               set to 'Yes' contracts with one matured delivery.
*            2. Uninitialised variable error - SPLIT.MONTH.
*            3. System fails to update the field OPTION.OS.AMOUNT
*               for the delivery gets matured during the Split Month end.
*            4. System fails to move the FX contracts set for SOD.MAT
*               set to 'Yes' to the history as per the days post maturity.
*
* 06/01/10 - BG_100026501
*            Trans.Journal/EB.SYSTE.SUYMMARY error in case of Multi Rate Option deal when there has been
*            a take down and during that day's cob the contract moves to new option bucket.
*          - Reverse the changes done in the BG_100024288
*
* 11/01/10 - Defect 11823 / Task 12564
*            Reference I_F.FX.REVAL.PARAMETERS is removed
*
* 15/03/10 - Defect-25691 / Task-31253
*            Duplicate spec entries raised for the Option contracts other than Multi-Rate.
*
* 07/04/10 - Defect-12457 / Task-37948
*            Period end updated wrongly in the narrative field in the spec entry of outstanding amount,
*            when there is no change in the option period end but the changes in outstanding amount
*            for SOD.MAT set to Yes contract. And the fields OS.LST.CRF.BUY.EOP, OS.LST.CRF.SEL.EOP
*            in RE.FOREX.OPTION are updated wrongly.
*
* 02/09/10 - Task 76271
*            Change the reads to Customer to use the Customer
*            Service api calls
*
* 01/12/10 - Defect 86999 / Task 114213
*            Batch job EB.DISPO.EOD crash.
*
* 13/12/10 - Defect 99056 / Task 117922 
*            For a multi rate option contract with SOD.MAT set to yes, when a delivery matures
*            its corresponding forward entries are not dropped.
*
* 23/12/10 - Defect-118050 / Task-121951
*            FX.MATURITY report not generated for internal account
*
* 01/04/11- Defect-179217/Task-183322
*           CUSTOMER.FOREX file is not deleted even after the FX contract with DEAL TYPE as SW
*           is moved to history.So,If any static changes done for the customer record
*           involving in trade and we run cob it is getting crashed.
*
* 29/04/11- Defect -125820 / Task- 200910
*           FX-Imbalances in TXN.JOURNAL for deals with market exchange profit
*
* 15/11/11 - Defect - 305393 / Task 308587
*             Accrual reversal entries are not raised for split month end contract with SOD.MAT set to yes
*
* 12/11/11 - Defect-299464 /Task - 307422
*            FX field STATUS changed from FWD to SPT one day earlier.
*
* 24/12/11 - Defect - 323366 / Task -329732
*            System triggers uninitialized variable warning message for the variable CALL.LIMIT.
*
*
*------------------------------------------------------------------------
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.FOREX
    $INSERT I_F.COMPANY
    $INSERT I_F.DATES
    $INSERT I_F.CURRENCY
    $INSERT I_F.CATEGORY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.USER
    $INSERT I_F.ACCOUNT.CLASS
    $INSERT I_F.CONSOLIDATE.COND
    $INSERT I_F.CATEG.ENTRY
    $INSERT I_F.FX.PARAMETERS
    $INSERT I_F.DEALER.DESK
    $INSERT I_F.RE.FOREX.OPTION
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.STANDARD.SELECTION
    $INSERT I_F.DEPT.ACCT.OFFICER
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_FX.EOD.PROCESSING.COMMON
    $INSERT I_BATCH.FILES
    $INSERT I_F.STATIC.CHANGE.TODAY
    $INSERT I_CustomerService_Parent
*
*************************************************************************
* Multi-threaded version of EOD.FX. Processes the following aspects of the contract life cylcle
* for a single contract:
    SAVE.APPLN = APPLICATION
    APPLICATION = 'FOREX'
    GOSUB INITIALISE
    GOSUB PROCESS.CONTRACT
    APPLICATION = SAVE.APPLN

    RETURN
*---------------------------------------------------------------------
INITIALISE:
*----------
    CALL.EB.POS = ''
    NO.OF.DELS = 0 ; FNAME = ''
    DIM YR.NEW.SAVE(500) ; MAT YR.NEW.SAVE = ""
    DIM R.NEW.SAVE(FX.AUDIT.DATE.TIME) ; MAT R.NEW.SAVE = ""
    V = FX.AUDIT.DATE.TIME
    YCURR.NO = ''

*--   Set all main file record variables to null (otherwise may cause
*--   limit calls etc. to fail).
    ID.NEW = '' ; ID.NEW.LAST = '' ; ID.OLD = ''
    MAT R.NEW = '' ; MAT R.NEW.LAST = '' ; MAT R.OLD = ''
    SPL.ERR = ''
    YRE.FOREX.OPTION.REC = ""
    CONSOL.FX.REC = "" ;  CON.ERR = ""
    DIM R.NEW.SAVE(C$SYSDIM)
    MAT R.NEW = ""
    MAT R.NEW.SAVE = ''
    ID.NEW = FX.ID
    ID.OLD = FX.ID
    ENTRY.ARR = ''
    ETEXT = ''
    ON.FILE = 1     ;* set if on live file
    YREVERSED.CONTRACT = ''   ;* Set if reversed
    YCHANGED.CONTRACT = ''    ;* Set if changed
    VM.INDEX = 0
    CALL.ID = 'DEL'
    CON.TYPE = "FXSPOTBUY":FM:"FXFWDBUY":FM:"FXSPOTSELL":FM:"FXFWDSELL":FM:"FXSPINTBUY":FM:"FXFWINTBUY":FM:"FXSPINTSEL":FM:"FXFWINTSEL"
    EQU TRUE TO 1 , FALSE TO 0 , NONE.OF.ABOVE TO 1 , NUL TO ''
    YREVERSAL = "" ; INT.RATES = '' ; REMOVE.ID = ''

    Y.POS.TRAN.ID = ''
    SORT.DATA = ''
    Y.CTR = ''
    RESSWAPCR = ''
    RESSWAPDR=''
    RESFWDCR=''
    RESFWDDR=''
    MATURED.CONTRACT = 0
    REWRITE.IND.1 = 0
    REC.EXIT = 0 ; ACTION = ''          ;* Update flag for RE.FOREX.OPTION
    MULTI.RATE.CONTRACT = 0   ;* Set if the contract is Multi-Rate Option Contract
    NEW.RECORD = 0 ;
    FX.UPD.POS.MULTI.RATE = 0 ;* Set only on a rollover of option periods in a multi-rate contract.

*--   Read EB.CONTRACT.BALANCES record here.
    ECB.ID = FX.ID:'.B'
    GOSUB READ.ECB
*
    CALL.LIMIT = 0
    SPLIT.MONTH = ''
    IF SOD.MAT = '1' THEN
        SPLIT.MONTH = (R.DATES(EB.DAT.LAST.WORKING.DAY)[5,2] NE R.DATES(EB.DAT.TODAY)[5,2] AND R.DATES(EB.DAT.TODAY)[2] NE '01')
    END
    IF SPLIT.MONTH THEN
        NEXT.DATE = TODAY
        FIRST.DAY.OF.MONTH = TODAY[1,6]:'01'
    END
    BUY.EQUIV = ''
    SELL.EQUIV = ''
*
    RETURN
*---------------------------------------------------------------------
PROCESS.CONTRACT:
*---------------
*--   Main process for an individual contract
    CONTRACT.NOT.IN.LIVE.OR.HIST = ''
    GOSUB READ.LIVE.RECORD
    GOSUB READ.HIST.TODAY
    IF ON.FILE THEN
        GOSUB LIVE.PROCESS
    END ELSE
        GOSUB HISTORY.PROCESS
    END

    GOSUB READ.EXCEP.RECORD
    IF EXCEP.FILE THEN
        IF R.NEW(FX.RECORD.STATUS)[2,3] EQ 'NAU' OR R.NEW(FX.RECORD.STATUS)[2,3] EQ 'HLD' THEN
            GOSUB REP.EXCEP.ITEM
        END
    END ELSE
        IF CONTRACT.NOT.IN.LIVE.OR.HIST THEN
            CALL EXCEPTION.LOG('S','FX','EOD.FX','',920,'',FNAME,FX.ID,'','READ ERROR - CANNOT ACCESS FX RECORD','')
        END
    END

    RETURN
*
*---------------------------------------------------------------------
READ.LIVE.RECORD:
*----------------

*--   Read live forex record
    MATREAD R.NEW FROM F.FOREX,FX.ID ELSE
        ON.FILE=0
        ETEXT = "MISSING RECORD ":FX.ID
    END

    RETURN
*---------------------------------------------------------------------
READ.HIST.TODAY:
*---------------
*--   Read history today
*--   Determine if reversed or changed

    READ R.HISTORY.TODAY FROM F.FX.HISTORY.TODAY, FX.ID THEN
        IF ON.FILE THEN
            YCHANGED.CONTRACT = 1       ;* Both on live and hist
        END ELSE
            YREVERSED.CONTRACT = 1
        END
        CALL F.DELETE(FN.HISTORY.TODAY,FX.ID)
    END

    RETURN
*
*-----------------------------------------------------------------------
READ.EXCEP.RECORD:
*----------------
*--   Read excep forex record

    EXCEP.FILE = 1
    MATREADU R.NEW FROM F.FOREX$NAU,FX.ID ELSE
        EXCEP.FILE=0
        ETEXT = "MISSING RECORD ":FX.ID
        RELEASE F.FOREX$NAU,FX.ID
    END

    RETURN
*
*-----------------------------------------------------------------------
LIVE.PROCESS:
*------------
*--   This section does the following checks for maturity of deal
*--   processes maturity of options
*--   processes accruals
*--   processes static changes
*--   processes accounting & delivery
*
    GOSUB CHECK.FOR.MATURITY.OF.DEALS
    IF  REC.EXIT = 1 THEN
* Do the accrual processing during the split month end.
        GOSUB SPLIT.MONTH.REVAL.ACCRUALS
        RETURN
    END

    IF R.NEW(FX.OPTION.RATEDATE) THEN
        GOSUB PROCESS.MATURITY.OF.OPTIONS
    END

    IF MATURED.CONTRACT AND NOT(R.NEW(FX.OPTION.TYPE) = "MULTI.RATE") THEN      ;* Matured contract
*--      Also call FX.LIMITS to backout the outstanding amount from limits
*--      For Multi-Rate contracts this is not required, because we process the oustanding amounts
*--      automatically ON the COB of the value date. So condition has to be added to skip this section.

        IF R.NEW(FX.OS.DEL.BUY.AMT) OR R.NEW(FX.OS.DEL.SELL.AMT) THEN
            SAVE.FUNCTION = V$FUNCTION
            V$FUNCTION = "M"
            YCURR.NO = DCOUNT(R.NEW(FX.OVERRIDE),VM)
            RET.CODE = ""
            RET.CODE<1> = "A"
            RET.CODE<2> = YCURR.NO
            CALL FX.LIMITS(RET.CODE)
            V$FUNCTION = SAVE.FUNCTION
        END
    END

    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)
    GOSUB FX.CONSOLIDATION

    REVAL = R.NEW(FX.REVALUATION.TYPE)
    IF REVAL MATCHES 'SL':VM:'IN':VM:'IH':VM:'SF' THEN
        GOSUB FX.REVAL.ACCRUALS
    END

    REC.NO=R.NEW(FX.CURR.NO)
    CALL EOD.FX.DELIVERY(FX.ID, NO.OF.DELS, REWRITE.IND, REWRITE.IND.1, SOD.MAT)
    CALL EOD.FX.DEL.REPORT(FX.ID,VALUE.DATE,RET.ITEM.ID)

    GOSUB UPDATE.REPORTING.ITEM


* Check whether the FX contract is a OPTION contract with SOD.MAT set to yes. If so, then for processing of deliveries,
* it can be called from either FX.EOD.PROCESSING or FX.SOD.PROCESSING routine.
* When the deliveries are earlier than the NEXT WORKING DAY then EOD.FX routine is called from FX.EOD.PROCESSING.
* If it is on a working day, then processing is through FX.SOD.PROCESSING.
* When a delivery is matured, its forward entry should be dropped.
* Make a call to EB.ACCOUNTING With REV.AUT - Which reverses all the forward entries.
* Frame the remaining forward entry array by making a call to FX.NOSTRO.ENTRY
* Call EB.ACCOUNTING with the new forward entries list.
*
    IF R.NEW(FX.OPTION.DATE) AND R.NEW(FX.SOD.MAT) EQ "YES" THEN
        NO.OF.VM = COUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM) + (R.NEW(FX.OUR.ACCOUNT.PAY) # "")
        ID.NEW.SAVE = ID.NEW
        FOR DEL.NO = 1 TO NO.OF.VM
            IF (R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> GT TODAY AND R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> LE R.DATES(EB.DAT.PERIOD.END) AND SOD.MAT EQ 0 ) OR ( NOT(SPLIT.MONTH) AND R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> EQ TODAY AND SOD.MAT EQ 1) OR (SPLIT.MONTH AND R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> GE FIRST.DAY.OF.MONTH AND R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> LE TODAY ) THEN
                ID.NEW = FX.ID
                CALL EB.ACCOUNTING('FX','REV.AUT','',1)
                NEW.ENTRIES.ARRAY = ''
                RETURN.CODE = 2
                CALL FX.NOSTRO.ENTRY(NEW.ENTRIES.ARRAY,RETURN.CODE)
                IF NEW.ENTRIES.ARRAY THEN
                    CALL EB.ACCOUNTING('FX','ADD.AUT',NEW.ENTRIES.ARRAY,1)
                END
            END
        NEXT DEL.NO
        ID.NEW = ID.NEW.SAVE
    END ELSE
* if it is a option contract with SOD.MAT as " No", on the maturity of the delivery live entries gets raised
* in EOD processing for FX and its corresponding forward entries are dropped in FILE.TIDYUP job .
* For Non option contracts value date is checked to drop the forward entries.

        IF R.DATES(EB.DAT.PERIOD.END) GE VALUE.DATE AND VALUE.DATE GE TODAY THEN
*--      Get rid of any forward dated entries for split delivery
            ID.NEW.SAVE = ID.NEW
            ID.NEW = FX.ID
            CALL EB.ACCOUNTING('FX','REV.AUT','',1)
            ID.NEW = ID.NEW.SAVE
        END
    END

    ACCOUNTING.LIST = ""
*--   If unconf broker or cparty then setup list item
    IF R.NEW(FX.DEAL.SUB.TYPE) = "" THEN
        IF R.NEW(FX.CONF.BY.CPARTY) = "" THEN
            GOSUB REP.UNCONF.CPARTY
        END
    END

    IF R.NEW(FX.BROKER) # "" THEN
        IF R.NEW(FX.CONFIRMD.BY.BROKER) = "" THEN
            GOSUB REP.UNCONF.BROKER
        END
    END

    IF R.NEW(FX.DEAL.SUB.TYPE)#'IN' THEN
        GOSUB PROCESS.NON.IN.DST
    END

    IF R.NEW(FX.VALUE.DATE.BUY) < R.NEW(FX.VALUE.DATE.SELL) THEN
        VALUE.DATE=R.NEW(FX.VALUE.DATE.BUY)
        FAR.VALUE.DATE = R.NEW(FX.VALUE.DATE.SELL)
    END ELSE
        VALUE.DATE=R.NEW(FX.VALUE.DATE.SELL)
        FAR.VALUE.DATE = R.NEW(FX.VALUE.DATE.BUY)
    END

    IF VALUE.DATE LE POST.MATURITY.DATE AND NOT(NEW.RECORD) AND NOT(SPLIT.MONTH AND R.NEW(FX.SOD.MAT) EQ 'NO') THEN
        GOSUB PROCESS.IN.POST.MAT
    END ELSE
        IF REWRITE.IND OR REWRITE.IND.1 THEN
            GOSUB WRITE.FX
        END
    END

    RETURN
*---------------------------------------------------------------------------
CHECK.FOR.MATURITY.OF.DEALS:
*---------------------------
*--   check start of day maturity
    IF SOD.MAT EQ '1' THEN
        IF SPLIT.MONTH ELSE
            IF R.NEW(FX.SOD.MAT) NE 'YES' THEN
                REC.EXIT = 1
                RETURN
            END
        END

        IF R.NEW(FX.OPTION.DATE) THEN
            GOSUB CHECK.FOR.OPTION.CONTRACT
            IF REC.EXIT = 1 THEN
                RETURN
            END
        END ELSE
            IF R.NEW(FX.VALUE.DATE.BUY) GT TODAY AND R.NEW(FX.VALUE.DATE.SELL) GT TODAY THEN
                REC.EXIT = 1
                RETURN
            END
            IF SPLIT.MONTH AND R.NEW(FX.VALUE.DATE.BUY) EQ TODAY AND R.NEW(FX.VALUE.DATE.SELL) EQ TODAY AND R.NEW(FX.SOD.MAT) EQ 'NO' THEN
                REC.EXIT = 1
                RETURN
            END
        END
    END

    IF SOD.MAT EQ '0' THEN
        IF R.NEW(FX.SOD.MAT) EQ 'YES' THEN
            GOSUB EOD.PROCESS.FX.SOD
            IF REC.EXIT = 1 THEN
                RETURN
            END
        END
    END

* for Multi rate option contracts which are created in lower releases before R08 and the contracts
* are not put for the real business of multi rate option and if the contracts are not moved to history
* after maturity then on the day upgrade COB the contracts are processed again

    POS.VALUE.DATE = ''
    Y.STATUS = R.NEW(FX.STATUS)<1,1>
    IF R.NEW(FX.VALUE.DATE.BUY) < R.NEW(FX.VALUE.DATE.SELL) THEN
        POS.VALUE.DATE = R.NEW(FX.VALUE.DATE.BUY)
    END ELSE
        POS.VALUE.DATE = R.NEW(FX.VALUE.DATE.SELL)
    END

    Y.NO.OF.OPTIONS = DCOUNT(R.NEW(FX.DEL.DATE.BUY),VM)

* During SOD Value date is checked less than TODAY
* During EOD value date should be checked less than today or value date is equal to TODAY if SOD.MAT set to YES
    IF (R.NEW(FX.OPTION.TYPE) = "MULTI.RATE") AND R.NEW(FX.OPTION.DATE) <> "" AND NOT(Y.NO.OF.OPTIONS) AND Y.STATUS EQ '' THEN
        IF SOD.MAT EQ '1' THEN
            IF POS.VALUE.DATE LT TODAY THEN
                REC.EXIT = 1
                RETURN
            END
        END ELSE
            IF POS.VALUE.DATE LT TODAY OR (POS.VALUE.DATE EQ TODAY AND R.NEW(FX.SOD.MAT) EQ 'YES') THEN
                REC.EXIT = 1
                RETURN
            END
        END
    END

*--   Save R.New here, instead of after Consolidation
    MAT R.NEW.SAVE = MAT R.NEW
    IF R.NEW(FX.CO.CODE) AND R.NEW(FX.CO.CODE) NE ID.COMPANY THEN
        CALL LOAD.COMPANY(R.NEW(FX.CO.CODE))
    END

    ROLLED.TO.DATE.BUY = 0
    ROLLED.TO.DATE.SELL = 0
    REWRITE.IND = 0
*--   Another flag is needed to indicate that rewrite is needed
    REWRITE.IND.1 = 0
    MAT R.OLD = MAT R.NEW
*--   If the revaluation parameters have changed sort out the movement
*--   of P&L and postings

    IF CHANGED.PARAMS.LIST AND R.NEW(FX.DEAL.TYPE) NE "SP" THEN
*--      Not for SPOT Contracts.
        CALL EOD.CHANGE.REVAL.PARAMS(FX.ID)
*--      Update the RESnnn variables so that so that the accrual entries are posted
*--      to these NEW.RESnnn category, when the Accrual categories are changed.
        RESFWDCR = FX.PARAMETERS.REC<FX.P.NEW.RESFWDCR.CAT>
        RESFWDDR = FX.PARAMETERS.REC<FX.P.NEW.RESFWDDR.CAT>
        RESSWAPCR = FX.PARAMETERS.REC<FX.P.NEW.RESSWAPCR.CAT>
        RESSWAPDR = FX.PARAMETERS.REC<FX.P.NEW.RESSWAPDR.CAT>
    END

*--   Determine whether the contract has matured or not
*--   This flag will be used later in the program.
    CONTRACT.VALUE.DATE = R.NEW(FX.VALUE.DATE.BUY)
    IF R.NEW(FX.VALUE.DATE.SELL) < CONTRACT.VALUE.DATE THEN
        CONTRACT.VALUE.DATE = R.NEW(FX.VALUE.DATE.SELL)
    END

    BEGIN CASE
    CASE SPLIT.MONTH
        BEGIN CASE
        CASE R.NEW(FX.SOD.MAT) EQ 'YES' AND CONTRACT.VALUE.DATE GE FIRST.DAY.OF.MONTH AND CONTRACT.VALUE.DATE LE NEXT.DATE
            MATURED.CONTRACT = 1
        CASE CONTRACT.VALUE.DATE GE FIRST.DAY.OF.MONTH AND CONTRACT.VALUE.DATE LT NEXT.DATE
            MATURED.CONTRACT = 1
        END CASE
    CASE CONTRACT.VALUE.DATE GE TODAY AND CONTRACT.VALUE.DATE LT NEXT.DATE
        MATURED.CONTRACT = 1
    CASE OTHERWISE
        MATURED.CONTRACT = 0
    END CASE

    IF R.NEW(FX.DEAL.DATE) EQ CONTRACT.VALUE.DATE THEN
        MATURED.CONTRACT = 0
    END

    IF (FX.ID[3,5] EQ R.DATES(EB.DAT.JULIAN.DATE)[3,5]) AND (R.NEW(FX.DEAL.DATE) LT TODAY) AND (CONTRACT.VALUE.DATE EQ TODAY) THEN
        MATURED.CONTRACT = 0
    END
* Reversing of internal entry for market exchange is need only if it booked between internal and categ entries.

* Buy amount will always be represented by debit sign, so to compare the buy and sell equivalents, get rid of -ve sign
    BUY.EQUIV = R.NEW(FX.BUY.LCY.EQUIV) * (-1)
    SELL.EQUIV = R.NEW(FX.SEL.LCY.EQUIV) * (1)

    MKT.ADJUST.WITH.LCY = 1
    IF (FX.PARAMETERS.REC<FX.P.MKT.EXCH.ACCT.METHOD> = 'PANDL') AND ((R.NEW(FX.REVALUATION.TYPE) = 'RB') OR (R.NEW(FX.REVALUATION.TYPE) = '')) THEN
        IF BUY.EQUIV = SELL.EQUIV THEN
            MKT.ADJUST.WITH.LCY = 0
        END
    END

    LOCATE FX.ID IN R.OLD.MKT.DEALS<1> SETTING OLD.MKT.DEAL.POS ELSE
        IF R.NEW(FX.MKTG.EXCH.PROFIT) AND MATURED.CONTRACT  AND MKT.ADJUST.WITH.LCY THEN
            CALL FX.MKT.REVERSE.ENTRY(ENTRY.ARR,"")
        END
    END

    RETURN
*---------------------------------------------------------------------------
PROCESS.MATURITY.OF.OPTIONS:
*---------------------------

    NO.OF.OPT.RATES = DCOUNT(R.NEW(FX.OPTION.RATEDATE),VM)
    CHANGE.RATEDATE = R.NEW(FX.OPTION.RATEDATE)<1,1>        ;* Take the first rate
    FX.UPD.POS.MULTI.RATE = 0 ;* During rollover of option periods i.e. day before the option date, set this to 1
    OLD.PERIOD.RATE = R.NEW(FX.FORWARD.RATE)

    FOR RATE.POSN = 1 TO NO.OF.OPT.RATES
        BEGIN CASE
* During the EOD Process before the Split Month End.
        CASE NOT(SOD.MAT) AND R.DATES(EB.DAT.TODAY)[5,2] NE R.DATES(EB.DAT.NEXT.WORKING.DAY)[5,2] AND R.DATES(EB.DAT.NEXT.WORKING.DAY)[2] NE '01'
            OPTION.BUCKET.CHANGE = (R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> GT TODAY AND R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> LT NEXT.DATE)
* During the SOD Process in the Split Month End.
        CASE SPLIT.MONTH
            IF R.NEW(FX.SOD.MAT) EQ 'NO' THEN
                OPTION.BUCKET.CHANGE = (R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> GE FIRST.DAY.OF.MONTH AND R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> LE NEXT.DATE)
            END ELSE
                OPTION.BUCKET.CHANGE = (R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> GE FIRST.DAY.OF.MONTH AND R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> LE R.DATES(EB.DAT.NEXT.WORKING.DAY))
            END
* Other than the Split Month Process.
        CASE OTHERWISE
            OPTION.BUCKET.CHANGE = (R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> GT TODAY AND R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> LE NEXT.DATE)
        END CASE
        IF OPTION.BUCKET.CHANGE THEN
            IF R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> AND RATE.POSN > 1 AND R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN> NE CHANGE.RATEDATE THEN
                GOSUB GET.FORWARD.RATE
            END
        END
    NEXT RATE.POSN
    IF NOT(ROLLED.TO.DATE.BUY) ELSE
        FX.UPD.POS.MULTI.RATE = 1
        OS.NEW.DATE = R.NEW(FX.OS.LST.LIM.BUY.EOP)
        OS.NEW.DATE<2> = R.NEW(FX.OS.LST.LIM.SEL.EOP)
    END

* <Gets the ROLLED.TO.DATE.BUY/SELL for the next period when we are about to cross the period>

    RETURN
*---------------------------------------------------------------------------
GET.FORWARD.RATE:
* Update the forward rate with the new option rate

    CHANGE.RATEDATE = R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN>
    GOSUB GET.ACTIVE.RATE

    R.NEW(FX.FORWARD.RATE) = R.NEW(FX.OPTION.RATE)<1,DEL.RATE.POS>

** Also update the other unused amount in the deal with the new rate
    IF R.NEW(FX.OS.DEL.BUY.AMT) OR R.NEW(FX.OS.DEL.SELL.AMT) THEN
        GOSUB UPDATE.OS.DEL.AMTS
    END

    RETURN
*---------------------------------------------------------------------------
UPDATE.OS.DEL.AMTS:

    RET.CODE = ""
    IF R.NEW(FX.OPTION.CURRENCY) = R.NEW(FX.CURRENCY.BOUGHT) THEN
        R.NEW(FX.OS.DEL.SELL.AMT) = ""
        CALL EXCHRATE(R.NEW(FX.CURRENCY.MARKET),R.NEW(FX.CURRENCY.BOUGHT),
        R.NEW(FX.OS.DEL.BUY.AMT),R.NEW(FX.CURRENCY.SOLD),
        R.NEW(FX.OS.DEL.SELL.AMT),R.NEW(FX.BASE.CCY),
        R.NEW(FX.OPTION.RATE)<1,RATE.POSN>,"","",RET.CODE)
    END ELSE
        R.NEW(FX.OS.DEL.BUY.AMT) = ""
        CALL EXCHRATE(R.NEW(FX.CURRENCY.MARKET),
        R.NEW(FX.CURRENCY.BOUGHT),R.NEW(FX.OS.DEL.BUY.AMT),
        R.NEW(FX.CURRENCY.SOLD),R.NEW(FX.OS.DEL.SELL.AMT),
        R.NEW(FX.BASE.CCY),R.NEW(FX.OPTION.RATE)<1,RATE.POSN>,"","",RET.CODE)
    END
* Populate the local equivalent amount field
    BEGIN CASE
    CASE R.NEW(FX.CURRENCY.BOUGHT) = LCCY
        R.NEW(FX.OS.LCY.EQUIV.AMT) = R.NEW(FX.OS.DEL.BUY.AMT)
    CASE R.NEW(FX.CURRENCY.SOLD) = LCCY
        R.NEW(FX.OS.LCY.EQUIV.AMT) = R.NEW(FX.OS.DEL.SELL.AMT)
    CASE OTHERWISE
        IF R.NEW(FX.CURRENCY.BOUGHT) = R.NEW(FX.BASE.CCY) THEN
            LOCAL.AMT = ""
            CALL MIDDLE.RATE.CONV.CHECK(R.NEW(FX.OS.DEL.BUY.AMT), R.NEW(FX.CURRENCY.BOUGHT), "", R.NEW(FX.CURRENCY.MARKET), LOCAL.AMT, "", "")
            R.NEW(FX.OS.LCY.EQUIV.AMT) = LOCAL.AMT
        END ELSE
            LOCAL.AMT = ""
            CALL MIDDLE.RATE.CONV.CHECK(R.NEW(FX.OS.DEL.SELL.AMT), R.NEW(FX.CURRENCY.SOLD), "", R.NEW(FX.CURRENCY.MARKET), LOCAL.AMT, "", "")
            R.NEW(FX.OS.LCY.EQUIV.AMT) = LOCAL.AMT
        END
    END CASE
*
    REWRITE.IND.1 = 1
* Also call FX.LIMITS
    SAVE.FUNCTION = V$FUNCTION
    V$FUNCTION = "L"
    YCURR.NO = DCOUNT(R.NEW(FX.OVERRIDE),VM)
    RET.CODE = ""
    RET.CODE<1> = "A"
    RET.CODE<2> = YCURR.NO
    RET.CODE<3> = RATE.POSN
    CALL FX.LIMITS(RET.CODE)
    V$FUNCTION = SAVE.FUNCTION
* Reset R.OLD with the latest record now
    MAT R.OLD = MAT R.NEW
    IF RATE.POSN+1 > DCOUNT(R.NEW(FX.OPTION.RATEDATE),VM) THEN
        ROLLED.TO.DATE.BUY = R.NEW(FX.VALUE.DATE.BUY)
        ROLLED.TO.DATE.SELL = R.NEW(FX.VALUE.DATE.SELL)
    END ELSE


        FOR I = RATE.POSN TO DCOUNT(R.NEW(FX.OPTION.RATEDATE),VM)
* <More Clarity Required for the IF>
            IF (R.NEW(FX.OPTION.RATEDATE)<1, I> NE R.NEW(FX.OPTION.RATEDATE)<1, I+1>) THEN
                RATEDATE.POSN = I +1
                EXIT
            END
        NEXT I
        IF RATEDATE.POSN THEN
            ROLLED.TO.DATE.BUY = R.NEW(FX.OPTION.RATEDATE)<1,RATEDATE.POSN>
            ROLLED.TO.DATE.SELL = R.NEW(FX.OPTION.RATEDATE)<1,RATEDATE.POSN>
        END ELSE
            ROLLED.TO.DATE.BUY = R.NEW(FX.VALUE.DATE.BUY)
            ROLLED.TO.DATE.SELL = R.NEW(FX.VALUE.DATE.SELL)
        END
    END

    RETURN

*---------------------------------------------------------------------------
HISTORY.PROCESS:
*---------------

*--   Process consolidation of FX record only
    IF NOT(YREVERSED.CONTRACT) THEN
*--      Should be on live or history
        CONTRACT.NOT.IN.LIVE.OR.HIST = 1
    END
    GOSUB FX.CONSOLIDATION

    RETURN
*---------------------------------------------------------------------------
REP.EXCEP.ITEM:
*--------------
*--   Para REP.EXCEP.ITEM, to build data to pass to FX.REPORTING.LIST
    IF R.NEW(FX.VALUE.DATE.BUY) < R.NEW(FX.VALUE.DATE.SELL) THEN
        VALUE.DATE=R.NEW(FX.VALUE.DATE.BUY)
    END ELSE
        VALUE.DATE=R.NEW(FX.VALUE.DATE.SELL)
    END
    VM.INDEX = 1
    ITEM.ID = 'EXCEPTION'
    SORT.DATA = VALUE.DATE:R.NEW(FX.CURRENCY.SOLD):FX.ID
    GOSUB UPDATE.REPORTING.LIST

    RETURN
*---------------------------------------------------------------------------
UPDATE.REPORTING.ITEM:
*---------------------

    TCNT = DCOUNT(RET.ITEM.ID,FM)
    FOR PCNT = 1 TO TCNT
        ITEM.ID = FIELD(RET.ITEM.ID<PCNT>,"*",1)
        VM.INDEX = FIELD(RET.ITEM.ID<PCNT>,"*",2)
        SORT.DATA = FIELD(RET.ITEM.ID<PCNT>,"*",3)
        GOSUB UPDATE.REPORTING.LIST

    NEXT PCNT

    RETURN
*---------------------------------------------------------------------------
*      Determine the MATURITY date of the delivery instruction and
*      assemble the key . Insert this key into the item list
*---------------------------------------------------------------------------
UPDATE.REPORTING.LIST:
*---------------------

*--   Write reporting details to the reporting file here
*--   The reporting file is keyed on ID - indicator eg. Accrual / delivery etc
*--   Id Format is Dealdate-CcySold-Cparty-ForexId*DelIndex*TypeOfReport
    INSERT.ID = R.NEW(FX.DEAL.DATE):"-"
    INSERT.ID := R.NEW(FX.CURRENCY.SOLD):"-":R.NEW(FX.COUNTERPARTY):"-"
    INSERT.ID :=FX.ID:"*":VM.INDEX:"*":ITEM.ID
    READU ITEM.REC FROM F.FX.REPORTING.LIST, INSERT.ID ELSE
        ITEM.REC = ''
    END
    ITEM.REC<1> = ITEM.ID
    ITEM.REC<2> = SORT.DATA   ;* Any specific sort required
    WRITE ITEM.REC TO F.FX.REPORTING.LIST, INSERT.ID

    RETURN
*
*------------------------------------------------------------------------
*      This routine reprocesses the record , this time looking for a
*      set of delivery instruction that have now matured . It will
*      make a call to LIMITS to delete the appropriate entry and to
*      issue the PAY/RECEIVE instructions for that delivery
*------------------------------------------------------------------------
*
SETUP.FROM.R.NEW:
*---------------
    IF R.NEW(FX.DEAL.SUB.TYPE) # "" THEN
        RETURN
    END
*
    T.REF = FX.ID
    CUST.NO = R.NEW(FX.COUNTERPARTY)
    LIAB.NO = 0
    customerKey  =  CUST.NO
    customerParent  = ''
    CALL CustomerService.getParent(customerKey, customerParent)
    LIAB.NO = customerParent<Parent.customerLiability>
    IF ETEXT NE "" THEN
        CALL EXCEPTION.LOG('S','FX','EOD.FX','',920,FX.ID,'F.CUSTOMER',CUST.NO,'',"FAILED RECORD READ",'')
    END ELSE
        GOSUB FX.UPDATE.LIMITS
    END

    RETURN

*------------------------------------------------------------------------
*      Set up base parameters and then check each DELIVERY DATE to see
*      whether that particular part of the deal has matured . If it has
*      call 120* which makes the call to LIMITS that will clear the
*      entry from the LIMITS file
*------------------------------------------------------------------------
FX.UPDATE.LIMITS:
*----------------

    REF.NO = FIELD(R.NEW(FX.LIMIT.REFERENCE.NO),".",1)
    SER.NO = FIELD(R.NEW(FX.LIMIT.REFERENCE.NO),".",2)
    CCY.BUY = R.NEW(FX.CURRENCY.BOUGHT)
    CCY.SELL = R.NEW(FX.CURRENCY.SOLD)
    ACC.BAL = 0
    ACC.NO = ""
    ACC.CCY = ""
    FIND.RECORD.MARKER = "Y"
    BUY.DATE = R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO>
    SELL.DATE = R.NEW(FX.DEL.DATE.SELL)<1,DEL.NO>
*--   Changed(.1.) so that Deals with VALUE.DATE.SELL different from
*--   VALUE.DATE.BUY will get cleared
    IF BUY.DATE EQ SELL.DATE THEN
        MATURITY.DATE = BUY.DATE
    END ELSE
        IF BUY.DATE LT SELL.DATE THEN
            MATURITY.DATE = BUY.DATE
        END ELSE
            MATURITY.DATE = SELL.DATE
        END
    END

    BEGIN CASE
    CASE SPLIT.MONTH
        BEGIN CASE
        CASE R.NEW(FX.SOD.MAT) EQ 'YES' AND MATURITY.DATE GE FIRST.DAY.OF.MONTH AND MATURITY.DATE LE NEXT.DATE
            CALL.LIMIT = 1
        CASE MATURITY.DATE GE FIRST.DAY.OF.MONTH AND MATURITY.DATE LT NEXT.DATE
            CALL.LIMIT = 1
        END CASE
    CASE MATURITY.DATE GE TODAY AND MATURITY.DATE LT NEXT.DATE
        CALL.LIMIT = 1
    CASE OTHERWISE
        CALL.LIMIT = 0
    END CASE

    IF CALL.LIMIT THEN
        GOSUB CALL.LIMITS
    END

    RETURN
*------------------------------------------------------------------------
*      Call LIMIT.CHECK with CALL.IDENTIFIER set to DEL
*------------------------------------------------------------------------
CALL.LIMITS:
*-----------

    AMT.BUY = ""
    AMT.BUY<1> = 0
    AMT.BUY<1> = AMT.BUY<1>-R.NEW(FX.DEL.AMOUNT.BUY)<1,DEL.NO>
    AMT.BUY<2> = 0
    AMT.BUY<2> = AMT.BUY<2>-R.NEW(FX.DEL.AMOUNT.SELL)<1,DEL.NO>
    D.DESK = R.NEW(FX.DEALER.DESK)
    AC.COMP = ""
    RETURN.CODE = 0

*   Lines deleted as multi rate FX contract should always process limit with delivery date instead of value date of the FX deal

    CALL LIMIT.CHECK(LIAB.NO,CUST.NO,REF.NO,SER.NO,
    T.REF,MATURITY.DATE,CCY.BUY,AMT.BUY,CCY.SELL,
    D.DESK,AC.COMP,
    ACC.NO,ACC.BAL,ACC.CCY,YCURR.NO,
    FIND.RECORD.MARKER,'U',CALL.ID,RETURN.CODE)
    IF RETURN.CODE NE 0 THEN
        CALL EXCEPTION.LOG('S','FX','EOD.FX','LIMITS.CHECK',960,'',FNAME,FX.ID,REC.NO,"FAILED CALL (MISC)",'')
    END

    RETURN

*----------------------------------------------------------------------
*            Routine to calculate accruals
*----------------------------------------------------------------------
FX.REVAL.ACCRUALS:
*-----------------

*--   The accrual process is now in FX.EOD.ACCRUAL.PROCESS
    V$DATE = NEXT.DATE        ;* Accrual to date
    ER = '' ; ENTRIES = ''
    CALL FX.EOD.ACCRUAL.PROCESS(V$DATE, RESSWAPCR, RESSWAPDR, RESFWDCR, RESFWDDR, ENTRIES, '', '', REWRITE.IND, ER)
    IF NOT(ER) AND ENTRIES THEN
        STD.ENTRY = ENTRIES
        GOSUB CALL.EB.ACCOUNTING        ;*  Call accounting
*--      Routine which generates the Position Accounting entries whenever the FX
*--      accrual entries have been generated.
        CONTRACT.ID = ID.NEW
        CALL.EB.POS = "YES"   ;*  Set the flag to call EB.POS.ACCOUNTING
    END

    RETURN

*-----ACCRUAL MATURITY----------------------------------------------------
ACCRUAL.MATURITY:
*----------------

    ACCRUAL.FOREIGN.BOUGHT=0 ; ACCRUAL.FOREIGN.SOLD=0 ; ACCRUAL.LOCAL.BOUGHT=0 ; ACCRUAL.LOCAL.SOLD=0 ; ER=''
    CALL FX.ACCRUAL.MATURITY(DEL.INDEX,ACCRUAL.FOREIGN.BOUGHT,ACCRUAL.FOREIGN.SOLD,ACCRUAL.LOCAL.BOUGHT,ACCRUAL.LOCAL.SOLD,ER)
    IF ER='' THEN
        ENTRIES='' ; CALL FX.ACCRUAL.ENTRIES('M',ACCRUAL.FOREIGN.BOUGHT,ACCRUAL.FOREIGN.SOLD,ACCRUAL.LOCAL.BOUGHT,ACCRUAL.LOCAL.SOLD,'','',RESSWAPCR,RESSWAPDR,RESFWDCR,RESFWDDR,ENTRIES,ER)
        IF ER='' THEN
            NEW.ENTRIES.ARRAY<-1>=ENTRIES
        END ELSE
            CALL EXCEPTION.LOG('S','FX','EOD.FX','FX.ACCRUAL.ENTRIES','481','','',ID.NEW,'',ER,'')
        END
    END ELSE
        CALL EXCEPTION.LOG('S','FX','EOD.FX','FX.ACCRUAL.MATURITY','481','','',ID.NEW,'',ER,'')
    END
    RETURN
*---------------------------------------------------------------------------
CALL.EB.ACCOUNTING:
*------------------

    PGM = "EOD.FX"
    TYPE = "SAO"
    YCURR.NO = 0
    CALL EB.ACCOUNTING(PGM,TYPE,STD.ENTRY,"")
    STD.ENTRY = ''

    RETURN
*---------------------------------------------------------------------------
REP.UNCONF.CPARTY:
*-----------------
*--   Unconf cparty deals

    ITEM.ID = 'UNCONF.CPARTY' ; SORT.DATA = ''
    GOSUB UPDATE.REPORTING.LIST

    RETURN
*---------------------------------------------------------------------------
REP.UNCONF.BROKER:
*-----------------
*--   Assemble broker list

    BROKER.DEAL = 0 ; ER = ""
    CALL CACHE.READ('F.FX.DEAL.METHOD',R.NEW(FX.BROKER),BREC,ER)
    IF ER THEN
        BROKER.DEAL = 1
    END
    IF BROKER.DEAL THEN
        ITEM.ID = 'UNCONF.BROKER' ; SORT.DATA = ''
        GOSUB UPDATE.REPORTING.LIST
    END
    RETURN

*-----SPLIT DELIVERY EQUIVALENTS-----------------------------------------
*
*     Delivery equivalents are calculated in exactly the same way as the
*     (nostro) accounting entries will be booked. The appropriate portion
*     of the net accrual amount (ie. that portion to be out-booked as a
*     result of the partial maturity) is therefore derived by exactly the
*     same difference as will be posted with respect to the currency
*     deliveries.
*
SPLIT.DELIVERY.EQUIVALENTS:
*--------------------------
*--   If this is a multi-rate deal then take the local equivalent
*--   amount from the deal itself
    IF R.NEW(FX.OPTION.TYPE) = '' THEN
        GOSUB CALC.L.AMT.FOR.NON.OPT
    END ELSE
        LOCAL.AMOUNT = R.NEW(FX.DEL.LCY.AMT)<1,DEL.INDEX>
    END

    RETURN
*-----CONSOLIDATION-----------------------------------------------------
*
*     Skip record altogether if no customer involved. If it's a new
*     record, consolidation id's are set up and rewrite flagged. If
*     CUSTOMER.FOREX cross-reference file needs updating set
*     UPDATE.LINK ('0' = no update, '1' = add link, '2' = delete).
*
FX.CONSOLIDATION:
*----------------
* changes(ram) : eb87-858
* diff types of processing are:-
*    1) processing of reversed contracts, trigerred by history today file
*       if the reversed deal has FX OPTION then use the details from
*       RE.FOREX.OPTION file (as of yesterday)
*       entries raised are same as for maturity with txn code 'REV'
*    2) for a live OPTION DEAL the changes in delivery instructions
*       are catered for. Raise reversal entries using RE.FOREX.OPTION
*       file(previous instructions) and new entries from main file with
*       txn code set to 'DLV'.Then process contract for maturity entries
*    3) contract with no OPTION
*    4) for changes in consolidation key flds, entries are reversed from
*       old account(key) and booked into new account(key) with txn code
*       set to 'APP'
*    5) Any unused outstanding amount on the deal will raise
*       extra CRF movements for new asset types 'FXOPTBUY'
*       or 'FXOPTSELL' as the case may be.
*
*------------------------------------------------------------------------

    IF YREVERSED.CONTRACT THEN
        GOSUB PROCESS.REVERSED.CONTRACT
        RETURN
    END

    YKEY.CON.1 = "FX.":R.NEW(FX.CURRENCY.MARKET):".":R.NEW(FX.POSITION.TYPE.BUY)
    YKEY.CON.1 := ".": R.NEW(FX.CURRENCY.BOUGHT)
    YKEY.CON.2 = "FX.":R.NEW(FX.CURRENCY.MARKET):".":R.NEW(FX.POSITION.TYPE.SELL)
    YKEY.CON.2 := ".": R.NEW(FX.CURRENCY.SOLD)

    IF R.NEW(FX.DEAL.SUB.TYPE)#'' THEN
        YRE.FOREX.OPTION.REC = ""
        RETURN
    END

    IF NOT(R.ECB<ECB.CONSOL.KEY>) THEN
        NEW.RECORD = 1
    END ELSE
        NEW.RECORD = 0
    END

    IF R.NEW(FX.OPTION.DATE) <> "" THEN
        YOPTION.DEAL = 1
    END ELSE
        YOPTION.DEAL = 0
    END
*
    IF R.NEW(FX.OPTION.TYPE) = "MULTI.RATE" AND YOPTION.DEAL THEN
        MULTI.RATE.CONTRACT = 1
    END

    IF YOPTION.DEAL THEN

        GOSUB COMPARE.DEL.INFO
*
        IF YDEL.INSTRUCTIONS.CHANGED THEN

            GOSUB PROCESS.OPT.DEL.INS.CHANGE
            RETURN
        END
    END

    GOSUB GET.LAST.SPOT.DATE
    REWRITE.IND = NEW.RECORD
    UPDATE.LINK = NEW.RECORD

* Check for split value date contract, since if one side is back-valued
* for a new contract today, then it will already have been written
* to fx history depending on the number of days specified in FX.PARAMETERS
* If the new contract has gone to history then we should force the
* delete of the CUSTOMER.FOREX link record, otherwise we end up with
* a fatal error in the end of the static changes program
*****************************************************************
    IF R.NEW(FX.VALUE.DATE.BUY) < R.NEW(FX.VALUE.DATE.SELL) THEN
        EARLIEST.VDATE =R.NEW(FX.VALUE.DATE.BUY)
    END ELSE
        EARLIEST.VDATE =R.NEW(FX.VALUE.DATE.SELL)
    END

    IF (R.NEW(FX.VALUE.DATE.BUY) < NEXT.DATE AND R.NEW(FX.VALUE.DATE.SELL) < NEXT.DATE) OR (EARLIEST.VDATE LE POST.MATURITY.DATE) THEN
        UPDATE.LINK=2
    END

    YDELREV = 0
    YDELNEW = 0
    YDELMAT = 0
    GOSUB ACCUM.BALANCES
*
    IF UPDATE.LINK THEN
        GOSUB UPDATE.LINK.FILE
    END

    IF YOPTION.DEAL THEN
        BEGIN CASE
        CASE MATURED.CONTRACT
            ACTION = 'D'
            GOSUB UPDATE.FOREX.OPTION   ;* Deleting the file RE.FOREX.OPTION after crossing the value date
        CASE CONTRACT.VALUE.DATE LT TODAY
        CASE OTHERWISE
            ACTION = 'U'
            GOSUB UPDATE.FOREX.OPTION   ;* Update RE.FOREX.OPTION for a new deal and if its OPTION
        END CASE
    END
*
    IF YCHANGED.CONTRACT THEN
        GOSUB PROCESS.STATIC.CHANGES
    END

* Re-initialise YRE.FOREX.OPTION.REC
*
    YRE.FOREX.OPTION.REC = ""
    RETURN
*------------------------------------------------------------------------
ACCUM.BALANCES:
*--------------
*     For each side of the deal in turn, decide on appropriate action
*     to take on consolidation. The deal may be (a) new, (b) moving
*     from forward to spot, (c) maturing before the next working day or
*     (d) any combination of these. Otherwise, no action on
*     consolidation is required.
*
    FOR SELL=0 TO 1
        SPOT=0 ; MOVE=0 ; MATURE=0
        NEW=NEW.RECORD
        IF SELL THEN
            DEL.AMOUNTS=R.NEW(FX.DEL.AMOUNT.SELL)
            DEL.DATES=R.NEW(FX.DEL.DATE.SELL)
            INT.RATE=R.NEW(FX.INT.RATE.SELL)
            CALL FX.MKTG.ADJ.LCY(MAT R.NEW,FX.ID,"S",LOCAL.EQUIV)
            CONTRACT.AMOUNT=R.NEW(FX.AMOUNT.SOLD)
        END ELSE
            DEL.AMOUNTS=R.NEW(FX.DEL.AMOUNT.BUY)
            DEL.DATES=R.NEW(FX.DEL.DATE.BUY)
            INT.RATE=R.NEW(FX.INT.RATE.BUY)
            CALL FX.MKTG.ADJ.LCY(MAT R.NEW,FX.ID,"B",LOCAL.EQUIV)
            CONTRACT.AMOUNT=R.NEW(FX.AMOUNT.BOUGHT)
        END
* (Starts change date if not earlier than buy side)
        FOR DEL.NO = 1 TO NO.OF.DELS
            BEGIN CASE
            CASE R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> = R.NEW(FX.DEL.DATE.SELL)<1,DEL.NO>
                DEL.DATES<1,DEL.NO> = R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO>
            CASE R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> < R.NEW(FX.DEL.DATE.SELL)<1,DEL.NO>
                DEL.DATES<1,DEL.NO> = R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO>
            CASE R.NEW(FX.DEL.DATE.BUY)<1,DEL.NO> > R.NEW(FX.DEL.DATE.SELL)<1,DEL.NO>
                DEL.DATES<1,DEL.NO> = R.NEW(FX.DEL.DATE.SELL)<1,DEL.NO>
            END CASE
        NEXT DEL.NO

        YALL.DELS.MATURED = 1
        FOR Y.DEL.DATE.COUNT = 1 TO NO.OF.DELS
        WHILE YALL.DELS.MATURED
            IF DEL.DATES<1,Y.DEL.DATE.COUNT> < NEXT.DATE THEN
                NULL
            END ELSE
                YALL.DELS.MATURED = ""
            END
        NEXT Y.DEL.DATE.COUNT
        FOR DEL.INDEX=1 TO NO.OF.DELS
            GOSUB SET.PROCESS.DELIVERY.CONSOL     ;*
            IF PROCESS.DELIVERY.CONSOL THEN
                GOSUB PROCESS.NON.MAT.DEL
            END
        NEXT DEL.INDEX
* Check whether any processing needs to be done for contracts
* with outstanding amounts
        IF R.NEW(FX.OS.DEL.BUY.AMT) OR R.NEW(FX.OS.DEL.SELL.AMT) OR YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT> OR YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> THEN

            GOSUB PROCESS.DEL.OUTS.AMT
        END
*
    NEXT SELL
*
    RETURN
*
*-----ACCUMULATE TOTALS-------------------------------------------------
*
*     Once per delivery per side of deal. However, multiple
*     accumulations may be necessary if deal is moving and maturing or
*     new and maturing or all three.
*
ACCUM.TOTALS:
*-----------

    ACCUM = ''

*--   C.KEY will hold the 1st 4 fixed part of FX consol key.
    IF SELL THEN
        C.KEY = YKEY.CON.2
    END ELSE
        C.KEY = YKEY.CON.1
    END

    AMC = 1
    LOOP
        IF ACCUM<AMC,1> = '' THEN       ;* insert new consolidation id's for each type
            FOR I = 1 TO 8
                ACCUM<-1> = C.KEY
            NEXT I
        END
    UNTIL ACCUM<AMC,1> = C.KEY DO       ;* and/or locate required id's
        AMC += 8
    REPEAT

    IF NOT(SPOT) THEN
        AMC+=1
    END

    IF SELL THEN
        AMC+=2
    END

    IF INTEREST THEN
        AMC+=4
    END

    LOOP WHILE NEW OR MOVE OR MATURE OR YREVERSAL OR YDELREV OR YDELNEW DO

        ACCUM<AMC,1> = C.KEY
        REMOVE.ID=0

        GOSUB ACCUM.TOTALS.CONS.STATUS

        MOD$=MOD(AMC,8)       ;* gives 1,2,3...0
        IF MOD$=0 THEN
            MOD$=8  ;* gives 1,2,3...8
        END

        ACCUM<AMC,2>=CON.TYPE<MOD$>     ;* gives 'spot/buy', 'spot/sell' etc
        IF AMOUNT < 0 THEN
            IF ACCUM<AMC,3>='' THEN
                ACCUM<AMC,3>=AMOUNT
            END ELSE
                ACCUM<AMC,3>=ACCUM<AMC,3>+AMOUNT
            END
            IF L.AMOUNT > 0 THEN
                L.AMOUNT = L.AMOUNT * (-1)
            END

            IF ACCUM<AMC,5>='' THEN
                ACCUM<AMC,5>=L.AMOUNT
            END ELSE
                ACCUM<AMC,5>=ACCUM<AMC,5>+L.AMOUNT
            END
        END ELSE
            IF ACCUM<AMC,4>='' THEN
                ACCUM<AMC,4>=AMOUNT
            END ELSE
                ACCUM<AMC,4>=ACCUM<AMC,4>+AMOUNT
            END
            IF L.AMOUNT < 0 THEN
                L.AMOUNT = L.AMOUNT * (-1)
            END

            IF ACCUM<AMC,6>='' THEN
                ACCUM<AMC,6>=L.AMOUNT
            END ELSE
                ACCUM<AMC,6>=ACCUM<AMC,6>+L.AMOUNT
            END
        END
        DATES=ACCUM<AMC,7> ; INT.RATES=ACCUM<AMC,11>
        SMC=1       ;* sub-value for date, interest rate & amount
        IF DATES # '' THEN
            OK=0
            GOSUB CHECK.V$DATE.IN.DATES
            IF NOT(SMC) THEN
                SMC=COUNT(DATES,SM)+2
            END
        END         ;* else sub-value is one
        DATES<1,1,SMC>=V$DATE ; INT.RATES<1,1,SMC>=INT.RATE
        ACCUM<AMC,7>=DATES ; ACCUM<AMC,11>=INT.RATES
        IF ACCUM<AMC,8,SMC>='' THEN
            ACCUM<AMC,8,SMC>=AMOUNT
        END ELSE
            ACCUM<AMC,8,SMC>=ACCUM<AMC,8,SMC>+AMOUNT
        END
        ACCUM<AMC,9+REMOVE.ID,-1>=FX.ID ;* reversals go in sub-value 10, otherwise id goes in 9
        GOSUB UPDATE.CONS.RECORD
        ACCUM = ''
    REPEAT

    RETURN

*------------------------------------------------------------------------
    CHECK.V$DATE.IN.DATES:
*--         loop until match found or set SMC to next sub-value
    LOOP UNTIL OK DO
        LOCATE V$DATE IN DATES<1,1,SMC> SETTING SMC ELSE
            SMC=0
        END
        IF SMC THEN
            IF INT.RATES<1,1,SMC>=INT.RATE THEN
                OK=1
            END ELSE
                SMC+=1
            END
        END ELSE
            OK=1
        END
    REPEAT

    RETURN

*------------------------------------------------------------------------
GET.LAST.SPOT.DATE:
*------------------
* <Gets the SPOT date for both the currencies of the contract w.r.t to TODAY.>

    LOCATE R.NEW(FX.CURRENCY.BOUGHT) IN SPOT.LIST<1,1> SETTING FOUND.LSD ELSE
        CURRENCY.CODE = R.NEW(FX.CURRENCY.BOUGHT)
        GOSUB CALL.WORKING.DAY
    END
    BUY.DATE = SPOT.LIST<2,FOUND.LSD>
    LOCATE R.NEW(FX.CURRENCY.SOLD) IN SPOT.LIST<1,1> SETTING FOUND.LSD ELSE
        CURRENCY.CODE = R.NEW(FX.CURRENCY.SOLD)
        GOSUB CALL.WORKING.DAY
    END
    SELL.DATE = SPOT.LIST<2,FOUND.LSD>
    BEGIN CASE
    CASE BUY.DATE = SELL.DATE
        LAST.SPOT.DATE = BUY.DATE
    CASE BUY.DATE > SELL.DATE
        LAST.SPOT.DATE = BUY.DATE
    CASE OTHERWISE
        LAST.SPOT.DATE = SELL.DATE
    END CASE
    RETURN
*------------------------------------------------------------------------
CALL.WORKING.DAY:
*----------------

    IF CURRENCY.CODE = LCCY THEN
        IF FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN       ;* Use the local region
            COUNTRY.CODE = RAISE(FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>)
        END ELSE
            COUNTRY.CODE = CURRENCY.CODE[1,2]
        END
    END ELSE
        COUNTRY.CODE = CURRENCY.CODE[1,2]
    END
*
    LAST.SPOT.DATE = ""
    RETURN.CODE = ""
    RETURN.DIS = ""
    CALL WORKING.DAY("",TODAY,"","S","",COUNTRY.CODE,"",LAST.SPOT.DATE,RETURN.CODE,RETURN.DIS)
    FOUND.CWD = DCOUNT(SPOT.LIST<1>,VM)
    FOUND.CWD +=1
    SPOT.LIST<1,FOUND.CWD> = CURRENCY.CODE
    SPOT.LIST<2,FOUND.CWD> = LAST.SPOT.DATE
    FOUND.LSD = FOUND.CWD
    RETURN
*------------------------------------------------------------------------
MOVE.CHECK:
*----------
* Remove the Date checking code for moving a contract
*             The FX status is enough now
*
* If Spot is indicated, and the status was Fwd, then Move
*
    IF R.OLD(FX.STATUS)<1,DEL.INDEX> THEN
        IF SPOT THEN
            IF R.OLD(FX.STATUS)<1,DEL.INDEX> = 'FWD' THEN
                MOVE = 2
            END
        END
    END ELSE
*

* use old logic to determine MOVE if status is null
* if del.date > previous.spot.date then MOVE
*

* If the FX.LCL.REGION is set and the currency is the
* local currency, use the FX.LCL.REGION instead. if the
* SPOT.BASE.CCY is set, use this as well
* FX.PARAMETERS.REC
*
        IF R.NEW(FX.CURRENCY.BOUGHT) = LCCY AND FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN
            COUNTRY.CODE = RAISE(FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>)
        END ELSE
            COUNTRY.CODE=R.NEW(FX.CURRENCY.BOUGHT)[1,2]
        END
*
        IF FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY> THEN
            COUNTRY.CODE := FM: RAISE(FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY>)
        END
*
        BUY.DATE='' ; RETURN.CODE='' ; RETURN.DIS=''
        CALL WORKING.DAY('',R.DATES(EB.DAT.LAST.WORKING.DAY),'',SPOT.MARKET:'W','',COUNTRY.CODE,'',BUY.DATE,RETURN.CODE,RETURN.DIS)
*
        IF R.NEW(FX.CURRENCY.SOLD) = LCCY AND FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN
            COUNTRY.CODE = FM: RAISE(FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>)
        END ELSE
            COUNTRY.CODE=R.NEW(FX.CURRENCY.SOLD)[1,2]
        END
*
        IF FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY> THEN
            COUNTRY.CODE := FM: RAISE(FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY>)
        END
*
        SELL.DATE='' ; RETURN.CODE='' ; RETURN.DIS=''
        CALL WORKING.DAY('',R.DATES(EB.DAT.LAST.WORKING.DAY),'',SPOT.MARKET:'W','',COUNTRY.CODE,'',SELL.DATE,RETURN.CODE,RETURN.DIS)
*
        IF SELL.DATE > BUY.DATE THEN
            PREVIOUS.LAST.SPOT.DATE=SELL.DATE
        END ELSE
            PREVIOUS.LAST.SPOT.DATE=BUY.DATE
        END
*
        IF V$DATE > PREVIOUS.LAST.SPOT.DATE THEN
            MOVE=2
            R.OLD(FX.STATUS)<1,DEL.INDEX> = 'FWD' ;* ensure Status changed to SPT
        END
*
    END
    RETURN
*------------------------------------------------------------------------
UPDATE.CONS.RECORD:
*------------------
    UPDATE.INDEX=AMC
    IF ACCUM<UPDATE.INDEX,2> = "" THEN
        RETURN
    END

    ENTRY = ""
    FX.ENTRIES = ""
    ENTRY<AC.STE.ACCOUNT.NUMBER> = ""
    ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    ENTRY<AC.STE.AMOUNT.LCY> = 0
    ENTRY<AC.STE.TRANSACTION.CODE> = ''
    ENTRY<AC.STE.NARRATIVE> = ""
    ENTRY<AC.STE.PL.CATEGORY> = ""
    ENTRY<AC.STE.AMOUNT.FCY> = ""
    ENTRY<AC.STE.EXCHANGE.RATE> = ""
    ENTRY<AC.STE.POSITION.TYPE> = 'TR'
    ENTRY<AC.STE.CURRENCY.MARKET> = '1'
    ENTRY<AC.STE.BOOKING.DATE> = TODAY
    ENTRY<AC.STE.VALUE.DATE> = TODAY
    ENTRY<AC.STE.CRF.TYPE> = ""
    ENTRY<AC.STE.CRF.TXN.CODE> = ""
    ENTRY<AC.STE.CRF.MAT.DATE> = ""
    VAL.DATES = ACCUM<UPDATE.INDEX,7>
    IDS = FX.ID
    ENTRY<AC.STE.OUR.REFERENCE> = IDS[1,12]
    ENTRY<AC.STE.CRF.TXN.CODE> = CONSOL.STATUS
    ENTRY<AC.STE.SYSTEM.ID> = 'FX'
    SYSTEM.ID = ENTRY<AC.STE.SYSTEM.ID>

*--   ACCUM<1,1> will only have Currency after ECB.
    ENTRY<AC.STE.CRF.CURRENCY> = FIELD(ACCUM<UPDATE.INDEX,1>,".",4,1)
    ENTRY<AC.STE.CURRENCY> = FIELD(ACCUM<UPDATE.INDEX,1>,".",4,1)
    ENTRY<AC.STE.CURRENCY.MARKET> = FIELD(ACCUM<UPDATE.INDEX,1>,".",2,1)
    ENTRY<AC.STE.CRF.TYPE> = ACCUM<UPDATE.INDEX,2>
*--   Add CONTRACT.BAL.ID here, to update ECB correctly
    IF SELL THEN
        ENTRY<AC.STE.CONTRACT.BAL.ID> = ENTRY<AC.STE.OUR.REFERENCE>:'.S'
    END ELSE
        ENTRY<AC.STE.CONTRACT.BAL.ID> = ENTRY<AC.STE.OUR.REFERENCE>:'.B'
    END
    ENTRY<AC.STE.SUPPRESS.POSITION> = ""
    ENTRY<AC.STE.CRF.MAT.DATE> = VAL.DATES
    ENTRY<AC.STE.PRODUCT.CATEGORY> = R.NEW(FX.CATEGORY.CODE)
    ENTRY<AC.STE.CUSTOMER.ID> = R.NEW(FX.COUNTERPARTY)
    IF  ENTRY<AC.STE.CURRENCY> # LCCY THEN
        ENTRY<AC.STE.AMOUNT.LCY>   = ACCUM<UPDATE.INDEX,5>
        IF ENTRY<AC.STE.AMOUNT.LCY> = "" THEN
            ENTRY<AC.STE.AMOUNT.LCY> = ACCUM<UPDATE.INDEX,6>
        END
    END ELSE
        CONS.XRATE = ''
    END
    ENTRY<AC.STE.EXCHANGE.RATE> = CONS.XRATE
    ENTRY<AC.STE.CONTRACT.INT.RATE> = INT.RATES
    ENTRY<AC.STE.ACCOUNT.OFFICER> =  R.NEW(FX.ACCOUNT.OFFICER)
    IF ACCUM<UPDATE.INDEX,3> OR ACCUM<UPDATE.INDEX,5> THEN
        ENTRY<AC.STE.AMOUNT.FCY> = ACCUM<UPDATE.INDEX,3>
        IF ENTRY<AC.STE.CURRENCY> = LCCY THEN
            ENTRY<AC.STE.AMOUNT.LCY> = ACCUM<UPDATE.INDEX,3>
        END
    END ELSE
        ENTRY<AC.STE.AMOUNT.FCY> = ACCUM<UPDATE.INDEX,4>
        IF ENTRY<AC.STE.CURRENCY> = LCCY THEN
            ENTRY<AC.STE.AMOUNT.LCY> = ACCUM<UPDATE.INDEX,4>
        END
    END
    UPD.MODE = 'SAO'
    FX.ENTRIES<-1> = LOWER(ENTRY)
    CALL EB.ACCOUNTING(SYSTEM.ID, UPD.MODE, FX.ENTRIES, '')

    IF REMOVE.ID AND NOT(SOD.MAT) THEN
        SELL.IND = SELL
        GOSUB GET.CONSOL.KEY
        IF CONS.KEY THEN
            OLD.CONSOL.KEY = CONS.KEY
            NEW.CONSOL.KEY = ''

            R.SCT=''
            R.SCT<RE.SCT.SYSTEM.ID> = 'FX':'*':'STA'        ;*SYSTEM.ID
            R.SCT<RE.SCT.TXN.REF> = ECB.ID        ;*trasaction reference
            R.SCT<RE.SCT.PRODUCT> = 'FX'          ;*Product
            R.SCT<RE.SCT.CRF.TXN.CODE> = 'STA'    ;*TXN.CODE for removing the key from link file

            GOSUB UPDATE.STATIC.CHANGE.TODAY.FILE ;*Updates the STATIC.CHANGE.TODAY

        END
    END

    IF NOT(SOD.MAT) AND (MATURED.CONTRACT OR YREVERSED.CONTRACT) THEN
        GOSUB DEL.POS.TRANS.FOR.AMORTISE.POS.DEALS
    END

    RETURN

*-----------------------------------------------------------------------------
DEL.POS.TRANS.FOR.AMORTISE.POS.DEALS:
*-----------------------------------

    IF R.NEW(FX.AMORTISE.POSITION) NE "NO" AND R.NEW(FX.AMORTISE.POSITION) NE "" THEN
        Y.POS.TRAN.ID = FX.ID[1,12]:"1"
        CALL F.DELETE("F.POS.TRANSACTION",Y.POS.TRAN.ID)
    END
*
    RETURN
*-----------------------------------------------------------------------------
UPDATE.LINK.FILE:
*---------------

    IF R.NEW(FX.COUNTERPARTY)='' THEN
        RETURN      ;* negotiated deals
    END

    CPARTY.ID = R.NEW(FX.COUNTERPARTY):"-":SESSION.NO
    CUST.WORK.REC = ""

    CALL F.READU("F.CUSTOMER.FOREX.WORK", CPARTY.ID, CUST.WORK.REC,F.CUST.FOREX.WORK,ER,"")
    CUST.WORK.REC<-1> = FX.ID:"_":UPDATE.LINK

*--   Update the CUSTOMER.FOREX.WORK file for updation
*--   of CUSTOMER.FOREX in the POST job.
    CALL F.WRITE("F.CUSTOMER.FOREX.WORK",CPARTY.ID,CUST.WORK.REC)

    RETURN
*-----------------------------------------------------------------------------
CHECK.HISTORY.REC:
*-----------------
* GET LAST AVAIL HIST REC

    Y.FX.TEMP.REC = ""
    YHIS.NO = 1
    YREC.INDIC = 1
*--   Search history records in steps of 10 history nos.
*--   to locate the range.
    LOOP
        YHIS.SNO = YHIS.NO * 10
        YHIS.KEY = FX.ID:";":YHIS.SNO
        READ Y.FX.TEMP.REC FROM F.FOREX$HIS, YHIS.KEY ELSE
            Y.FX.TEMP.REC = ""
            YREC.INDIC = ""
        END
    UNTIL YREC.INDIC = "" DO
        YHIS.NO += 1
    REPEAT
*--   Now locate and read the last history record
    Y.FX.TEMP.REC = "" ; YERROR = ""

* Dont pass the FX.ID directly to read the history record, because
* the id of the history record returned by the routine contains a semicolon.
* This avoids the overwrite of the value in FX.ID

    FX.HIS.ID = ''
    FX.HIS.ID = FX.ID
    CALL EB.READ.HISTORY.REC(F.FOREX$HIS, FX.HIS.ID, Y.FX.TEMP.REC, YERROR)

    IF YERROR = "" THEN
        MATPARSE R.NEW FROM Y.FX.TEMP.REC,FM

*--      Change all the statuses to 'REV'
        NO.OF.DELS = DCOUNT(Y.FX.TEMP.REC<FX.OUR.ACCOUNT.PAY>,VM)
        FOR I = 1 TO NO.OF.DELS
            Y.FX.TEMP.REC<FX.STATUS,I> = "REV"
        NEXT I

*--      Write the record back
        CALL F.WRITE("F.FOREX$HIS",FX.HIS.ID,Y.FX.TEMP.REC)
    END ELSE
        TEXT = "& CONTRACT MISSING IN FOREX FILE":FM:FX.ID
        GOSUB FATAL.ERROR
    END

    RETURN
*
*------------------------------------------------------------------------
GET.PREV.WRKNG.DAY.SPOT.DATE:
*----------------------------
* gets the spot date for the last working day
*
* This function is modified so that a common date between the curiencies
* and the SPOT.BASE.CCY(s)is calculated. If a currency is local and
* FX.LCL.REGION is set, it is used instead.
*
*------------------------------------------------------------------------
*
    LOCATE R.NEW(FX.CURRENCY.BOUGHT) IN YPREV.WORKING.DAY.SPOT.LIST<1,1> SETTING FOUND.PWD ELSE
        IF R.NEW(FX.CURRENCY.BOUGHT) = LCCY AND FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN
            CURRENCY.CODE = FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>
        END ELSE
            CURRENCY.CODE = R.NEW(FX.CURRENCY.BOUGHT)
        END
*
        IF FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY> THEN
            CURRENCY.CODE := FM : FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY>
        END
*
        GOSUB PROC.PREV.SPOT
    END
    BUY.DATE = YPREV.WORKING.DAY.SPOT.LIST<2,FOUND.PWD>
    LOCATE R.NEW(FX.CURRENCY.SOLD) IN YPREV.WORKING.DAY.SPOT.LIST<1,1> SETTING FOUND.PWD ELSE
        IF R.NEW(FX.CURRENCY.SOLD) = LCCY AND FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN
            CURRENCY.CODE = FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>
        END ELSE
            CURRENCY.CODE = R.NEW(FX.CURRENCY.SOLD)
        END
*
        IF FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY> THEN
            CURRENCY.CODE := FM: FX.PARAMETERS.REC<FX.P.SPOT.BASE.CCY>
        END
*
        GOSUB PROC.PREV.SPOT
    END
    SELL.DATE = YPREV.WORKING.DAY.SPOT.LIST<2,FOUND.PWD>
    BEGIN CASE
    CASE BUY.DATE = SELL.DATE
        YSPOT.DATE.FOR.LAST.WRKNG.DAY = BUY.DATE
    CASE BUY.DATE > SELL.DATE
        YSPOT.DATE.FOR.LAST.WRKNG.DAY = BUY.DATE
    CASE OTHERWISE
        YSPOT.DATE.FOR.LAST.WRKNG.DAY = SELL.DATE
    END CASE

    RETURN
*------------------------------------------------------------------------
PROC.PREV.SPOT:
*--------------
* using last working day call working day
*------------------------------------------------------------------------
*
    IF FX.PARAMETERS.REC<FX.P.FX.LCL.REGION> THEN
        COUNTRY.CODE = RAISE( FX.PARAMETERS.REC<FX.P.FX.LCL.REGION>)
    END ELSE
        COUNTRY.CODE = CURRENCY.CODE
    END
    YSPOT.DATE.FOR.LAST.WRKNG.DAY = ""
    RETURN.CODE = ""
    RETURN.DIS = ""
    CALL WORKING.DAY("",R.DATES(EB.DAT.LAST.WORKING.DAY),"",SPOT.MARKET:"W","",COUNTRY.CODE,"",YSPOT.DATE.FOR.LAST.WRKNG.DAY,RETURN.CODE,RETURN.DIS)
    FOUND.PPS = DCOUNT(YPREV.WORKING.DAY.SPOT.LIST,VM)
    FOUND.PPS +=1
    YPREV.WORKING.DAY.SPOT.LIST<1,FOUND.PPS> = CURRENCY.CODE
    YPREV.WORKING.DAY.SPOT.LIST<2,FOUND.PPS> = YSPOT.DATE.FOR.LAST.WRKNG.DAY
    FOUND.PWD = FOUND.PPS
    RETURN
*
*------------------------------------------------------------------------
SET.OPTION.DETAILS:
*------------------
* for reversed option contracts reads the rec from RE.FOREX.OPTION and
* sets R.NEW with flds from option rec
*------------------------------------------------------------------------
    R.NEW(FX.DEL.AMOUNT.SELL) = YRE.FOREX.OPTION.REC<RE.FXO.DEL.AMT.SELL>
    R.NEW(FX.DEL.DATE.SELL) = YRE.FOREX.OPTION.REC<RE.FXO.DEL.DATE.SELL>
    R.NEW(FX.DEL.AMOUNT.BUY) = YRE.FOREX.OPTION.REC<RE.FXO.DEL.AMT.BUY>
    R.NEW(FX.DEL.DATE.BUY) = YRE.FOREX.OPTION.REC<RE.FXO.DEL.DATE.BUY>
    R.NEW(FX.DEL.LCY.AMT) = YRE.FOREX.OPTION.REC<RE.FXO.DEL.LCY.AMT>
*
    RETURN
*------------------------------------------------------------------------
READ.FX.OPTION:
*--------------
*
    READ YRE.FOREX.OPTION.REC FROM F.RE.FOREX.OPTION, FX.ID
    ELSE
        YRE.FOREX.OPTION.REC = ""
    END
*
    RETURN
*
*------------------------------------------------------------------------
COMPARE.DEL.INFO:
*----------------
* reads re.forex.option(prev days ) and compares delivery instuction
* flds for changes in option details
*
* <Returns whether any details changed in Delivery fields or the Outstandgin amounts. Comparison>
* <is done w.r.t R.NEW and already written RE.FOREX.OPTION>

    YDEL.INSTRUCTIONS.CHANGED = 0
    OS.DETAILS.CHANGED = 0
    OPTION.AMT.UTILISED = 0
    OPTION.RESIDUAL.BALANCE = 0
    GOSUB READ.FX.OPTION

    OS.OLD.DATE = YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.BUY.EOP>
    OS.OLD.DATE<2> = YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.SEL.EOP>
    SAV.FX.OPTION = YRE.FOREX.OPTION.REC


    IF R.NEW(FX.VALUE.DATE.BUY) GE TODAY AND R.NEW(FX.VALUE.DATE.BUY) LT NEXT.DATE THEN
        IF R.NEW(FX.OS.DEL.BUY.AMT) THEN
            OPTION.RESIDUAL.BALANCE = 1
        END
    END
    IF R.NEW(FX.VALUE.DATE.SELL) GE TODAY AND R.NEW(FX.VALUE.DATE.SELL) LT NEXT.DATE THEN
        IF R.NEW(FX.OS.DEL.SELL.AMT) THEN
            OPTION.RESIDUAL.BALANCE = 1
        END
    END
    IF OPTION.RESIDUAL.BALANCE AND MULTI.RATE.CONTRACT THEN
        GOSUB FX.OPTION.INSERT.LAST.DEL
    END
    IF YRE.FOREX.OPTION.REC <> "" THEN
        IF R.NEW(FX.DEL.AMOUNT.SELL) <> YRE.FOREX.OPTION.REC<RE.FXO.DEL.AMT.SELL> THEN
            YDEL.INSTRUCTIONS.CHANGED = 1
        END
*
        IF R.NEW(FX.DEL.DATE.SELL) <> YRE.FOREX.OPTION.REC<RE.FXO.DEL.DATE.SELL> THEN
            YDEL.INSTRUCTIONS.CHANGED = 1
        END
*
        IF R.NEW(FX.DEL.AMOUNT.BUY) <> YRE.FOREX.OPTION.REC<RE.FXO.DEL.AMT.BUY> THEN
            YDEL.INSTRUCTIONS.CHANGED = 1
        END
*
        IF R.NEW(FX.DEL.DATE.BUY) <> YRE.FOREX.OPTION.REC<RE.FXO.DEL.DATE.BUY> THEN
            YDEL.INSTRUCTIONS.CHANGED = 1
        END

*--      Compare the outstanding amounts
        IF R.NEW(FX.OS.DEL.BUY.AMT) # YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT> THEN
            IF R.NEW(FX.OS.DEL.BUY.AMT) THEN
                OS.DETAILS.CHANGED = 1
            END ELSE
                OPTION.AMT.UTILISED = 1
            END
        END
*
        IF R.NEW(FX.OS.DEL.SELL.AMT) # YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> THEN
            IF R.NEW(FX.OS.DEL.SELL.AMT) THEN
                OS.DETAILS.CHANGED = 1
            END ELSE
                OPTION.AMT.UTILISED = 1
            END
        END

        IF R.NEW(FX.VALUE.DATE.BUY) # YRE.FOREX.OPTION.REC<RE.FXO.ORG.VALBUY.DATE> AND YRE.FOREX.OPTION.REC<RE.FXO.ORG.VALBUY.DATE> THEN
            OS.DETAILS.CHANGED = 1
        END

        IF R.NEW(FX.VALUE.DATE.SELL) # YRE.FOREX.OPTION.REC<RE.FXO.ORG.VALSELL.DATE> AND YRE.FOREX.OPTION.REC<RE.FXO.ORG.VALSELL.DATE> THEN
            OS.DETAILS.CHANGED = 1
        END
*

    END
*
    IF NOT(MULTI.RATE.CONTRACT) THEN
        OPTION.AMT.UTILISED = 0         ;* Do this as of now only for Multi-Rate contracts
    END
    RETURN
*
*------------------------------------------------------------------------
UPDATE.FOREX.OPTION:
*-------------------
* updates RE.FOREX.OPTION with todays info
* checks for matured deliverys and sets paid indic on RE.FOREX.OPTION
*------------------------------------------------------------------------
*
    CALL EOD.FX.UPD.FOREX.OPTION(FX.ID,ACTION,NO.OF.DELS,YRE.FOREX.OPTION.REC)

    RETURN

*
*------------------------------------------------------------------------
*
RAISE.OS.DEL.AMT.CONSOL.ENTRY:
*----------------------------
*
*
* Raise consol entries for both the sell & buy amounts
*
* Firstly check if the amounts are all zero then this could
* be a situation where a deal is being fully taken up and
* therefore in the change process we could be coming
* with a zero new amount.
*
    IF NOT(AMT.LCY) AND NOT(BUY.AMT) AND NOT(SELL.AMT) THEN
        RETURN
    END

    ACCUM = ""
*--   If the deal matures then remove the link otherwise leave it in there
    IF YREVERSED.CONTRACT THEN
        ID.NEW = FX.ID
    END
*
    IF MATURED.CONTRACT OR YREVERSED.CONTRACT THEN
        ACCUM<1,10> = ID.NEW
    END ELSE
        ACCUM<1,9> = ID.NEW
    END
    IF SELL THEN
        CALL CALC.ERATE.LOCAL(AMT.LCY,R.NEW(FX.CURRENCY.SOLD),SELL.AMT,CONS.XRATE)
        ACCUM<1,1> = YKEY.CON.2
        ACCUM<1,2> = "FXOPTSELL"
        IF SELL.AMT < 0 THEN
            ACCUM<1,3> = SELL.AMT
            ACCUM<1,5> = AMT.LCY * (-1)
        END ELSE
            ACCUM<1,4> = SELL.AMT
            ACCUM<1,6> = AMT.LCY
        END
        ACCUM<1,7> = VAL.SELL.DATE
        ACCUM<1,8> = SELL.AMT
    END ELSE
        CALL CALC.ERATE.LOCAL(AMT.LCY,R.NEW(FX.CURRENCY.BOUGHT),BUY.AMT,CONS.XRATE)
        ACCUM<1,1> = YKEY.CON.1
        ACCUM<1,2> = "FXOPTBUY"
        IF BUY.AMT < 0 THEN
            ACCUM<1,3> = BUY.AMT
            ACCUM<1,5> = AMT.LCY * (-1)
        END ELSE
            ACCUM<1,4> = BUY.AMT
            ACCUM<1,6> = AMT.LCY
        END
        ACCUM<1,7> = VAL.BUY.DATE
        ACCUM<1,8> = BUY.AMT
    END

*--   Call UPDATE.CONS.RECORD to update consol record
    AMC = 1
    GOSUB UPDATE.CONS.RECORD

    RETURN
*
*------------------------------------------------------------------------
PROCESS.STATIC.CHANGES:
*----------------------
*--   After ECB, update the STATIC.CHANGE.TODAY file to trigger the static.changes,
*--   which will be done thro the generic static change processing job RE.STATIC.CHANGE.
    FOR SELL = 0 TO 1

        R.SCT = ''
        R.SCT<RE.SCT.SYSTEM.ID> = 'FX':'*CUS'
        R.SCT<RE.SCT.CUSTOMER> = R.NEW(FX.COUNTERPARTY)
        R.SCT<RE.SCT.CURRENCY.MARKET> = R.NEW(FX.CURRENCY.MARKET)
        IF R.NEW(FX.FORWARD.RATE) THEN
            R.SCT<RE.SCT.INTEREST.RATE> =  R.NEW(FX.FORWARD.RATE)
        END ELSE
            R.SCT<RE.SCT.INTEREST.RATE> =  R.NEW(FX.SPOT.RATE)
        END
        R.SCT<RE.SCT.CRF.TXN.CODE> = 'APP'
        R.SCT<RE.SCT.OLD.PRODCAT> = R.NEW(FX.CATEGORY.CODE)
        IF SELL THEN
            R.SCT<RE.SCT.CURRENCY> = R.NEW(FX.CURRENCY.SOLD)
            R.SCT<RE.SCT.INTEREST.BASIS> = R.NEW(FX.INT.BASIS.SOLD)
            R.SCT<RE.SCT.CONTRACT.VALUE.DATE> = R.NEW(FX.VALUE.DATE.SELL)
            CONTRACT.ID = FX.ID:'.S'
            SELL.IND = 1
        END ELSE
            R.SCT<RE.SCT.CURRENCY> = R.NEW(FX.CURRENCY.BOUGHT)
            R.SCT<RE.SCT.INTEREST.BASIS> = R.NEW(FX.INT.BASIS.BOUGHT)
            R.SCT<RE.SCT.CONTRACT.VALUE.DATE> = R.NEW(FX.VALUE.DATE.BUY)
            CONTRACT.ID = FX.ID:'.B'
            SELL.IND = 0
        END

        R.SCT<RE.SCT.TXN.REF> = CONTRACT.ID
        ECB.ID = CONTRACT.ID
        GOSUB GET.CONSOL.KEY

        R.SCT<RE.SCT.PRODUCT> = 'FX'
        R.SCT<RE.SCT.OLD.CONSOL.KEY> = CONS.KEY
        R.SCT<RE.SCT.NEW.CONSOL.KEY> = ""

        OLD.CONSOL.KEY = R.SCT<RE.SCT.OLD.CONSOL.KEY>
        NEW.CONSOL.KEY = R.SCT<RE.SCT.NEW.CONSOL.KEY>

        GOSUB UPDATE.STATIC.CHANGE.TODAY.FILE     ;*Updates the STATIC.CHANGE.TODAY

    NEXT SELL

    RETURN

*-----FX UNCONF CPARTY/BROKER---------------------------------------------
FX.UNCONF.CPARTY.BROKER:
*-----------------------

    IF R.NEW(FX.CONF.BY.CPARTY)='' AND R.NEW(FX.DEAL.SUB.TYPE)='' THEN
        F.FX.UNCONF = F.FX.UNCONF.CPARTY
        FX.UNCONF.ID=R.NEW(FX.COUNTERPARTY):"*":FOREX.ID
        GOSUB FX.UNCONF
    END
    IF R.NEW(FX.CONFIRMD.BY.BROKER)='' AND R.NEW(FX.BROKER) MATCHES '1N0N' THEN
        F.FX.UNCONF = F.FX.UNCONF.BROKER
        FX.UNCONF.ID=R.NEW(FX.BROKER):"*":FOREX.ID
        GOSUB FX.UNCONF
    END
    RETURN

*-----FX UNCONF-----------------------------------------------------------
FX.UNCONF:
*---------

****************************************************************************
* The FX.COUNTERPARTY file was always being chosen irrespective of a Broker/Cparty
* verification. This has been altered to use the Cparty/Broker file
* appropriately by choosing the F.FX.UNCONF variable insted of F.FX.UNCONF.
* FX.COUNTERPARTY file that was earlier being deleted in the DELETE statement below
*
****************************************************************************
    READ FX.UNCONF FROM F.FX.UNCONF,FX.UNCONF.ID THEN
        DELETE F.FX.UNCONF, FX.UNCONF.ID
    END

    RETURN
*
*------------------------------------------------------------------------
*
DETERMINE.NEW.VALUE.DATES:
*------------------------
*
* There could be two situation under which the new date could be
* required
* 1. If there was a changed or reversal on the contract
*    but no rolling forward of a rate. In this case the date
*    must be obtained from the next date in the option rates table
*    minus 1 calendar day.
* 2. There may have been changes but also a rolling forward of a rate
*    has occured. In this case use the latest rate populated earlier
*    by the program called ROLLED.TO.DATE
*
    IF NOT(ROLLED.TO.DATE.BUY) THEN
        IF R.NEW(FX.SOD.MAT) = 'YES' THEN
            DATE.TO.LOCATE = R.DATES(EB.DAT.NEXT.WORKING.DAY)
        END ELSE
            DATE.TO.LOCATE = TODAY
        END
        LOCATE DATE.TO.LOCATE IN R.NEW(FX.OPTION.RATEDATE)<1,1> BY "AR" SETTING RATE.POSN ELSE
        END
* Add 1 to rate posn to get the next position
        IF NOT(MULTI.RATE.CONTRACT) THEN
* For a Multi-Rate contract Do not increase the rate position.
            RATE.POSN +=1
        END
* If the first position is found then must make it second so as to
* pick up the end of the first period
        IF RATE.POSN = 1 THEN
            RATE.POSN = 2
        END
        IF RATE.POSN > DCOUNT(R.NEW(FX.OPTION.RATEDATE),VM) THEN
            VAL.BUY.DATE = R.NEW(FX.VALUE.DATE.BUY)
            VAL.SELL.DATE = R.NEW(FX.VALUE.DATE.SELL)
        END ELSE
            VAL.BUY.DATE = R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN>
            VAL.SELL.DATE = R.NEW(FX.OPTION.RATEDATE)<1,RATE.POSN>
        END
    END ELSE
        VAL.BUY.DATE = ROLLED.TO.DATE.BUY
        VAL.SELL.DATE = ROLLED.TO.DATE.SELL
    END
    IF VAL.SELL.DATE # R.NEW(FX.VALUE.DATE.SELL) AND VAL.BUY.DATE # R.NEW(FX.VALUE.DATE.BUY) THEN
        DISPL = "1D"
        CALL CALENDAR.DAY(VAL.BUY.DATE,"-",DISPL)
        VAL.BUY.DATE = DISPL
        DISPL = "1D"
        CALL CALENDAR.DAY(VAL.SELL.DATE,"-",DISPL)
        VAL.SELL.DATE = DISPL
    END

    BEGIN CASE
    CASE NOT(SELL)
        YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.BUY.EOP> = VAL.BUY.DATE
    CASE SELL
        YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.SEL.EOP> = VAL.SELL.DATE
    END CASE



    RETURN
*
*------------------------------------------------------------------------
*
DETERMINE.OLD.VALUE.DATES:
*------------------------
*
    VAL.BUY.DATE = YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.BUY.EOP>
    VAL.SELL.DATE = YRE.FOREX.OPTION.REC<RE.FXO.OS.LST.CRF.SEL.EOP>
*
    RETURN
*
*------------------------------------------------------------------------
*
WRITE.FX:
*-------
*
* Firstly write out the history record
*
* The history record write and update of Curr number
* to be removed as done in called routine
* Cannot use called routine must do writes here
*
    ID$HIS=ID.NEW:';':R.NEW.SAVE(FX.CURR.NO)
    MATWRITE R.NEW.SAVE ON F.FOREX$HIS,ID$HIS
*
    R.NEW(FX.CURR.NO) +=1
    R.NEW(FX.INPUTTER) = TNO:"_":OPERATOR
    TIME.STAMP = TIMEDATE()
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
    R.NEW(FX.DATE.TIME) = X
    R.NEW(FX.AUTHORISER) = TNO:"_EOD.FX"
    MATWRITE R.NEW ON F.FOREX,ID.NEW
    REWRITE.IND = 0
    RETURN
*
*------------------------------------------------------------------------
GET.ACTIVE.RATE:
* CHANGE.RATEDATE - Coming date
* RATE.POSN       - Active rate position

    OPTION.RATE.ID="" ; DEL.RATE.POS = '' ; DEL.DATE = ''
    OPTION.POSN=""
    OPTION.RATEDATE = R.NEW(FX.OPTION.RATEDATE)
*--- Find active option rate position
    LOCATE CHANGE.RATEDATE IN R.NEW(FX.DEL.DATE.BUY)<1,1> SETTING DEL.DATE ELSE
        DEL.DATE = ''
    END
    IF DEL.DATE THEN
        DEL.RATE.POS = R.NEW(FX.DEL.RATE.ID)<1,DEL.DATE>
    END ELSE
        LOOP
            LOCATE CHANGE.RATEDATE IN OPTION.RATEDATE<1,1> BY "AR" SETTING DEL.RATE.POS ELSE
                DEL.RATE.POS = 0
            END
        WHILE DEL.RATE.POS
            OPTION.RATEDATE<1, DEL.RATE.POS> = ""
            OPTION.RATE.ID :=R.NEW(FX.OPTION.RATE.ID)<1, DEL.RATE.POS> : VM
            OPTION.POSN := DEL.RATE.POS :VM
        REPEAT
        IF OPTION.RATE.ID THEN
            OPTION.RATE.MAX.ID = MAXIMUM(OPTION.RATE.ID)
            LOCATE OPTION.RATE.MAX.ID IN OPTION.RATE.ID<1,1> SETTING Y.POSN ELSE
                Y.POSN = 0
            END
            DEL.RATE.POS = OPTION.POSN<1, Y.POSN>
        END
    END

    RETURN
*------------------------------------------------------------------------
PROCESS.NON.IN.DST:
*------------------

*<Need to introduce code here to update the position on the day the delivery becomes active.>

    NEW.ENTRIES.ARRAY = ""
*
    FOR DEL.INDEX = 1 TO NO.OF.DELS
        REC.P = R.NEW(FX.REC.ACC.POSTED)<1,DEL.INDEX>
        PAY.P = R.NEW(FX.PAY.ACC.POSTED)<1,DEL.INDEX>
        REC.D = R.NEW(FX.DEL.DATE.BUY)<1,DEL.INDEX>
        PAY.D = R.NEW(FX.DEL.DATE.SELL)<1,DEL.INDEX>
        MAT.D = REC.D
*
        IF PAY.D < MAT.D THEN
            MAT.D = PAY.D
        END
*
        GOSUB CHECK.FOR.ACCRUAL.AND.REPORT
*
        IF CONDITION THEN
            BEGIN CASE        ;* check for possible accrual back-out at maturity
            CASE R.NEW(FX.REVALUATION.TYPE)=''    ;* no accruals
            CASE R.NEW(FX.REVALUATION.TYPE)='RB'  ;* no accruals
            CASE 1
                GOSUB ACCRUAL.MATURITY
            END CASE

            IF REC.P = "" OR PAY.P = "" THEN
                ACCOUNTING.LIST<1,-1> = DEL.INDEX
            END
            IF MAT.D LT NEXT.DATE OR (MAT.D EQ NEXT.DATE AND SPLIT.MONTH AND R.NEW(FX.SOD.MAT) EQ 'YES') THEN
                DEL.NO = DEL.INDEX
                GOSUB SETUP.FROM.R.NEW
                ITEM.ID = "COMPLETED"
                EARLIEST.DAY = TODAY
                MATURITY.DATE = ""
                ETEXT = "" ; SORT.DATA = ''
                VM.INDEX = DEL.INDEX
                GOSUB UPDATE.REPORTING.LIST
            END
        END
    NEXT DEL.INDEX
*
    IF ACCOUNTING.LIST # "" THEN
        FUNCTION.STORE = V$FUNCTION
        V$FUNCTION = "I"

*--      Set FX.CURR.NO to 0 before passing to EOD.ACCOUNTING
        YCURR.NO = 0
        RETURN.CODE = ""
        RETURN.CODE<1> = "B"
        RETURN.CODE<2> = ACCOUNTING.LIST

        IF ENTRY.ARR THEN
            NO.OF.ENTS = DCOUNT(ENTRY.ARR,FM)
            FOR I = 1 TO NO.OF.ENTS
                NEW.ENTRIES.ARRAY<-1> = ENTRY.ARR<I>
            NEXT I
        END

        CALL FX.NOSTRO.ENTRY(NEW.ENTRIES.ARRAY,RETURN.CODE)
        CALL FX.EOD.DEL.CHARGE(NEW.ENTRIES.ARRAY,RETURN.CODE,DEL.INDEX)
    END

    IF NEW.ENTRIES.ARRAY THEN
        CALL EB.ACCOUNTING("EOD.FX","SAO",NEW.ENTRIES.ARRAY,"")
        CONTRACT.ID = ID.NEW
        CALL.EB.POS = "YES"   ;*  Set the flag to call EB.POS.ACCOUNTING
    END

    IF ACCOUNTING.LIST # "" THEN
        REWRITE.IND = 1
        V$FUNCTION = FUNCTION.STORE
    END

    IF FX.UPD.POS.MULTI.RATE THEN
        CALL FX.EOD.UPDATE.POSITION(OS.OLD.DATE,OS.NEW.DATE,SAV.FX.OPTION,OLD.PERIOD.RATE)
        CONTRACT.ID = ID.NEW
        CALL.EB.POS = "YES"   ;*  Set the flag to call EB.POS.ACCOUNTING
    END

    IF CALL.EB.POS THEN
        EB.POS.CONTRACT = CONTRACT.ID
        IF SOD.MAT THEN
            IF R.NEW(FX.SOD.MAT) EQ 'YES' THEN
                EB.POS.CONTRACT<2> = TODAY
            END ELSE
                POS.PERIOD.END = TODAY
                CALL CDT('', POS.PERIOD.END, '-1C')
                EB.POS.CONTRACT<2> = POS.PERIOD.END
            END
        END
        CALL EB.POS.ACCOUNTING(EB.POS.CONTRACT)
    END

    RETURN
*------------------------------------------------------------------------
EOD.PROCESS.FX.SOD:
*------------------

    DEAL.VALUE.DATE = R.NEW(FX.VALUE.DATE.BUY)
    IF R.NEW(FX.VALUE.DATE.SELL) < DEAL.VALUE.DATE THEN
        DEAL.VALUE.DATE = R.NEW(FX.VALUE.DATE.SELL)
    END
    IF DEAL.VALUE.DATE LE TODAY THEN
        MAT.CONTRACT = 1
    END ELSE
        MAT.CONTRACT = 0
    END

    IF R.NEW(FX.DEAL.DATE) EQ DEAL.VALUE.DATE THEN
        MAT.CONTRACT = 0
    END

    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)
    IF MAT.CONTRACT THEN
*--      Need to get the consol keys from ECB and update the link file to remove it
*--      once the conotract get matured.
        FOR I = 0 TO 1
            SELL.IND = I
            GOSUB GET.CONSOL.KEY
            IF CONS.KEY THEN
                OLD.CONSOL.KEY = CONS.KEY
                NEW.CONSOL.KEY = ''

                R.SCT=''
                R.SCT<RE.SCT.SYSTEM.ID> = 'FX':'*':'STA'    ;*SYSTEM.ID
                R.SCT<RE.SCT.TXN.REF> = ECB.ID    ;*trasaction reference
                R.SCT<RE.SCT.PRODUCT> = 'FX'      ;*Product
                R.SCT<RE.SCT.CRF.TXN.CODE> = 'STA'          ;*TXN.CODE for removing the key from link file

                GOSUB UPDATE.STATIC.CHANGE.TODAY.FILE       ;*Updates the STATIC.CHANGE.TODAY
            END
        NEXT I
        IF R.NEW(FX.OPTION.DATE) THEN
            ACTION = 'D'
            GOSUB UPDATE.FOREX.OPTION   ;* Deleting the file RE.FOREX.OPTION after crossing the value date
        END
        GOSUB DEL.POS.TRANS.FOR.AMORTISE.POS.DEALS
    END

    IF R.NEW(FX.OPTION.DATE) THEN
        FOR Y.CTR = 1 TO NO.OF.DELS
            IF (R.NEW(FX.DEL.DATE.BUY)<1,Y.CTR> LE TODAY OR R.NEW(FX.DEL.DATE.SELL)<1,Y.CTR> LE TODAY) THEN
                REC.EXIT = 1
                RETURN
            END
            Y.CTR = NO.OF.DELS
        NEXT Y.CTR
    END ELSE
        IF R.NEW(FX.VALUE.DATE.BUY) LE TODAY OR R.NEW(FX.VALUE.DATE.SELL) LE TODAY THEN
            REC.EXIT = 1
            RETURN
        END
    END

    RETURN
*---------------------------------------------------------------------------
GET.CONSOL.KEY:
*--------------

    IF SELL.IND THEN
        PREFIX = '.S'
    END ELSE
        PREFIX = '.B'
    END

    ECB.ID = FX.ID[1,12]:PREFIX
    GOSUB READ.ECB
    CONS.KEY = R.ECB<ECB.CONSOL.KEY>

    RETURN
*---------------------------------------------------------------------------
READ.ECB:
*--------
    YERR = '' ; R.ECB = ''
    CALL F.READ(FN.ECB, ECB.ID, R.ECB, F.ECB, YERR)

    RETURN
*---------------------------------------------------------------------------
PROCESS.DEL.OUTS.AMT:
*--------------------

    BEGIN CASE
    CASE NEW
*--         Add the new amount
        BUY.AMT = R.NEW(FX.OS.DEL.BUY.AMT) * (-1)
        SELL.AMT = R.NEW(FX.OS.DEL.SELL.AMT)
        GOSUB DETERMINE.NEW.VALUE.DATES
        AMT.LCY = R.NEW(FX.OS.LCY.EQUIV.AMT)
        CONSOL.STATUS = "NEW"
        GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY

    CASE YREVERSED.CONTRACT
*--         Reverse out the previous amount
        BUY.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT>
        SELL.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> * (-1)
        GOSUB DETERMINE.OLD.VALUE.DATES
        AMT.LCY = YRE.FOREX.OPTION.REC<RE.FXO.OS.LCY.EQUIV.AMT>
        CONSOL.STATUS = "REV"
        REMOVE.ID = 1
        GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY
*--      Now move the new values of the value dates used
    CASE MATURED.CONTRACT
*--         Matured deal therefore call FX.CONF.DELIVERY
*--         to create a confirmation advice
        CALL FX.CONF.DELIVERY(RETURN.CODE)

*--         Reverse out the reversed or matured amount
        BUY.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT>
        SELL.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> * (-1)
        VAL.BUY.DATE = R.NEW(FX.VALUE.DATE.BUY)
        VAL.SELL.DATE = R.NEW(FX.VALUE.DATE.SELL)
        AMT.LCY = YRE.FOREX.OPTION.REC<RE.FXO.OS.LCY.EQUIV.AMT>
        CONSOL.STATUS = "MAT"
        REMOVE.ID = 1
        GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY
    CASE OS.DETAILS.CHANGED
        IF NOT(YDEL.INSTRUCTIONS.CHANGED) OR (YDEL.INSTRUCTIONS.CHANGED AND YDELREV) THEN
*--            If the delivery instructions have changed then perform
*--            only when the flag ydelrev is set so that it gets done
*--            only once. Otherwise do it any way

*--            Reverse out the previous amount

            BUY.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT>
            SELL.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> * (-1)
            GOSUB DETERMINE.OLD.VALUE.DATES
            AMT.LCY = YRE.FOREX.OPTION.REC<RE.FXO.OS.LCY.EQUIV.AMT>
            CONSOL.STATUS = "RLO"
            GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY
*--            Add the new amount
            BUY.AMT = R.NEW(FX.OS.DEL.BUY.AMT) * (-1)
            SELL.AMT = R.NEW(FX.OS.DEL.SELL.AMT)
            GOSUB DETERMINE.NEW.VALUE.DATES
            AMT.LCY = R.NEW(FX.OS.LCY.EQUIV.AMT)
            CONSOL.STATUS = "RLI"
            GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY

        END
    CASE YDEL.INSTRUCTIONS.CHANGED AND OPTION.AMT.UTILISED AND YDELREV
*--         When the option amounts are utilised, the OPT consol entries need to be reversed.
        BUY.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.BUY.AMT>
        SELL.AMT = YRE.FOREX.OPTION.REC<RE.FXO.OS.DEL.SELL.AMT> * (-1)
        GOSUB DETERMINE.OLD.VALUE.DATES
        AMT.LCY = YRE.FOREX.OPTION.REC<RE.FXO.OS.LCY.EQUIV.AMT>
        CONSOL.STATUS = "MAT"
        REMOVE.ID = 0
        GOSUB RAISE.OS.DEL.AMT.CONSOL.ENTRY


    END CASE

    RETURN
*---------------------------------------------------------------------------------
PROCESS.REVERSED.CONTRACT:
*------------------------

    GOSUB CHECK.HISTORY.REC

    YKEY.CON.1 = "FX.":R.NEW(FX.CURRENCY.MARKET):".":R.NEW(FX.POSITION.TYPE.BUY)
    YKEY.CON.1 := ".": R.NEW(FX.CURRENCY.BOUGHT)
    YKEY.CON.2 = "FX.":R.NEW(FX.CURRENCY.MARKET):".":R.NEW(FX.POSITION.TYPE.SELL)
    YKEY.CON.2 := ".": R.NEW(FX.CURRENCY.SOLD)

    IF R.NEW(FX.DEAL.SUB.TYPE) # '' OR NOT(R.ECB<ECB.CONSOL.KEY>) THEN
        YRE.FOREX.OPTION.REC = ""
        RETURN
    END

    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)
    IF R.NEW(FX.OPTION.DATE) <> "" THEN
        GOSUB COMPARE.DEL.INFO
        IF YDEL.INSTRUCTIONS.CHANGED THEN
            GOSUB SET.OPTION.DETAILS
*--         recount NO.OF.DELS as r.new is changed
            NO.OF.DELS = DCOUNT(R.NEW(FX.DEL.DATE.BUY),VM)
        END
    END
    GOSUB GET.PREV.WRKNG.DAY.SPOT.DATE
    NEW.RECORD = 0
    UPDATE.LINK = 0
    YDELNEW = 0
    YDELREV = 0
    YDELMAT = 0
    YOPTION.DEAL = 0

*--   for reversal of an option deal there is no option processing.
*--   But reversal entries are raised using previous days delivery instructions
    YREVERSAL = 1
    GOSUB ACCUM.BALANCES
    YREVERSAL = 0 ; ACTION = 'D'
    GOSUB UPDATE.FOREX.OPTION
    YRE.FOREX.OPTION.REC = ""

    RETURN
*------------------------------------------------------------------------
PROCESS.OPT.DEL.INS.CHANGE:
*--------------------------

    MAT YR.NEW.SAVE = MAT R.NEW
    YDELNEW = 0
    YDELREV = 0 ; YDELMAT = 0
    REWRITE.IND = NEW.RECORD
    UPDATE.LINK = NEW.RECORD

*--   reverse last del info using prev spot date
    GOSUB SET.OPTION.DETAILS
    NO.OF.DELS = DCOUNT(R.NEW(FX.DEL.DATE.BUY),VM)
    GOSUB GET.PREV.WRKNG.DAY.SPOT.DATE
    YDELREV = 1
    GOSUB ACCUM.BALANCES
    YDELREV = 0

*--   raise new entries using new del info
    MAT R.NEW = MAT YR.NEW.SAVE
    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)
    YDELNEW = 1
    SAVE.MATURED = MATURED.CONTRACT
    MATURED.CONTRACT = 0
    GOSUB GET.LAST.SPOT.DATE
    GOSUB ACCUM.BALANCES
    YDELNEW = 0

*--   checks for maturity  for new del info
    YDELMAT = 1
    GOSUB GET.LAST.SPOT.DATE
    GOSUB ACCUM.BALANCES
    YDELMAT = 0
    MATURED.CONTRACT = SAVE.MATURED
    IF R.NEW(FX.VALUE.DATE.BUY) < NEXT.DATE AND R.NEW(FX.VALUE.DATE.SELL) < NEXT.DATE THEN
        UPDATE.LINK=2
    END

    IF UPDATE.LINK THEN
        GOSUB UPDATE.LINK.FILE
    END

    IF YCHANGED.CONTRACT THEN
        GOSUB PROCESS.STATIC.CHANGES
    END
    ACTION = 'U' ; GOSUB UPDATE.FOREX.OPTION
    YRE.FOREX.OPTION.REC = ""

    RETURN
*------------------------------------------------------------------------
PROCESS.NON.MAT.DEL:
*-------------------

*--   process only deal info which is not matured for this run
    SPOT = 0

*--   if reversed then set only SPOT flag by comparing the spot period
*--   w.r.t last working day
    IF YREVERSED.CONTRACT THEN
        IF YRE.FOREX.OPTION.REC<RE.FXO.STATUS,DEL.INDEX> THEN
            IF YRE.FOREX.OPTION.REC<RE.FXO.STATUS,DEL.INDEX> = "SPT" THEN
                SPOT = 1
            END
        END ELSE
            IF R.NEW(FX.STATUS)<1,DEL.INDEX> = "SPT" THEN
                SPOT = 1
            END
        END
    END

    IF YOPTION.DEAL THEN
        GOSUB CHECK.OPTION.FOR.SPT.MVMT
    END

*--   Set Status if new, otherwise
*--   Perform move check
    MVMT.CHECK =0
    BEGIN CASE
    CASE YDELMAT AND V$DATE LE LAST.SPOT.DATE AND R.OLD(FX.STATUS)<1,DEL.INDEX> EQ 'FWD' AND MULTI.RATE.CONTRACT
        MVMT.CHECK =1
    CASE NOT(YREVERSAL) AND NOT(YDELNEW) AND NOT(YDELREV) AND NOT(YDELMAT)
        MVMT.CHECK =1
    END CASE

    IF MVMT.CHECK=1 THEN
        GOSUB CHECK.FOR.SPOT.MVMT
    END
    IF NEW OR MOVE OR MATURE OR YREVERSAL OR YDELREV OR YDELNEW THEN
        FOR INTEREST=0 TO (R.NEW(FX.REVALUATION.TYPE)='IH')

            GOSUB PROCESS.REVAL.TYPE

        NEXT INTEREST

*--      Rewrite deal if new, or status has changed
        IF NEW THEN
            REWRITE.IND = 1
        END ELSE
            GOSUB SET.STATUS.DELIVERY
        END
    END

    RETURN

*------------------------------------------------------------------------
CHECK.FOR.SPOT.MVMT:
*--------------------------------

    IF V$DATE LE LAST.SPOT.DATE OR (LAST.SPOT.DATE LT NEXT.DATE AND V$DATE = NEXT.DATE) OR R.NEW(FX.DEAL.TYPE) EQ "SP" THEN
* For a cross currency setup and a long holiday, if the next date is the mat date and the contract has not
* moved to spot yet, then allow the contract for the movement.
* This scenario would occur only in the case of a Cross currency contract with a long holiday setup.
*
        SPOT=1
        IF NOT(NEW) THEN
            GOSUB MOVE.CHECK

*--            Cater for Move not being set
            IF MOVE <> 2 THEN
                R.NEW(FX.STATUS)<1,DEL.INDEX> = 'SPT'
                REWRITE.IND = 1
            END
        END ELSE
            R.NEW(FX.STATUS)<1,DEL.INDEX> = 'SPT'
        END
    END
    IF V$DATE < NEXT.DATE OR (V$DATE EQ NEXT.DATE AND SPLIT.MONTH AND R.NEW(FX.SOD.MAT) EQ 'YES') THEN
        MATURE=1

*--         MAT populated only after both BUY and SELL are processed
        IF SELL = 1 THEN
            R.NEW(FX.STATUS)<1,DEL.INDEX> = "MAT"
        END

        REWRITE.IND.1 = 1
        IF YALL.DELS.MATURED THEN
            Y.FLAG.REMOVE.ID = 1
        END ELSE
            Y.FLAG.REMOVE.ID = 0
        END
    END

* check to remove the contract from link only if all dels matures and outstanding
* delivery amount is null.
    GOSUB CHECK.REMOVE.FROM.LINK

*--      Set status to FWD if it hasn't been set and not MOVE
    IF NOT(R.NEW(FX.STATUS)<1,DEL.INDEX>) AND MOVE <> 2 THEN
        R.NEW(FX.STATUS)<1,DEL.INDEX> = 'FWD'
        REWRITE.IND = 1
    END

    RETURN

*------------------------------------------------------------------------
CHECK.OPTION.FOR.SPT.MVMT:

    IF YDELREV THEN
        IF YRE.FOREX.OPTION.REC<RE.FXO.STATUS,DEL.INDEX> = "SPT" THEN
            SPOT = 1
        END
    END

    IF YDELNEW THEN
        IF V$DATE LE LAST.SPOT.DATE THEN
            SPOT = 1
        END
    END

*--      for delivery maturities only movement to be considered is for
*--      maturity not from forward to spot
    IF YDELMAT THEN
        IF V$DATE < NEXT.DATE OR (V$DATE EQ NEXT.DATE AND SPLIT.MONTH AND R.NEW(FX.SOD.MAT) EQ 'YES') THEN
            MATURE = 1
*--            MAT populated only after both BUY and SELL are processed
            IF SELL = 1 THEN
                R.NEW(FX.STATUS)<1,DEL.INDEX> = "MAT"
            END

            IF YALL.DELS.MATURED THEN
*--               Link file (RE.CONSOL.FOREX ) link to be broken only if all
*--               dels are Matured ....
                Y.FLAG.REMOVE.ID = 1
            END ELSE
                Y.FLAG.REMOVE.ID = 0
            END
        END

* check to check the contract from link only if all dels matures and outstanding
* delivery amount is null.
        GOSUB CHECK.REMOVE.FROM.LINK

        IF V$DATE LE LAST.SPOT.DATE THEN
            SPOT = 1
        END
    END

    RETURN


*------------------------------------------------------------------------
CHECK.REMOVE.FROM.LINK:
*--      Remove the link only if there is no outstanding amounts
*--      If there is an outstanding amount the link will only be
*--      remove when the deal matures.
    IF R.NEW(FX.OS.DEL.BUY.AMT) OR R.NEW(FX.OS.DEL.SELL.AMT) THEN
        Y.FLAG.REMOVE.ID = 0
    END

    RETURN
*------------------------------------------------------------------------
SET.STATUS.DELIVERY:
*-------------------

    IF R.OLD(FX.STATUS)<1,DEL.INDEX> THEN
        IF CONSOL.STATUS = 'SPT' THEN
            R.NEW(FX.STATUS)<1,DEL.INDEX> = CONSOL.STATUS
            IF R.OLD(FX.STATUS)<1,DEL.INDEX> NE R.NEW(FX.STATUS)<1,DEL.INDEX> THEN
                REWRITE.IND = 1
            END
        END
    END

*--   Check if the status needs to be updated when 'DLV' has been passed
    IF CONSOL.STATUS = 'DLV' AND YDELNEW THEN
        IF V$DATE LE LAST.SPOT.DATE THEN
            R.NEW(FX.STATUS)<1,DEL.INDEX> = "SPT"
            REWRITE.IND = 1
        END ELSE
            R.NEW(FX.STATUS)<1,DEL.INDEX> = "FWD"
            REWRITE.IND = 1
        END
    END

    RETURN
*------------------------------------------------------------------------
PROCESS.REVAL.TYPE:
*------------------

    IF R.NEW(FX.REVALUATION.TYPE)='IH' THEN
        IF INTEREST THEN

*--         move restore of MOVE and MATURE markers
            MOVE=YSAVE.MOVE ; MATURE=YSAVE.MATURE
            IF SELL THEN
                AMOUNT=R.NEW(FX.TOTAL.INT.SOLD)
                LOCAL.AMOUNT=R.NEW(FX.EQUIV.INT.SOLD)
            END ELSE
                AMOUNT=R.NEW(FX.TOTAL.INT.BOUGHT)
                LOCAL.AMOUNT=-R.NEW(FX.EQUIV.INT.BOUGHT)
            END
        END ELSE
            IF SELL THEN
                AMOUNT=R.NEW(FX.NOTIONAL.SELL.AMT)
                LOCAL.AMOUNT=LOCAL.EQUIV-R.NEW(FX.EQUIV.INT.SOLD)
            END ELSE
                AMOUNT=R.NEW(FX.NOTIONAL.BUY.AMT)
                LOCAL.AMOUNT=LOCAL.EQUIV+R.NEW(FX.EQUIV.INT.BOUGHT)
            END
        END
    END ELSE
        AMOUNT=DEL.AMOUNTS<1,DEL.INDEX>
        LOCAL.AMOUNT=LOCAL.EQUIV

*--      Call split delivery if outstanding exists by default
        IF NO.OF.DELS > 1 OR R.NEW(FX.OS.DEL.BUY.AMT) THEN
            DELIVERY.AMOUNTS=DEL.AMOUNTS
            GOSUB SPLIT.DELIVERY.EQUIVALENTS
        END
    END
    L.AMOUNT=LOCAL.AMOUNT

    IF SELL THEN
        CURRENCY.BUY=R.NEW(FX.CURRENCY.SOLD)
    END ELSE
        CURRENCY.BUY=R.NEW(FX.CURRENCY.BOUGHT)
    END
    AMOUNT.BUY=AMOUNT*(-1)
    CURRENCY.SELL=LCCY
    AMOUNT.SELL=L.AMOUNT
    RATE='' ; CALL EXCHRATE(R.NEW(FX.CURRENCY.MARKET),CURRENCY.BUY,AMOUNT.BUY,CURRENCY.SELL,AMOUNT.SELL,'',RATE,'','','') ; RATE=ABS(RATE*1) ; ETEXT=''
    CONS.XRATE=RATE

    IF NOT(SELL) THEN
        AMOUNT=AMOUNT*(-1)
    END

*--   save flags as they are reset within ACCUM.TOTALS to
*--   control the loop
    YSAVE.MOVE=MOVE ; YSAVE.MATURE=MATURE

    IF NOT(R.NEW(FX.OS.DEL.BUY.AMT)) AND NOT(R.NEW(FX.OS.DEL.SELL.AMT)) OR MULTI.RATE.CONTRACT THEN
        YSAVE.NEW = NEW
        YSAVE.DELREV = YDELREV
        YSAVE.DELNEW = YDELNEW
        YSAVE.REVERSAL = YREVERSAL
        GOSUB ACCUM.TOTALS
        NEW = YSAVE.NEW
        YDELREV = YSAVE.DELREV
        YDELNEW = YSAVE.DELNEW
        YREVERSAL = YSAVE.REVERSAL
    END
*--   restore flags
*--   move restore of MOVE and MATURE markers

    RETURN
*------------------------------------------------------------------------
ACCUM.TOTALS.CONS.STATUS:
*------------------------

    BEGIN CASE
    CASE YDELREV
        YDELREV = 0
        CONSOL.STATUS='DLV'
        AMOUNT=AMOUNT*(-1)
        L.AMOUNT=L.AMOUNT*(-1)
        REMOVE.ID = 0
    CASE YDELNEW
        YDELNEW=0
        CONSOL.STATUS='DLV'
        REMOVE.ID = 0
    CASE YREVERSAL
        YREVERSAL=0
        CONSOL.STATUS='REV'
        AMOUNT=AMOUNT*(-1)
        L.AMOUNT=L.AMOUNT*(-1)
        REMOVE.ID=1
    CASE NEW
        NEW=0
        IF MULTI.RATE.CONTRACT THEN
*--            For multi-rate during takedowns the transaction code has to be DLV.
            CONSOL.STATUS='DLV'
        END ELSE
            CONSOL.STATUS='NEW'
        END
    CASE MOVE=2
        MOVE=1
        CONSOL.STATUS='SPT'
        AMC+=1
        AMOUNT=AMOUNT*(-1)
        L.AMOUNT=L.AMOUNT*(-1)
        REMOVE.ID = 0
    CASE MOVE
        MOVE=0
        AMC-=1
        ACCUM<AMC,1>=C.KEY
        AMOUNT=AMOUNT*(-1)
        L.AMOUNT=L.AMOUNT*(-1)
        REMOVE.ID=0
    CASE MATURE
        MATURE=0
        CONSOL.STATUS='MAT'
        AMOUNT=AMOUNT*(-1)
        L.AMOUNT=L.AMOUNT*(-1)
        REMOVE.ID = Y.FLAG.REMOVE.ID
    END CASE

    RETURN
*------------------------------------------------------------------------
PROCESS.IN.POST.MAT:
*-------------------

    BEGIN CASE
    CASE R.NEW(FX.SWAP.REF.NO) = ""
        IF POST.MATURITY.DATE GE FAR.VALUE.DATE THEN
            ID$HIS=ID.NEW:';':R.NEW(FX.CURR.NO)
*--            Matured deal
            MATWRITE R.NEW ON F.FOREX$HIS,ID$HIS
            REWRITE.IND = 0
            DELETE F.FOREX,ID.NEW
            FOREX.ID=ID.NEW ; GOSUB FX.UNCONF.CPARTY.BROKER
        END
    CASE OTHERWISE
*--         Check to see if the final leg has been reversed
        NO.OF.LEGS = DCOUNT(R.NEW(FX.SWAP.REF.NO),VM)
        READV DUM FROM F.FOREX, R.NEW(FX.SWAP.REF.NO)<1,NO.OF.LEGS>, 0 THEN
            SWAP.REVERSED = ""
        END ELSE
            SWAP.REVERSED = 1
        END
        IF R.NEW(FX.SWAP.REF.NO)<1,NO.OF.LEGS> = ID.NEW OR SWAP.REVERSED THEN
            GOSUB PROCESS.POST.MAT.SWAP
        END ELSE
*--            Main contract should be written for swaps.
            IF REWRITE.IND OR REWRITE.IND.1 THEN
                GOSUB WRITE.FX
            END
        END
    END CASE

    RETURN

*------------------------------------------------------------------------
PROCESS.POST.MAT.SWAP:

    FOR LEG.NO = 1 TO NO.OF.LEGS
        LEG.ID = R.NEW(FX.SWAP.REF.NO)<1,LEG.NO>
        ERROR.IND = 0
        MAT R.NEW="" ; ETEXT=""
        MATREAD R.NEW FROM F.FOREX,LEG.ID ELSE
            MAT R.NEW = ''
            ETEXT=""
            CALL EXCEPTION.LOG("S",'FX','EOD.FX','DELETE MULTI LEG',920,'',FNAME,LEG.ID,REC.NO,'LEG ':LEG.NO:' NOT ON LIVE FILE','')
            ERROR.IND = 1
        END
        IF NOT(ERROR.IND) THEN
            ID$HIS=LEG.ID:';':R.NEW(FX.CURR.NO)
*--                  Reversed deal
            MATWRITE R.NEW ON F.FOREX$HIS,ID$HIS
            REWRITE.IND = 0
            DELETE F.FOREX,LEG.ID
            FOREX.ID=LEG.ID ; GOSUB FX.UNCONF.CPARTY.BROKER
        END

        IF SWAP.REVERSED THEN
*--                  Already in history
            LEG.NO = NO.OF.LEGS
        END

    NEXT LEG.NO

    RETURN

*------------------------------------------------------------------------
FATAL.ERROR:
*-----------
    CALL FATAL.ERROR("EOD.FX")

    RETURN
*-----------------------------------------------------------------------------
*** <region name= SET.PROCESS.DELIVERY.CONSOL>
SET.PROCESS.DELIVERY.CONSOL:
* For a Multi-Option contract, do not Process already exising delivery sets
* if any new delivery instruction is added that Day.
***
    PROCESS.DELIVERY.CONSOL = 0


    V$DATE=DEL.DATES<1,DEL.INDEX>
    V$STATUS = R.NEW(FX.STATUS)<1,DEL.INDEX>
    IF SELL THEN
        RE.FX.DATE = RE.FXO.DEL.DATE.SELL
    END ELSE
        RE.FX.DATE = RE.FXO.DEL.DATE.BUY
    END

    IF  V$DATE GE TODAY OR V$STATUS NE "MAT" THEN
        PROCESS.DELIVERY.CONSOL = 1
    END
    IF MULTI.RATE.CONTRACT AND PROCESS.DELIVERY.CONSOL THEN
        IF (OS.DETAILS.CHANGED OR OPTION.AMT.UTILISED) AND V$DATE EQ YRE.FOREX.OPTION.REC<RE.FX.DATE,DEL.INDEX> AND (YDELNEW OR YDELREV) THEN
            PROCESS.DELIVERY.CONSOL = 0
        END
    END

    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= FX.OPTION.INSERT.LAST.DEL>
FX.OPTION.INSERT.LAST.DEL:
*** <desc>Inserts the last delivery instruction for MULTI.RATE contracts on the value date automatically, provided there is some residual balance. i.e. Force delivery if we are crossing the value date</desc>

* Assume that there is atleast one delivery that is inputted.
    CALL FX.EOD.OPTION.INS.LAST.DEL(REWRITE.IND)
    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)       ;* Refresh the value of NO.OF.DELS.

    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= UPDATE.STATIC.CHANGE.TODAY.FILE>
UPDATE.STATIC.CHANGE.TODAY.FILE:
*** <desc>Updates the STATIC.CHANGE.TODAY to remove the contract from link file </desc>
    CALL UPDATE.STATIC.CHANGE.TODAY(ECB.ID,OLD.CONSOL.KEY,NEW.CONSOL.KEY,R.SCT) ;*Updates the STATIC.CHANGE.TODAY
    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= CHECK.FOR.OPTION.CONTRACT>
CHECK.FOR.OPTION.CONTRACT:
    NO.OF.DELS = DCOUNT(R.NEW(FX.OUR.ACCOUNT.PAY),VM)
    FOR Y.CTR = 1 TO NO.OF.DELS
        IF (R.NEW(FX.DEL.DATE.BUY)<1,Y.CTR> GT TODAY AND R.NEW(FX.DEL.DATE.SELL)<1,Y.CTR> GT TODAY) THEN
            REC.EXIT = 1
            RETURN
        END
        IF SPLIT.MONTH AND R.NEW(FX.DEL.DATE.BUY)<1,Y.CTR> EQ TODAY AND R.NEW(FX.DEL.DATE.SELL)<1,Y.CTR> EQ TODAY AND R.NEW(FX.SOD.MAT) EQ 'NO' THEN
            REC.EXIT = 1
            RETURN
        END
        Y.CTR = NO.OF.DELS
    NEXT Y.CTR
    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= CHECK.FOR.ACCRUAL.AND.REPORT>
CHECK.FOR.ACCRUAL.AND.REPORT:
    IF SPLIT.MONTH THEN
        IF R.NEW(FX.SOD.MAT) EQ 'YES' THEN
            CONDITION = ((REC.D GE FIRST.DAY.OF.MONTH AND REC.D LE TODAY) OR (PAY.D GE FIRST.DAY.OF.MONTH AND PAY.D LE TODAY))
        END ELSE
            CONDITION = ((REC.D GE FIRST.DAY.OF.MONTH AND REC.D < TODAY) OR (PAY.D GE FIRST.DAY.OF.MONTH AND PAY.D < TODAY))
        END
    END ELSE
        CONDITION = ((REC.D GE TODAY AND REC.D < NEXT.DATE) OR (PAY.D GE TODAY AND PAY.D < NEXT.DATE))
    END
    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= CALC.L.AMT.FOR.NON.OPT>
CALC.L.AMT.FOR.NON.OPT:
    IF DEL.INDEX < NO.OF.DELS THEN
        DELIVERY.EQUIV=LOCAL.AMOUNT*DELIVERY.AMOUNTS<1,DEL.INDEX>/CONTRACT.AMOUNT         ;* correctly signed...
        DELIVERY.EQUIV=OCONV(ICONV(DELIVERY.EQUIV,LOCAL.FORMAT),LOCAL.FORMAT)   ;* ...and rounded
        LOCAL.AMOUNT=DELIVERY.EQUIV     ;* equivalent apportioned in direct ratio...
    END ELSE
*--     ...unless it's the last delivery, in which case an adjustment is made
*--     to exactly match buy or sell local equivalent
        TOTAL.DELIVERY.EQUIV=LOCAL.AMOUNT         ;* starting with total amount...
        FOR I=1 TO NO.OF.DELS
            IF I#DEL.INDEX THEN
                DELIVERY.EQUIV=LOCAL.AMOUNT*DELIVERY.AMOUNTS<1,I>/CONTRACT.AMOUNT         ;* correctly signed...
*--           ...and rounded (which is why each of the other delivery equivalents
*--           are calculated seperately and subtracted from the total)
                DELIVERY.EQUIV=OCONV(ICONV(DELIVERY.EQUIV,LOCAL.FORMAT),LOCAL.FORMAT)
                TOTAL.DELIVERY.EQUIV-=DELIVERY.EQUIV
            END
        NEXT I
        LOCAL.AMOUNT=TOTAL.DELIVERY.EQUIV         ;* ...and finishing with the remainder

        IF LOCAL.AMOUNT < 0 THEN
            LOCAL.AMOUNT += R.NEW(FX.OS.LCY.EQUIV.AMT)
        END ELSE
            LOCAL.AMOUNT -= R.NEW(FX.OS.LCY.EQUIV.AMT)
        END
    END
    RETURN
*** </region>
*------------------------------------------------------------------------
*** <region name= SPLIT.MONTH.REVAL.ACCRUALS>
SPLIT.MONTH.REVAL.ACCRUALS:
    IF SPLIT.MONTH THEN
        REVAL = R.NEW(FX.REVALUATION.TYPE)
        IF REVAL MATCHES 'SL':VM:'IN':VM:'IH':VM:'SF' THEN
            MAT R.NEW.SAVE = MAT R.NEW
            IF R.NEW(FX.CO.CODE) AND R.NEW(FX.CO.CODE) NE ID.COMPANY THEN
                CALL LOAD.COMPANY(R.NEW(FX.CO.CODE))
            END
            GOSUB FX.REVAL.ACCRUALS
            IF NOT(ER) AND ENTRIES AND (REWRITE.IND OR REWRITE.IND.1) THEN
                GOSUB WRITE.FX
            END
        END
    END
    RETURN
*** </region>
*------------------------------------------------------------------------
END

