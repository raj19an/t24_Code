*-----------------------------------------------------------------------------
* <Rating>4411</Rating>
*-----------------------------------------------------------------------------
*    Version 30 08/06/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 8.05.1 released on 03/02/88
    SUBROUTINE LIMIT.CHECK.FX (PREF.NO, PTXN.DATE, PTXN.REF.MNE, PTXN.CCY,
    PTXN.AMT, POTHER.CCY, MAT MLIM.REC, MAT MLIM.DAILY.OS, PCURR.NO,
    PCALL.TIME, PCALL.ID, YEXIT.PROGRAM, YREVAL.IND, YTXN.EQUIV, YTXN.FULL.EQUIV,
    YLIM.KEY, PRETURN.CODE, PTXN.FAMT)
*
* This subroutine handles all the checks required to verify
* that funds are available under an FX credit line.
*
* 16/09/96 - GB961293
*            Use the full amount to check the clean risk and not the
*            calculated
*
* 25/10/96 - GB9601483
*            Translate GLOBAL limit reference MNEMONIC
*
* 11/09/98 - GB9801133
*            if in the batch check the common netting flag, to
*            cater for multi threading
*
*
* 19/02/99 - GB9900203
*            CHECK THE ADVISED AND INTERNAL LIMITS IN LIMIT.PARAMETER
*            AND OVERRIDE LIMITS ACCORDINGLY.
*
* 15/11/99 - GB9901601
*            Replace hard coded override messages with key to override
*            message file.
*
* 07/06/00 - GB0001409
*            Put the currency code before the excess clean risk amount in the
*            OVERRIDE (now using CL.RISK.EXCESS record).
*
* 21/08/00 - GB0002043
*            Add extra dispo information to various dispo item records.
*
* 11/10/00 - GB0002584
*            Call EB.BUILD.OVERRIDE.TEXT to create text for translation
*            when store override is bypassed.
*
* 21/11/00 - GB0003040
*            Remove statement 'IF R.USER<1> = PAULA THEN'
*
* 30/05/01 - GB0101563
*            The additional info required for dispo processing has not been
*            setup for override EXCESS.ID
*
* 06/08/01 - GLOBUS_EN_10000035
*            Dispo phase 4
*            Construct Dynamic Array TEXT to contain new elements for Dispo Phase 4 Project
*            Changes include:
*               1.  Replace TEXT<5> - DISPO OFFICER with ACC.NO - Account Number.
*               2.  Add Transaction Code as TEXT<7>
*               3.  Add Limit ID as TEXT<8>
*               4.  Add Posting Restrict ID as TEXT<9>
*            This code has been added to enhance processing when Dispo Items are created.
*            Overrides where code has been added:
*                  "ADVISED.EXCESS"
*                  "EXCESS.ID"
*
* 20/11/01 - GLOBUS_EN_10000269
*            Check the currency wise outstanding for each
*            transaction hitting the limit and generate an
*            override when it exceeds the ceiling defined in
*            ALLOWED.AMT field for that currency.
*
* 19/02/02 - GLOBUS_BG_100000553
*            When the Limit record is changed, the overrides
*            for all the Allowed CCY need to be given, if
*            it exceeds the OS.CCY in the Limit record.
*
* 07/06/02 - GLOBUS_CI_10002226
*            EB.EOD.ERROR raised instead of Fatal out when
*            LIMIT.DAILY.OS record is missing.
*
* 19/07/02 - GLOBUS_CI_10002764
*           Some changes made to the error statement
*           to make it more descriptive.
*
* 31/12/2002 - EN_10001552
*  Limit Updation at Different rates.
*  **********************************
*         When the contract currency is different from that of the
*         the limit's currency, then revaluation is done by calling
*         LIMIT.RATE.REVAL.
*         2)pass limit.reference as the last parameter to LIMIT.
*           CURR.CONV for updating Limit Outstanding online.
*
* 26/01/2003 - EN_10001572
*               Limit Utilisation
*               When netting is set to 'Y' in Limit.Parameter &
*               when a limit.reference , routine is attached for
*               calculating OS amount by the new method of netting,
*               a call to New routine CALC.FX.PROFIT.LOSS is done
*               in para net.txns. This routine will return the OS amt
*               & ccy to update the Limit record.Also the new routine
*               updates live file LIMIT.FX.PROFIT.LOSS.
*
* 05/02/03 - BG_100003394
*            Compilation error in jbase due to var ERROR.
*            Changed ERROR to REVAL.ERR & initialised.
*
* 01/03/03 - BG_100003636
*            Changes for EN_100001572 , as parent limit was not updated.
*
* 27/03/03 - BG_100003939
*            NEW.NETTING flag to be set only Fx.Routine is found.

* 02/08/03 - CI_10011403
*           Limit updations were not correct for Non Revolving limits - product/sub product.
* 02/06/03 - CI_10011577
*           File LIMIT.FX.PROFIT.LOSS is not created when global limits
*           exists.
*           In relation to EN_10001572. changes done to calculate
*           Netting by new Routine attahed at Limit Parameter level
*           for all Fx limit refernce even if not specified and only
*           routine attached.
*
* 05/09/03 - BG_100005110
*            Removed * in line FN.FOREX = 'F.FOREX'
*
* 08/09/03 - EN_10001975
*               Pass reference no with out trimming before calling the
*               new routine.
*
* 06/OCT/03 - BG_100005312
*             Changes done to rectify the problem, while amending the
*             Limit record for the field LIMIT.DAILY.OS
* 03/11/03 - CI_10014281
*            "Exceeds ALLOWED.AMT " override should be raised only when
*             ALLOWED.AMT fld has amount specified which is exceeded by
*             the contract.
*
* 18/11/03 - BG_100005679
*            The field REPL.VALUE is not getting cleared while deleting
*            the INAU transaction.
*
* 20/05/04 - CI_10019783
*            Override message changed to Override id.
*
* 15/09/04 - GLOBUS_BG_100007236
*            Replacement of all the READ's and DBR's with CACHE.READ for
*            performance enhancement.
*
* 14/12/04 - EN_10002386
*            This Enhancement For Performance Imporvement. Remove
*            All DBR And Change To CACHE.READ. Remove Error Message Logic
*            From This Routine And Call A Routine LI.ASSEMBLE.DISPO.MSG.
*
* 15/09/05 - CI_10034681
*            Variable MLIM.REC(LI.TOTAL.OS) assigned properly.
*
* 13/12/06 - CI_10046086
*             LIMIT.FX.PROFIT.LOSS file is cleared after cob, for the customers
*             who have only global and product limits and no sub-product limit.
*
* 29/05/07 - CI_10049411
*            In case of UPDATE.RATE,after revaluation, Limit TOTAL.OS is updated wrongly.
*             If the main customer has more than one liability customer then the TOTAL.OS is
*            updated for only one customer without including the others.
*            If the second field of YREVAL.IND is set, by pass call to
*            LIMIT.RATE.REVAL. It means this transaction is already revalued
*            while processing the first transaction of the limit.
*
* 24/08/07 - CI_10051030
*            Real entries are generated instead of Forward entries for FX FW
*            contracts via OFS.MESSAGE.SERVICE.
*
* 07/05/08 - CI_10055212
*            When UPDATE.RATE is not set to YES the CCY and AMT fields
*            are updated.
*
* 22/05/08 - CI_10055596
*            Real entries are generated instead of Forward entries
*            for forward value dated deals inputted during the COB (NS).
*
* 30/05/08 - CI_10055736(CSS REF:HD0811773)
*            CHECK.LIMIT field in limit record is checked before raising overrides.
*
* 24/02/09 - CI_10060900
*            Fatal error while rolling over MM contract
*
* 12/03/09 - BG_100022651
*            Needs to be updated in separate multivalue set in LIMIT.DAILY.OS record
*            incase of currency or company is different for the same transaction
*            reference
*
* 02/06/09 - BG_100023884
*            Need to populate the variable LIMIT.NETTING.IND, since it is not common variable
*
* 29/06/09 - CI_10064099
*            Changes made to calculate TOTAL.CLEAN.RISK only once
*
* 06/10/09 - CI_10066627
*            Fix done by CI_10055212 does not allow the system to calculate OS.CCY
*            and OS.AMT fields online when revaluation is set. Now changes done to
*            update these fields online. On revaluation it is updated in LIMIT.RATE.REVAL
*            routine itself and no need to append again here.
*
* 13/05/10 - RTC WORK ITEM 48659
*            Check included to skip the updation of summing up the TXN.AMT and OTHER.FULL.AMOUNT
*            fields for contracts other than MM. For other FX related contracts, the LIMIT.DAILY.OS
*            is updated as a separate multivalue set.
*
* 27/05/10 - Enhancement 16211 / Task 50128
*            New option BOTH provided in LIMIT.PARAMETER for field ADDITIONAL.VAL, so
*            that whenever the transaction amount exceeds either internal or advised
*            amount system throws an override message.
*-------------------------------------------------------Insert statements
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.CUSTOMER
    $INSERT I_F.LIMIT
    $INSERT I_F.LIMIT.PARAMETER
    $INSERT I_F.LIMIT.DAILY.OS
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_F.FOREX
    $INSERT I_F.COMPANY
    $INSERT I_F.SPF
    $INSERT I_F.LIMIT.FX.PROFIT.LOSS
*
* Check for NS CONTRACT also which should behave as online process
    NS.CONTRACT = 0
    FX.ID = ID.NEW[1,12]
    CALL NS.CONTRACT.CHECK(FX.ID,NS.CONTRACT)
*
    FN.LIMIT.LINES = 'F.LIMIT.LINES'
    F.LIMIT.LINES = ''
    CALL OPF(FN.LIMIT.LINES,F.LIMIT.LINES)
*
    FN.FOREX = 'F.FOREX'
    F.FOREX = ''
    CALL OPF(FN.FOREX,F.FOREX)
*
    PLOWEST.LIM.REF = PREF.NO
    R.LIMIT.PARAMETER = ""
    CALL CACHE.READ('F.LIMIT.PARAMETER',"SYSTEM",R.LIMIT.PARAMETER,"")
    DISPO.AMT.CUR = ''

    FN.LIMIT.REFERENCE = 'F.LIMIT.REFERENCE'
    F.LIMIT.REFERENCE = ''
    CALL OPF(FN.LIMIT.REFERENCE,F.LIMIT.REFERENCE)
    R.LIMIT.REFERENCE = '' ; YREAD.ERR ='' ; YREF.CHILD = ''
*
    YLIM.REF = FIELD(YLIM.KEY,'.',2)
    IF YLIM.REF[4] NE "0000" THEN
        YLIM.REF = YLIM.REF[4]
    END
    CALL F.READ(FN.LIMIT.REFERENCE,YLIM.REF,R.LIMIT.REFERENCE,F.LIMIT.REFERENCE,YREAD.ERR)
    YREF.CHILD = R.LIMIT.REFERENCE<LI.REF.REFERENCE.CHILD>
    SUPPRESS.RATE.REVAL = YREVAL.IND<2>
    LIM.REVAL = YREVAL.IND<3>
    YREVAL.IND = YREVAL.IND<1>
    COB.MODE = R.SPF.SYSTEM<SPF.OP.MODE> EQ "B"
*------------------------------------------------------common flag

    LIMIT.NETTING.IND = R.LIMIT.PARAMETER<LI.PAR.NET.OUTSTANDING>

*----------------------------------------------------------------------

    GOSUB CHECK.NETTING

*------------------------------------------------------Dimension matrices

    DIM MLIM.REC(LI.AUDIT.DATE.TIME)
    DIM MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.AVAIL)
    R.DISPO.TEXT = ''

*-----------------------------------------Define update mode ------------

***  Separate transaction reference and company mnemonic.
    IF INDEX(PTXN.REF.MNE,'|',1) THEN
        PTXN.REF = FIELD(PTXN.REF.MNE,'|',1)
        PCOMP.MNE = FIELD(PTXN.REF.MNE,'|',2)
    END ELSE
        PTXN.REF = PTXN.REF.MNE
        PCOMP.MNE = R.COMPANY(EB.COM.MNEMONIC)
    END

*-----------------------------------------Define update mode ------------

    IF PTXN.REF[1,2] <> "SA" THEN
        YFD.TOTAL = LI.TOTAL.OS
        YFD.CCY = LI.OS.CCY ; YFD.AMT = LI.OS.AMT
    END ELSE
        X = PTXN.AMT<1>
        IF PCALL.ID = "DEL" THEN
            X = -X
        END
        IF X > 0 THEN
            YFD.TOTAL = LI.SUB.ALLOC.TAKEN
            YFD.CCY = LI.S.AL.TKN.CCY ; YFD.AMT = LI.S.AL.TKN.AMT
        END ELSE
            YFD.TOTAL = LI.SUB.ALLOC.GIVEN
            YFD.CCY = LI.S.AL.GVN.CCY ; YFD.AMT = LI.S.AL.GVN.AMT
        END
    END

*----------------------------------------------------Initialise variables

    Y.CL.RISK.AVAIL = "" ; YTOTAL.DAILY = 0
    YCOUNT.TB = COUNT(MLIM.REC(LI.TIME.CODE),VM)+1
    DIFF.AMT = 0

*----------------------------------------------------------Convert dates
    IF PCALL.TIME <> "V" THEN
        IF LEN(PTXN.DATE) > 4 THEN
            YTODAY = TODAY[7,2]:"/":TODAY[5,2]:"/":TODAY[1,4]
            YTODAY = ICONV(YTODAY, "D4E")
            YTXN.DATE = PTXN.DATE[7,2]:"/":PTXN.DATE[5,2]:"/":PTXN.DATE[1,4]
            YTXN.DATE = ICONV(YTXN.DATE, "D4E")
            YTXN.DATE = YTXN.DATE - YTODAY
        END ELSE
            YTXN.DATE = PTXN.DATE
        END
        *--------------------------------------------------Find correct time band
        IF MLIM.REC(LI.TIME.CODE)<1,2> AND PTXN.REF[1,2] <> "SA" THEN
            LOCATE YTXN.DATE IN MLIM.REC(LI.TIME.CODE)<1,2> BY "AR" SETTING YTIME.IX ELSE
                IF YTIME.IX > YCOUNT.TB THEN
                    ETEXT = "NO.TIME.BAND":FM
                    GOSUB MODIFY.LIMIT.ETEXT
                    PRETURN.CODE = 15 ; GOSUB ERROR.ROUTINE
                    IF YEXIT.PROGRAM = "Y" THEN
                        RETURN          ;* end of pgm
                    END
                    YTIME.IX = YCOUNT.TB
                END
            END
        END ELSE
            YTIME.IX = 0
        END
    END ELSE
        YTIME.IX = 0
    END

*----------------------------------------------------Main processing loop
    YCFWD.REVAL = 0 ; YCFWD.TXN = 0
    UPD.RATE = R.LIMIT.PARAMETER<LI.PAR.UPDATE.RATE>
    FOR YAV = YCOUNT.TB TO 1 STEP-1
        PRETURN.CODE = 0 ; PMOVE.CCY = "" ; PMOVE.AMT = ""
        IF PCALL.TIME <> "V" THEN
            IF NOT(YTIME.IX) OR YTIME.IX = YAV THEN
                GOSUB NET.TXNS
                PMOVE.CCY = YDAYS.CCY ; PMOVE.AMT = YDAYS.AMOUNT.NEW
            END ELSE
                IF YAV = 1 THEN
                    PMOVE.CCY = YDAYS.CCY ; PMOVE.AMT = YDAYS.AMOUNT.NEW
                END
            END
        END
        PCCY.LIST = MLIM.REC(YFD.CCY)<1,YAV>
        PAMT.LIST = MLIM.REC(YFD.AMT)<1,YAV>
        PREVAL.TOTAL = 0 ; PTXN.TOTAL = 0 ; YAVAIL.AMT = ""
        IF YREVAL.IND = "Y" THEN

            * EN_10001552 - revaluation is done LIMIT.RATE.REVAL with the RATE
            * in the LIMIT.REF table, when the UPD.RATE field in LIMIT.PARAMETER
            * is set is YES.

            IF UPD.RATE = 'YES' AND YFD.TOTAL = LI.TOTAL.OS THEN
                GOSUB CALC.REVAL.RATE
            END ELSE
                PLIM.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
                CALL LIMIT.REVAL.OS (PLIM.CCY, PCCY.LIST, PAMT.LIST,
                PMOVE.CCY, PMOVE.AMT, PREVAL.TOTAL, PTXN.TOTAL)
                PLIM.CCY = PLIM.CCY
            END
            *
        END ELSE
            *---------------------------------------------------No online revaluation
            IF PCALL.TIME <> "V" AND PMOVE.CCY <> "" THEN
                PFROM.CCY = YDAYS.CCY<1,1,1>
                PTO.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
                PFROM.AMT = YDAYS.AMOUNT.NEW<1,1,1> ; PTO.AMT = ""
                IF PFROM.CCY = PTO.CCY THEN
                    PTO.AMT = PFROM.AMT
                END ELSE
                    CALL LIMIT.CURR.CONV (PFROM.CCY, PFROM.AMT, PTO.CCY,
                    PTO.AMT,PLOWEST.LIM.REF)
                END
                PTXN.TOTAL = MLIM.REC(YFD.TOTAL)<1,YAV> + PTO.AMT
                LOCATE YDAYS.CCY<1,1,1> IN PCCY.LIST<1,1,1> BY "AL" SETTING Y ELSE
                    PCCY.LIST = INSERT(PCCY.LIST,1,1,Y,YDAYS.CCY<1,1,1>)
                    PAMT.LIST = INSERT(PAMT.LIST,1,1,Y,0)
                END
                PAMT.LIST<1,1,Y> = PAMT.LIST<1,1,Y> + YDAYS.AMOUNT.NEW<1,1,1>
                IF NOT(PAMT.LIST<1,1,Y>) THEN
                    PCCY.LIST = DELETE(PCCY.LIST,1,1,Y)
                    PAMT.LIST = DELETE(PAMT.LIST,1,1,Y)
                END
                *
                IF YDAYS.CCY<1,1,2> <> "" THEN
                    PFROM.CCY = YDAYS.CCY<1,1,2>
                    PFROM.AMT = YDAYS.AMOUNT.NEW<1,1,2> ; PTO.AMT = ""
                    IF PFROM.CCY = PTO.CCY THEN
                        PTO.AMT = PFROM.AMT
                    END ELSE
                        CALL LIMIT.CURR.CONV (PFROM.CCY, PFROM.AMT, PTO.CCY,
                        PTO.AMT,PLOWEST.LIM.REF)
                    END
                    PTXN.TOTAL += PTO.AMT
                    LOCATE YDAYS.CCY<1,1,2> IN PCCY.LIST<1,1,1> BY "AL" SETTING Y ELSE
                        PCCY.LIST = INSERT(PCCY.LIST,1,1,Y,YDAYS.CCY<1,1,2>)
                        PAMT.LIST = INSERT(PAMT.LIST,1,1,Y,0)
                    END
                    PAMT.LIST<1,1,Y> = PAMT.LIST<1,1,Y> + YDAYS.AMOUNT.NEW<1,1,2>

                    *
                    IF NEW.NETTING AND PCALL.TIME <> "V" THEN
                        PTXN.TOTAL = YDAYS.AMOUNT.NEW
                        PCCY.LIST = YDAYS.CCY
                        PAMT.LIST = YDAYS.AMOUNT.NEW
                        MLIM.REC(LI.AMT.LAST.MOVED) = YDAYS.AMOUNT.NEW
                    END
                    *
                    IF NOT(PAMT.LIST<1,1,Y>) THEN
                        PCCY.LIST = DELETE(PCCY.LIST,1,1,Y)
                        PAMT.LIST = DELETE(PAMT.LIST,1,1,Y)
                    END
                END
                *
                *moved few lines before the above end stmt - CI_10011577
                *
            END ELSE
                PTXN.TOTAL = MLIM.REC(YFD.TOTAL)<1,YAV>
                IF NEW.NETTING AND  PCALL.TIME <> "V" THEN
                    PTXN.TOTAL = YDAYS.AMOUNT.NEW
                    PCCY.LIST = YDAYS.CCY
                    PAMT.LIST = YDAYS.AMOUNT.NEW
                    MLIM.REC(LI.AMT.LAST.MOVED) = YDAYS.AMOUNT.NEW
                END
            END
        END

        *---------------------------------------------------------Check available

        IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN
            YAVAIL.AMT = MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,YAV> + PTXN.TOTAL + MLIM.REC(LI.TOTAL.OS)<1,YAV> - MLIM.REC(YFD.TOTAL)<1,YAV> + YCFWD.TXN
            IF YAVAIL.AMT < 0 THEN
                IF MLIM.REC(LI.TIME.CODE)<1,YAV> THEN
                    ETEXT = "DAY.EXCESS":FM:MLIM.REC(LI.TIME.CODE)<1,YAV>:VM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM
                END ELSE
                    ETEXT = "EXCESS.ID":FM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM
                END
                GOSUB MODIFY.LIMIT.ETEXT ; PRETURN.CODE = 12
                MLIM.REC(LI.DATE.OF.EXCESS)<1,YAV> = TODAY
                DISPO.AMT.CUR = ABS(YAVAIL.AMT):FM:MLIM.REC(LI.LIMIT.CURRENCY)
                GOSUB ERROR.ROUTINE
                R.DISPO.TEXT = ''

                IF YEXIT.PROGRAM = "Y" THEN
                    RETURN    ;* end of pgm
                END
            END
            IF MLIM.REC(LI.TIME.CODE)<1,YAV> THEN
                IF YAV > 2 AND YAVAIL.AMT > 0 THEN
                    YCFWD.TXN = YAVAIL.AMT ; YAVAIL.AMT = ""
                END ELSE
                    YCFWD.TXN = 0
                END
            END
        END
        *
        *-----------------------------------------------------------Update record

        IF PTXN.TOTAL THEN
            MLIM.REC(YFD.TOTAL)<1,YAV> = PTXN.TOTAL
        END ELSE
            MLIM.REC(YFD.TOTAL)<1,YAV> = ""
        END
        IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN
            IF NOT(YAVAIL.AMT) AND (MLIM.REC(LI.TOTAL.OS)<1,YAV>) THEN
                YAVAIL.AMT = 0
            END
            MLIM.REC(LI.AVAIL.AMT)<1,YAV> = YAVAIL.AMT
        END

        IF NEW.NETTING AND PCALL.TIME <> "V" AND YDAYS.AMOUNT.NEW THEN
            MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> = YDAYS.AMOUNT.NEW
        END

        IF NOT(UPD.RATE = 'YES' AND YREVAL.IND = "Y") THEN
            MLIM.REC(YFD.CCY)<1,YAV> = PCCY.LIST
            MLIM.REC(YFD.AMT)<1,YAV> = PAMT.LIST
        END

        IF MLIM.REC(LI.TIME.CODE)<1,YAV> AND (YTIME.IX = YAV) AND (PTXN.AMT) AND (PCALL.TIME <> "B") AND (PCALL.TIME <> "V") THEN
            IF MLIM.REC(LI.DATE.LAST.MOVED)<1,YAV> <> TODAY THEN
                MLIM.REC(LI.DATE.LAST.MOVED)<1,YAV> = TODAY
                MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> = YTXN.EQUIV<1>
            END ELSE
                MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> = MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> + YTXN.EQUIV<1>
            END
        END

    NEXT YAV
*****************************************************************
*
    IF YREVAL.IND = "Y" THEN
        MLIM.REC(LI.DATE.LAST.REVAL) = TODAY
    END
*
***************************************************************
*
* CHECK ADDITIONAL.VAL, IF ADVISED OR INTERNAL
*
    ADDITIONAL.VAL = ''
    ADDITIONAL.VAL = R.LIMIT.PARAMETER<LI.PAR.ADDITIONAL.VAL>

    BEGIN CASE
        CASE ADDITIONAL.VAL EQ 'ADVISED'
            GOSUB CHECK.ADVISED.AMT
        CASE ADDITIONAL.VAL EQ 'INTERNAL'
            GOSUB CHECK.INTERNAL.AMT
        CASE ADDITIONAL.VAL EQ 'BOTH'
            GOSUB CHECK.ADVISED.AMT
            IF YEXIT.PROGRAM = "Y" THEN
                RETURN  ;* end of pgm
            END
            GOSUB CHECK.INTERNAL.AMT
    END CASE

* If override is set from any of the above additional validation then return
    IF YEXIT.PROGRAM = "Y" THEN
        RETURN      ;* end of pgm
    END

* CI_10011403* ReInitliaise YAVAIL.AMT as it does not update limit correctly
* for Product/subproduct Non revloving limits.
*
    IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN
        MLIM.REC(LI.AVAIL.AMT)<1,YAV> = MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,YAV> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,YAV> + MLIM.REC(LI.TOTAL.OS)<1,YAV>
    END

*------------------------------------No further action for Sub allocation

    IF PTXN.REF[1,2] = "SA" THEN
        RETURN      ;* end of pgm
    END

*--------------------------------------------------------Check clean risk

    IF MLIM.REC(LI.CLEAN.RISK) THEN
        Y.CL.RISK.AVAIL = MLIM.REC(LI.CLEAN.RISK) + YTOTAL.DAILY
        IF Y.CL.RISK.AVAIL < 0 THEN
            ETEXT = "CL.RISK.EXCESS":FM:MLIM.REC(LI.LIMIT.CURRENCY):VM:Y.CL.RISK.AVAIL    ;* put currency code before amount
            PRETURN.CODE = 14 ; GOSUB ERROR.ROUTINE
            IF YEXIT.PROGRAM = "Y" THEN
                RETURN        ;* end of pgm
            END
            LOCATE PTXN.DATE IN MLIM.REC(LI.DATE.CLRISK.EXC)<1,1> BY 'AR' SETTING X ELSE
                MLIM.REC(LI.DATE.CLRISK.EXC) = INSERT(MLIM.REC(LI.DATE.CLRISK.EXC),1,X,0,PTXN.DATE)
            END
        END ELSE
            LOCATE PTXN.DATE IN MLIM.REC(LI.DATE.CLRISK.EXC)<1,1> BY 'AR' SETTING X ELSE
                X = 0
            END
            IF X THEN
                MLIM.REC(LI.DATE.CLRISK.EXC) = DELETE(MLIM.REC(LI.DATE.CLRISK.EXC),1,X,0)
            END
        END
    END

*---------------------------------------------Update Daily OS record ----

    IF PCALL.TIME <> "V" THEN
        MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.USED) = YTOTAL.DAILY
        MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.AVAIL) = Y.CL.RISK.AVAIL
        YNO.OF.TXNS = COUNT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),VM)+1
        IF PCALL.ID = "VAL" THEN
            IF MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY) <> "" THEN
                YNO.OF.TXNS += 1
            END
            FOUND.TRANS = 0
            LOCATE PTXN.REF IN MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,1> SETTING TRANS.POS THEN
                GOSUB SEARCH.TRANS
            END

            IF NOT(FOUND.TRANS) THEN
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),1,YNO.OF.TXNS,0,PTXN.REF)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY),1,YNO.OF.TXNS,0,PCOMP.MNE)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY),1,YNO.OF.TXNS,0,PTXN.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT),1,YNO.OF.TXNS,0,PTXN.AMT<1>)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT),1,YNO.OF.TXNS,0,PTXN.FAMT<1>)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY),1,YNO.OF.TXNS,0,POTHER.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT),1,YNO.OF.TXNS,0,PTXN.AMT<2>)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT),1,YNO.OF.TXNS,0,PTXN.FAMT<2>)
            END
        END ELSE
            Y = 0 ; YORIG.AMOUNT = -PTXN.AMT<1>
            FOR X = 1 TO YNO.OF.TXNS
                IF (MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,X> = PTXN.REF) AND (MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY)<1,X> = PCOMP.MNE) THEN
                    IF (MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,X> = PTXN.CCY) AND (MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT)<1,X> = YORIG.AMOUNT<1>) THEN
                        IF (MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY)<1,X> = POTHER.CCY) AND (MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT)<1,X> = PTXN.FAMT<2>) THEN
                            * Percentage limit allocation revalues daily
                            * When 'DEL'ete PTXN.AMT obtained from LIMIT.TXNS Check other full amount
                            Y = X ; X = YNO.OF.TXNS + 1
                        END
                    END
                END
            NEXT X

            IF Y THEN
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT),1,Y,0)
                MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE) = DELETE(MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE),1,Y,0)
            END ELSE
                TEXT<1,1> = 'CONTRACT ':PTXN.REF
                TEXT<1,2> =' NOT FOUND IN LIMIT.DAILY.OS '
                TEXT<1,3> = 'WITH LIMIT KEY ':YLIM.KEY
                GOSUB FATAL.ERROR
            END
        END
        MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.AVAIL) = Y.CL.RISK.AVAIL
    END

    GOSUB CHECK.ALLOWED.AMT
    RETURN          ;* end of pgm
*
*************************************************************************
*
CHECK.ALLOWED.AMT:
******************
* Here we will verify whether the contract amount is greater than
* the allowed amount specified. If it is greater than that amount
* then we will display an override message.

* check only if ALLOWED.AMT is specified
    IF (MLIM.REC(LI.ONLINE.LIMIT) OR MLIM.REC(LI.INTERNAL.AMOUNT)) AND (MLIM.REC(LI.ALLOWED.CCY) AND MLIM.REC(LI.ALLOWED.AMT)) THEN
        Y.PTXN.CCY = PTXN.CCY
        IF NOT(PTXN.CCY) THEN
            Y.PTXN.CCY = RAISE(MLIM.REC(LI.ALLOWED.CCY)<1>)
        END

        Y.TOT.CCY = COUNT(Y.PTXN.CCY, FM) + 1
        FOR CNT = 1 TO Y.TOT.CCY
            LOCATE Y.PTXN.CCY<CNT> IN MLIM.REC(LI.ALLOWED.CCY)<1,1> SETTING ALCCY.POS THEN
                GOSUB ALLOWED.AMT
            END
        NEXT CNT
    END
    RETURN
*
*********************************************************************************
ALLOWED.AMT:
************

    LOCATE Y.PTXN.CCY<CNT> IN MLIM.REC(LI.OS.CCY)<1,1,1> SETTING OSCCY.POS THEN
        *check only if ALLOWED.AMT has a value.
        IF MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS> AND (ABS(MLIM.REC(LI.OS.AMT)<1,1,OSCCY.POS>) GT MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS>) THEN
            DIFF.AMT = ABS(MLIM.REC(LI.OS.AMT)<1,1,OSCCY.POS>) - MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS>
            ETEXT = "EXCEEDS.ALLOWED.AMOUNT":FM:Y.PTXN.CCY<CNT>:VM:DIFF.AMT:VM:YLIM.KEY
            PRETURN.CODE = 12
            GOSUB ERROR.ROUTINE
            IF YEXIT.PROGRAM EQ 'Y' THEN
                RETURN
            END
        END
    END
    RETURN
*************************************************************************
*
NET.TXNS:
*
* This routine will be used to find the adjustment required
* to the currency amounts held on the LIMIT file if this program
* is netting FX transactions.
*
*  INPUT   - PTXN.CCY
*            POTHER.CCY
*            PTXN.AMT
*
*  OUTPUT  - YDAYS.CCY
*            YDAYS.AMOUNT.NEW
*            YTOTAL.DAILY
*
    IF LIMIT.NETTING.IND = "N" OR PTXN.REF[1,2] = "SA" THEN
        *
        * Netting not in effect
        YDAYS.CCY = PTXN.CCY ; YDAYS.AMOUNT.NEW = PTXN.AMT<1>
    END ELSE
        IF NEW.NETTING AND PCALL.TIME <> "V" THEN
            GOSUB PROCESS.NETTING
        END ELSE
            YNO.OF.NETS = COUNT(MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY),VM) + (MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY) <> "")
            * Find match on currency codes.
            YMATCH = "N"
            FOR X = 1 TO YNO.OF.NETS
                IF (PTXN.CCY = MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1,X>) AND (POTHER.CCY = MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1,X>) THEN
                    YMATCH = "Y" ; YPOINT = X ; X = YNO.OF.NETS + 1
                END
                IF (PTXN.CCY = MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1,X>) AND (POTHER.CCY = MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1,X>) THEN
                    YMATCH = "A" ; YPOINT = X ; X = YNO.OF.NETS + 1
                END
            NEXT X
            * Store existing currency totals and update with txn details.
            IF YMATCH = "Y" THEN
                YOLD.AMOUNT.FROM = MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT>
                YOLD.AMOUNT.TO = MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT>
                MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT> = MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT> + PTXN.AMT<1>
            END
            IF YMATCH = "A" THEN
                YOLD.AMOUNT.FROM = MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT>
                YOLD.AMOUNT.TO = MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT>
                MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT> = MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT> + PTXN.AMT<1>
            END
            IF YMATCH = "N" THEN
                YOLD.AMOUNT.FROM = 0 ; YOLD.AMOUNT.TO = 0 ; X = YNO.OF.NETS + 1
                MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY),1,X,0,PTXN.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY),1,X,0,POTHER.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT),1,X,0,PTXN.AMT<1>)
                MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT),1,X,0,0)
                YPOINT = X
            END
            *
            * Find netted amounts to be updated.
            *
            YNO.OF.NET.CCY = COUNT(MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY),VM)
            IF MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY) <> "" THEN
                YNO.OF.NET.CCY += 1
            END
            LOCATE MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1,YPOINT> IN MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY)<1,1> SETTING YFROM.IX ELSE
                YNO.OF.NET.CCY += 1 ; YFROM.IX = YNO.OF.NET.CCY
                MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY),1,YFROM.IX,0,PTXN.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT),1,YFROM.IX,0,0)
            END
            LOCATE MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1,YPOINT> IN MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY)<1,1> SETTING YTO.IX ELSE
                YNO.OF.NET.CCY += 1 ; YTO.IX = YNO.OF.NET.CCY
                MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.NET.CCY),1,YTO.IX,0, POTHER.CCY)
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT) = INSERT(MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT),1,YTO.IX,0,0)
            END
            *
            * Store old netted totals.
            *
            YOLD.NET.AMOUNT.FROM = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX>
            YOLD.NET.AMOUNT.TO = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX>
            *
            * Reverse old netted totals
            *
            YLCY.EQUIV = ""
            CALL LIMIT.CURR.CONV (MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1,YPOINT>,
            YOLD.AMOUNT.FROM, MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1,YPOINT>,
            YLCY.EQUIV,PLOWEST.LIM.REF) ;* EN_10001552s/e
            IF YLCY.EQUIV < YOLD.AMOUNT.TO THEN
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> - YOLD.AMOUNT.FROM
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> + YOLD.AMOUNT.TO
            END ELSE
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> + YOLD.AMOUNT.FROM
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> - YOLD.AMOUNT.TO
            END
            *
            * Update new netted totals.
            *
            YLCY.EQUIV = ""
            CALL LIMIT.CURR.CONV (MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1,YPOINT>,
            MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT>,
            MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1,YPOINT>,
            YLCY.EQUIV,PLOWEST.LIM.REF) ;* EN_10001552s/e
            IF YLCY.EQUIV < MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT> THEN
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> + MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT>
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> - MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT>
            END ELSE
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> - MLIM.DAILY.OS(LI.DAILY.OS.FROM.AMOUNT)<1,YPOINT>
                MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> + MLIM.DAILY.OS(LI.DAILY.OS.TO.AMOUNT)<1,YPOINT>
            END
            *
            * Put movement amount in YDAYS.AMOUNT.NEW with appropriate currency
            * in YDAYS.CCY
            *
            YFROM.DIFF = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YFROM.IX> - YOLD.NET.AMOUNT.FROM
            YTO.DIFF = MLIM.DAILY.OS(LI.DAILY.OS.NET.AMOUNT)<1,YTO.IX> - YOLD.NET.AMOUNT.TO
            YDAYS.AMOUNT.NEW = YFROM.DIFF:SM:YTO.DIFF
            YDAYS.CCY = MLIM.DAILY.OS(LI.DAILY.OS.FROM.CURRENCY)<1, YPOINT>
            YDAYS.CCY = YDAYS.CCY:SM:MLIM.DAILY.OS(LI.DAILY.OS.TO.CURRENCY)<1, YPOINT>
        END
    END
*
* Calculate the total clean risk for the day.
*
    IF YREVAL.IND = "Y" AND NOT(LIM.REVAL) THEN
        YFROM.CCY = PTXN.CCY ; YTO.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
        YFROM.AMT = PTXN.FAMT<1> ; YTO.AMT = ""
        IF YFROM.CCY = YTO.CCY THEN
            YTO.AMT = YFROM.AMT
        END ELSE
            CALL LIMIT.CURR.CONV (YFROM.CCY, YFROM.AMT, YTO.CCY, YTO.AMT,PLOWEST.LIM.REF) ;* EN_10001552s/e
        END
        YTOTAL.DAILY = YTO.AMT
        YNO.OF.TXNS = COUNT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),VM) + (MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE) <> "")
        FOR YOCC = 1 TO YNO.OF.TXNS
            IF MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,YOCC> = MLIM.REC(LI.LIMIT.CURRENCY) THEN
                YLCY.EQUIV = MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,YOCC>
            END ELSE
                YLCY.EQUIV = ""
                CALL LIMIT.CURR.CONV (MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,YOCC>,
                MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,YOCC>,
                MLIM.REC(LI.LIMIT.CURRENCY), YLCY.EQUIV,PLOWEST.LIM.REF)
            END
            YTOTAL.DAILY += YLCY.EQUIV
        NEXT YOCC
    END ELSE
        YTOTAL.DAILY = MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.USED) + YTXN.FULL.EQUIV
    END
    RETURN
*
*************************************************************************
*
CHECK.ADVISED.AMT:
*-----------------
* IF ADVISED, THEN IF DEFINED THEN CHECK IT

    IF MLIM.REC(LI.ADVISED.AMOUNT)<1,1> <> '' THEN
        YAVAIL.AMT = MLIM.REC(LI.ADVISED.AMOUNT)<1,1> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,1> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,1> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,1> + PTXN.TOTAL + MLIM.REC(LI.TOTAL.OS)<1,1> - MLIM.REC(YFD.TOTAL)<1,1> + YCFWD.TXN
        IF YAVAIL.AMT < 0 THEN
            ETEXT = 'ADVISED.EXCESS':FM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM
            GOSUB MODIFY.LIMIT.ETEXT
            PRETURN.CODE = 12
            DISPO.AMT.CUR = YAVAIL.AMT:FM:MLIM.REC(LI.LIMIT.CURRENCY)
            GOSUB ERROR.ROUTINE
        END
    END
    RETURN
*
*************************************************************************
*
CHECK.INTERNAL.AMT:
*------------------
* IF INTERNAL, THEN CHECK IT AGAINST INTERNAL LIMIT

    IF MLIM.REC(LI.INTERNAL.AMOUNT)<1,1> <> '' THEN
        YAVAIL.AMT = MLIM.REC(LI.INTERNAL.AMOUNT)<1,1> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,1> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,1> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,1> + PTXN.TOTAL + MLIM.REC(LI.TOTAL.OS)<1,1> - MLIM.REC(YFD.TOTAL)<1,1> + YCFWD.TXN
        IF YAVAIL.AMT < 0 THEN
            ETEXT = "INTERNAL.EXCESS":FM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM
            GOSUB MODIFY.LIMIT.ETEXT
            PRETURN.CODE = 12
            GOSUB ERROR.ROUTINE
        END
    END
    RETURN
*
*************************************************************************
*
ERROR.ROUTINE:
*
    YEXIT.PROGRAM = "N"
    IF PTXN.AMT<1> > 0 THEN
        PRETURN.CODE = 0 ; RETURN
    END
*
    IF MLIM.REC(LI.CHECK.LIMIT)[1,1] = "N" THEN
        PRETURN.CODE = 0
        RETURN
    END

    IF PREF.NO[4,2] > 96 THEN
        PRETURN.CODE = 0 ; RETURN
    END
*
    IN.DETAILS = ETEXT
    R.DISPO.TEXT = ''
    CALL LI.ASSEMBLE.DISPO.MSG("","",DISPO.AMT.CUR,IN.DETAILS,YLIM.KEY,MAT MLIM.REC,R.DISPO.TEXT)
*
    IF PCALL.TIME = "U" OR PCALL.TIME = "B" THEN
        IF NOT(PCURR.NO) THEN
            R.NEW(V-9) = "" ; PCURR.NO = 1
        END
        * when curr.no = 0 then delete previous override lines
        TEXT = ETEXT
        CALL EB.BUILD.OVERRIDE.TEXT
        CALL TXT(TEXT) ; R.NEW(V-9)<1,PCURR.NO> = TEXT
        PCURR.NO += 1 ; PRETURN.CODE = 0 ; RETURN
    END
*
    IF PCALL.TIME = "E" THEN
        YEXIT.PROGRAM = "Y" ; RETURN
    END
*
    IF NOT(PCURR.NO) THEN
        CALL STORE.OVERRIDE (PCURR.NO)
    END
*
    IF R.DISPO.TEXT # '' THEN
        TEXT = R.DISPO.TEXT
    END ELSE
        TEXT = ETEXT
    END
*
    CALL STORE.OVERRIDE (PCURR.NO)
*
    IF TEXT = "NO" THEN
        YEXIT.PROGRAM = "Y"
    END ELSE
        PRETURN.CODE = 0
    END

*
    RETURN
*
*************************************************************************
*
MODIFY.LIMIT.ETEXT:
*
* Replace Product No. by LIMIT.MNEMONIC of LIMIT.REFERENCE record:
*
    YREF.KEY = FIELD(YLIM.KEY,".",2)
    YRETURN = "" ; YETEXT = ETEXT
*
    YRETURN = R.LIMIT.REFERENCE<LI.REF.LIMIT.MNEMONIC>
    ETEXT = YETEXT
*
    IF YRETURN THEN
        ETEXT := FIELD(YLIM.KEY,".",1):".":YREF.KEY[1,3]:YRETURN:".":FIELD(YLIM.KEY,".",3,99)
    END ELSE
        ETEXT := YLIM.KEY
    END
*
    RETURN
*
*************************************************************************
*
FATAL.ERROR:
*
    CALL.ARG = ''
    CALL.ARG<1> = 'LIMIT.CHECK.FX'      ;* Routine name
    CALL.ARG<2> = 'LI'        ;* Application
    CALL.ARG<3> = PTXN.REF    ;* Record Key
    CALL.ARG<4> = TEXT        ;* Message
    CALL.ARG<5> = ''          ;* Fix not required
    CALL.ARG<6> = '350'       ;* Default error code
    CALL FATAL.ERROR (CALL.ARG)
    RETURN
*
*
*************************************************************************
CALC.REVAL.RATE:
    IF SUPPRESS.RATE.REVAL THEN
        PTXN.TOTAL = MLIM.REC(YFD.TOTAL)<1,YAV>   ;* set the total OS from already revalued limit record
        RETURN      ;* No need to LIMIT.RATE.REVAL for this transaction
    END
    IF YAV = 1 THEN
        REVAL.ERR = ''
        CALL LIMIT.RATE.REVAL(YLIM.KEY,MAT MLIM.REC,PCCY.LIST,PAMT.LIST,PREVAL.TOTAL,PTXN.TOTAL,REVAL.ERR)
        IF REVAL.ERR THEN
            ETEXT = REVAL.ERR<1> ; PRETURN.CODE = REVAL.ERR<2>
            GOSUB ERROR.ROUTINE
            IF YEXIT.PROGRAM = "Y" THEN
                RETURN
            END
        END
    END
    RETURN

*************************************************************************
CHECK.NETTING:
*
* CR.LINE.ARR - contains all the limit references for a limit line.
* CR.ARR - contains only sub product limit references
* FX.ROUTINE - contains fx routines attached in limit.parameter
*
    CR.ARR = '' ; CR.LINE.ARR = '' ; NEW.NETTING = ''
    REF.IDS = '' ; REF.ID = '' ; FX.ROUTINE = ''
    PREF.NO = PREF.NO + 0
    YREF.ID = R.LIMIT.PARAMETER<LI.PAR.LIMIT.REFERENCE>
    YREF.ROUTINE = R.LIMIT.PARAMETER<LI.PAR.FX.ROUTINE>
*
*  NEW.NETTING is to set only when NETTING fld in LIMIT.PARAMETER
*  is set to 'Y' - BG_100003939
*
    IF LIMIT.NETTING.IND NE 'Y' THEN
        RETURN
    END
*
* Change in Logic -during REVALIATION- Read the Fx transaction , obtain the
* limit reference check if this reference is in Limit.Parameter,  if found
* set NEW.NETTING
*
    IF YREF.ID AND YREF.ROUTINE THEN

        IF COB.MODE AND NOT(NS.CONTRACT) THEN
            YRETURN = ''
            PTXN.REF = FIELD(PTXN.REF.MNE,'|',1)
            CALL F.READV(FN.FOREX,PTXN.REF,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX,ERR)
            YRETURN = FIELD(YRETURN,'.',1)
            TXN.LIM.REF = YRETURN + 0
        END ELSE
            TXN.LIM.REF = PREF.NO       ;* PREF.NO will be bottom most limit ref hit.
        END

        POS = ''
        IF LEN(TXN.LIM.REF) > 4 THEN
            TXN.LIM.REF = TXN.LIM.REF[4]
        END
        LOCATE TXN.LIM.REF IN YREF.ID<1,1> SETTING POS THEN
            IF YREF.ROUTINE<1,POS> THEN
                FX.ROUTINE = YREF.ROUTINE<1,POS>
                NEW.NETTING = 1
            END
        END

    END
*
* Set NEW.NETTING even if no ref exists but routine exists -
* Need to apply new netting for all references.
*
    IF NOT(YREF.ID) AND YREF.ROUTINE THEN
        FX.ROUTINE = YREF.ROUTINE
        NEW.NETTING = 1
        IF COB.MODE AND NOT(NS.CONTRACT) THEN
            PTXN.REF = FIELD(PTXN.REF.MNE,'|',1)
            CALL F.READV(FN.FOREX,PTXN.REF,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX,ERR)
            YRETURN = FIELD(YRETURN,'.',1)
            TXN.LIM.REF = YRETURN + 0
        END ELSE
            TXN.LIM.REF = PREF.NO
        END
    END
*
    RETURN
************************************************************************
PROCESS.NETTING:
*
    TXN.AMT = PTXN.FAMT<1>
    OTHER.AMT = PTXN.FAMT<2>
    LIM.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
    YDAYS.CCY = ''
    YOS.CCY = ''
    YOS.AMT = ''
    YDAYS.AMOUNT.NEW = ''
    NO.OF.LOOPS = ''
    FX.RT = ''
    TOT.YOS.AMT = ''
*
    CUS.NO = FIELD(YLIM.KEY,'.',1)
    SER.NO = FIELD(YLIM.KEY,'.',3)
    LI.REF = FIELD(YLIM.KEY,'.',2)      ;* removed the +0
    FX.LINE.ID = CUS.NO:'.':LI.REF:'.':SER.NO
*
    LIAB.NO = FIELD(YLIM.KEY,'.',4)
    IF LIAB.NO THEN
        FX.LINE.ID = FX.LINE.ID:'.':LIAB.NO
    END

    IF COB.MODE AND NOT(NS.CONTRACT) AND PREF.NO[2] = "00" AND YREF.CHILD # '' THEN
        PREF.NO = TXN.LIM.REF
    END

*
    CALL @FX.ROUTINE(PREF.NO,LIM.CCY,PTXN.DATE,PTXN.REF,PTXN.CCY,TXN.AMT,POTHER.CCY,OTHER.AMT,MAT MLIM.REC,MAT MLIM.DAILY.OS,PCALL.ID,YEXIT.PROGRAM,FX.LINE.ID,PRETURN.CODE,YREVAL.IND,YOS.CCY,YOS.AMT)
*
    TOT.YOS.AMT = YOS.AMT
    YDAYS.AMOUNT.NEW = TOT.YOS.AMT
    YDAYS.CCY = YOS.CCY
    RETURN
******************************************************************************************************
SEARCH.TRANS:
*=============
*
    REF.POS = TRANS.POS
* Update only for MM, during principal increase/decrease and maturity change date as well
* For other FX contracts LIMIT.DAILY.OS should be updated as each multivalue set, so no need to process
    IF PTXN.REF[1,2] NE 'MM' THEN
        RETURN
    END
*
    LOOP
        IF (PTXN.CCY EQ MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,REF.POS>) AND (PCOMP.MNE EQ MLIM.DAILY.OS(LI.DAILY.OS.TXN.REF.COMPANY)<1,REF.POS>) AND (PTXN.REF EQ MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,REF.POS>) THEN
            MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT)<1,REF.POS> =  MLIM.DAILY.OS(LI.DAILY.OS.TXN.AMOUNT)<1,REF.POS> + PTXN.AMT<1>
            MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,REF.POS> = MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,REF.POS> + PTXN.FAMT<1>
            IF PTXN.AMT<2> OR PTXN.FAMT<2> THEN
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY)<1,REF.POS> = POTHER.CCY
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT)<1,REF.POS> = MLIM.DAILY.OS(LI.DAILY.OS.OTHER.AMOUNT)<1,REF.POS> + PTXN.AMT<2>
                MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT)<1,REF.POS> = MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT)<1,REF.POS> +PTXN.FAMT<2>
            END
            FOUND.TRANS = 1
            REF.POS = YNO.OF.TXNS
        END
        REF.POS = REF.POS+1
    WHILE REF.POS LT YNO.OF.TXNS
    REPEAT
    RETURN
    END
