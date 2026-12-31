*-----------------------------------------------------------------------------
* <Rating>1399</Rating>
*-----------------------------------------------------------------------------
* Version 28 26/06/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 8.05.1 released on 03/02/88
    SUBROUTINE LIMIT.CHECK.MM (PREF.NO, PTXN.DATE, PTXN.REF, PTXN.CCY,
    PTXN.AMT, MAT MLIM.REC, PCURR.NO, PCALL.TIME, PCALL.ID,
    YEXIT.PROGRAM, YREVAL.IND, YTXN.EQUIV, YCOMMITM, YLIM.KEY,
    PRETURN.CODE)
*------------------------------------------------------------------------
* This module will be used to verify Money market type credit lines.
* Money market credit lines are different from other types of credit
* line in that they may have their committed amount split into time
* bands.
* The processing to ensure each of the time bands is up to date is
* carried out in the module LIMIT.RECALC.MM which is run every night
* as part of the end of day suite of programs and may also be called
* on-line, if the time codes are changed by maintenence processing.
*------------------------------------------------------------------------
*
* 20/07/93 - GB9301209
*            Check the CHECK.LIMIT flag rather than the LIMIT REF gt 96
*
*
* 25/10/96 - GB9601483
*            Translate GLOBAL limit reference MNEMONIC
*
*
* 16/02/99 - GB9900203
*            CHECK THE ADVISED AND INTERNAL LIMITS IN LIMIT.PARAMETER
*            AND OVERRIDE MESSAGES ACCORDINGLY.
*
* 15/11/99 - GB9901601
*            Replace hard coded override messages with key to
*            override message file
*
* 17/02/00 - GB0000224
*            Typo in override message
*
* 22/08/00 - GB0002043
*            Add extra dispo information for certain override messages
*            that are to be written to F.DISPO.ITEMS.
*
* 11/10/00 - GB0002584
*            Call EB.BUILD.OVERRIDE.TEXT to create full override message
*            ready for translation when store override is bypassed.
*
* 30/05/01 - GB0101563
*            The additional info required for dispo processing has not been
*            setup for override EXCESS.ID
* 06/08/01 - GLOBUS_EN_10000035
*            Dispo phase 4
*            Open the ACCOUNT file for access.
*            Add the $insert for CUSTOMER file.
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
* 14/02/02 - GLOBUS_BG_100000538
*            LIMIT.ID.PART2 incorrectly built for Dispo Overrides
*
* 19/02/02 - GLOBUS_BG_100000553
*            When the Limit record is changed, the overrides
*            for all the Allowed CCY need to be given, if
*            it exceeds the OS.CCY in the Limit record.
*
* 31/12/2002 - EN_10001552
*  Limit Updation at Different rates.
*  *********************************
*          - When the contract currency is different from that of the
*          - LIMIT's currency, then revaluation is required, which
*          - handled by calling LIMIT.RATE.REVAL.
*
*
* 05/02/03 - BG_100003394
*         Compilation error in jbase due to var ERROR.
*         Changed ERROR to REVAL.ERR & initialised.
*
* 02/08/07 - CI_1011403
*               Limit updation was not correct for Non revolving limits- Product/Subproduct limits
*
* 03/09/03 - GLOBUS_CI_10011874
*            Initialisation of V in R.NEW(V-9) to rectify COLLATERAL EOD PROBLEM.
*
* 03/11/03 - CI_10014281
*            "Exceeds ALLOWED.AMT " override should be raised only when
*             ALLOWED.AMT fld has amount specified which is exceeded by
*             the contract.
*
* 22/11/03 - CI_10015213
*            Fix for limit records without customer being created during
*            LD.END.OF.DAY on the first schedule day.
*
* 20/05/04 - CI_10019783
*            OVERRIDE message changed to OVERRIDE id.
*
* 17/09/04 - BG_100007206
*            Cache Read LIMIT.PARAMETER.
*
* 15/12/04 - EN_10002386
*            This Enhancement For Performance Imporvement. Remove
*            All DBR And Change To CACHE.READ. Remove Error Message Logic
*            From This Routine And Call A Routine LI.ASSEMBLE.DISPO.MSG.
*
* 17/08/05 - CI_10033557
*            Adjust MAXIMUM.SECURED amount to MAXIMUM.TOTAL.
*
* 28/08/05 - CI_10034033
*            Variable MLIM.REC(LI.TOTAL.OS) assigned properly.
*
* 07/05/08 - CI_10055212
*            When UPDATE.RATE is not set to YES the CCY and AMT fields
*            are updated.
*
* 24/04/09 - CI_10062394(CSS REF:HD0828213)
*            For reducing limit, since there is already a check to restrict ONLINE.LIMIT from going beyond 0
*            condition to check for non-zero value of ONLINE.LIMIT field can be removed to cater for full utilization.
*
* 06/10/09 - CI_10066627
*            Fix done by CI_10055212 does not allow the system to calculate OS.CCY
*            and OS.AMT fields online when revaluation is set. Now changes done to
*            update these fields online. On revaluation it is updated in LIMIT.RATE.REVAL
*            routine itself and no need to append again here.
*
*01/02/10 - Defect - 17113
*            Fields MAXIMUM.SECURED,MAXIMUM.UNSECURED are adjusted to MAXIMUM.TOTAL upon recalculation
*           for reducing limits.
*
* 27/05/10 - Enhancement 16211 / Task 50128
*            New option BOTH provided in LIMIT.PARAMETER for field ADDITIONAL.VAL, so
*            that whenever the transaction amount exceeds either internal or advised
*            amount system throws an override message.
*-------------------------------------------------------Insert statements
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.LIMIT
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_F.LIMIT.PARAMETER
    $INSERT I_F.MM.MONEY.MARKET
    $INSERT I_F.CUSTOMER      ;* GLOBUS_EN_10000035
*------------------------------------------------------Dimension matrices
    DIM MLIM.REC(LI.AUDIT.DATE.TIME)
    R.DISPO.TEXT = ''
    DISPO.AMT.CUR = ''

    LIMIT.PARAM.REC =''
    CALL CACHE.READ("F.LIMIT.PARAMETER", "SYSTEM", LIMIT.PARAM.REC, "")
*-----------------------------------------Define update mode ------------
*
    IF YCOMMITM = "Y" THEN
        YFD.TOTAL = LI.COMMT.AMT.AVAIL
        YFD.CCY = LI.COMMITM.CCY ; YFD.AMT = LI.COMMITM.AMT
    END ELSE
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
    END
*----------------------------------------------------Initialise variables
    YCOUNT.TB = COUNT(MLIM.REC(LI.TIME.CODE),VM)+1

* Open the ACCOUNT file
    CALL OPF("F.ACCOUNT",F.ACCOUNT)     ;* GLOBUS_EN_10000035
* 10000269 ++S++
    DIFF.AMT = 0
* 10000269 ++E++

*-----------------------------------------------------------Convert dates
    IF PCALL.TIME <> "V" AND PCALL.TIME <> "B" THEN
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
        BEGIN CASE
            CASE YCOMMITM = "Y" ; YTIME.IX = 0
            CASE PTXN.REF[1,2] = "SA" ; YTIME.IX = 0
            CASE NOT(MLIM.REC(LI.TIME.CODE)<1,2>) ; YTIME.IX = 0
            CASE OTHERWISE
                LOCATE YTXN.DATE IN MLIM.REC(LI.TIME.CODE)<1,2> BY "AR" SETTING YTIME.IX ELSE
                    IF YTIME.IX > YCOUNT.TB THEN
                        ETEXT = "NO.TIME.BAND":FM ; GOSUB MODIFY.LIMIT.ETEXT
                        PRETURN.CODE = 15 ; GOSUB ERROR.ROUTINE
                        IF YEXIT.PROGRAM = "Y" THEN
                            RETURN
                        END       ;* end of pgm
                        YTIME.IX = YCOUNT.TB
                    END
                END
        END CASE
    END ELSE
        YTIME.IX = 0
    END
*
*----------------------------------------------------Main processing loop
    YCFWD.REVAL = 0 ; YCFWD.TXN = 0
    UPD.RATE = LIMIT.PARAM.REC<LI.PAR.UPDATE.RATE>

    FOR YAV = YCOUNT.TB TO 1 STEP-1
        PRETURN.CODE = 0
        IF YTIME.IX = YAV OR NOT(MLIM.REC(LI.TIME.CODE)<1,YAV>) THEN
            PMOVE.CCY = PTXN.CCY ; PMOVE.AMT = PTXN.AMT<1>
        END ELSE
            PMOVE.CCY = "" ; PMOVE.AMT = ""
        END
        PCCY.LIST = MLIM.REC(YFD.CCY)<1,YAV>
        PAMT.LIST = MLIM.REC(YFD.AMT)<1,YAV>
        PREVAL.TOTAL = 0 ; PTXN.TOTAL = 0 ; YAVAIL.AMT = ""
        IF YREVAL.IND = "Y" THEN
            * EN_10001552s
            * Only when YFD.TOTAL = LI.TOTAL.OS, then revaluation is done calling
            * LIMIT.RATE.REVAL based on UPD.RATE field in LIMIT.PARAMETER.
            *
            IF UPD.RATE = 'YES' AND YFD.TOTAL = LI.TOTAL.OS THEN
                GOSUB CALC.REVAL.RATE
            END ELSE          ;*EN_10001552e
                PLIM.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
                CALL LIMIT.REVAL.OS (PLIM.CCY, PCCY.LIST, PAMT.LIST,PMOVE.CCY, PMOVE.AMT, PREVAL.TOTAL, PTXN.TOTAL)
                *
            END
        END ELSE
            *---------------------------------------------------No online revaluation
            IF PCALL.TIME <> "V" AND PCALL.TIME <> "B" AND PMOVE.CCY <> "" THEN
                PTXN.TOTAL = MLIM.REC(YFD.TOTAL)<1,YAV> + YTXN.EQUIV
                LOCATE PMOVE.CCY IN PCCY.LIST<1,1,1> BY "AL" SETTING Y ELSE
                    PCCY.LIST = INSERT(PCCY.LIST,1,1,Y,PMOVE.CCY)
                    PAMT.LIST = INSERT(PAMT.LIST,1,1,Y,0)
                END
                PAMT.LIST<1,1,Y> = PAMT.LIST<1,1,Y> + PMOVE.AMT
                IF NOT(PAMT.LIST<1,1,Y>) THEN
                    PCCY.LIST = DELETE(PCCY.LIST,1,1,Y)
                    PAMT.LIST = DELETE(PAMT.LIST,1,1,Y)
                END
            END ELSE
                PTXN.TOTAL = MLIM.REC(YFD.TOTAL)<1,YAV>
            END
        END
        *---------------------------------------------------------Check available
        IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN
            YAVAIL.AMT = MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,YAV> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,YAV> + PTXN.TOTAL + MLIM.REC(LI.TOTAL.OS)<1,YAV> - MLIM.REC(YFD.TOTAL)<1,YAV> + YCFWD.TXN
            IF YAVAIL.AMT < 0 THEN
                IF MLIM.REC(LI.TIME.CODE)<1,YAV> THEN
                    ETEXT = "DAY.EXCESS":FM:MLIM.REC(LI.TIME.CODE)<1,YAV>:VM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM ; GOSUB MODIFY.LIMIT.ETEXT
                END ELSE
                    ETEXT = "EXCESS.ID":FM:MLIM.REC(LI.LIMIT.CURRENCY):VM:YAVAIL.AMT:VM ; GOSUB MODIFY.LIMIT.ETEXT
                END
                PRETURN.CODE = 12
                MLIM.REC(LI.DATE.OF.EXCESS)<1,YAV> = TODAY
                DISPO.AMT.CUR = ABS(YAVAIL.AMT):FM:MLIM.REC(LI.LIMIT.CURRENCY)
                GOSUB ERROR.ROUTINE
                R.DISPO.TEXT = ''       ;* GB0101563/E

                IF YEXIT.PROGRAM = "Y" THEN
                    RETURN
                END ;* end of pgm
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
        *
        *-----------------------------------------------------------Update record
        *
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

        IF NOT(UPD.RATE = 'YES' AND YREVAL.IND = "Y") THEN
            MLIM.REC(YFD.CCY)<1,YAV> = PCCY.LIST
            MLIM.REC(YFD.AMT)<1,YAV> = PAMT.LIST
        END

        IF MLIM.REC(LI.TIME.CODE)<1,YAV> AND (YTIME.IX = YAV) AND (PTXN.AMT) THEN
            IF (PCALL.TIME <> "V") AND (PCALL.TIME <> "B") THEN
                IF MLIM.REC(LI.DATE.LAST.MOVED)<1,YAV> <> TODAY THEN
                    MLIM.REC(LI.DATE.LAST.MOVED)<1,YAV> = TODAY
                    MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> = YTXN.EQUIV<1>
                END ELSE
                    MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> = MLIM.REC(LI.AMT.LAST.MOVED)<1,YAV> + YTXN.EQUIV<1>
                END
            END
        END
        *
    NEXT YAV
*
*
    IF YREVAL.IND = "Y" THEN
        MLIM.REC(LI.DATE.LAST.REVAL) = TODAY
    END
*
*------------------------------------No further action for Sub allocation
*
******************************************************
*
*
* CHECK ADDITIONAL.VAL, IF ADVISED OR INTERNAL
*
    ADDITIONAL.VAL = LIMIT.PARAM.REC<LI.PAR.ADDITIONAL.VAL>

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
*
*****************************************************
*
    IF PTXN.REF[1,2] = "SA" OR YCOMMITM = "Y" OR YCOMMITM = "N" THEN
        RETURN      ;* end of pgm
    END
*
*------------------------------------- Reducing online limit by repayment
*
    IF PCALL.TIME <> "V" AND PCALL.TIME <> "B" THEN
        GOSUB REDUCING.LIMIT
        *
        * Inrespective of reducing or non reducong limit , adjust the MAXIMUN.SECURED , MAXIMUM.UNSECURED
        * and OTHER.SECURED amounts if it exceeds MAXIMUM.TOTAL.
        *
        SEC.COUNT = DCOUNT(MLIM.REC(LI.MAXIMUM.SECURED),VM)
        SECURE.CHANGE = 0

        FOR CNT1 = 1 TO SEC.COUNT
            IF MLIM.REC(LI.MAXIMUM.SECURED)<1,CNT1> GT MLIM.REC(LI.MAXIMUM.TOTAL) THEN
                MLIM.REC(LI.MAXIMUM.SECURED)<1,CNT1> = MLIM.REC(LI.MAXIMUM.TOTAL)
                SECURE.CHANGE = 1
            END
        NEXT CNT1

        IF MLIM.REC(LI.MAXIMUM.UNSECURED) AND (MLIM.REC(LI.MAXIMUM.UNSECURED) GT MLIM.REC(LI.MAXIMUM.TOTAL)) THEN
            MLIM.REC(LI.MAXIMUM.UNSECURED) = MLIM.REC(LI.MAXIMUM.TOTAL)
            SECURE.CHANGE = 1
        END

        IF MLIM.REC(LI.OTHER.SECURED) AND SECURE.CHANGE THEN
            OTHER.SECURED = ""
            OTHER.SECURED = MLIM.REC(LI.MAXIMUM.TOTAL) - SUM(MLIM.REC(LI.MAXIMUM.SECURED)) - MLIM.REC(LI.MAXIMUM.UNSECURED)
            IF OTHER.SECURED GT 0 THEN
                CALL SC.FORMAT.CCY.AMT(MLIM.REC(LI.LIMIT.CURRENCY),OTHER.SECURED)
                MLIM.REC(LI.OTHER.SECURED)=OTHER.SECURED
            END ELSE
                MLIM.REC(LI.OTHER.SECURED)=0
            END
        END

    END
*
* AVAIL.MAT has to be reset for Product/Sub product limits- CI_10011403

    IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN          ;* CI_10011403 S
        MLIM.REC(LI.AVAIL.AMT)<1,YAV> = MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,YAV> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,YAV> + MLIM.REC(LI.TOTAL.OS)<1,YAV>
    END

*

* 10000269 ++S++
    GOSUB CHECK.ALLOWED.AMT
* 10000269 ++E++
    RETURN          ;* end of pgm
*
************************************************************************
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

    IF MLIM.REC(LI.INTERNAL.AMOUNT)<1,1> <> "" THEN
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
REDUCING.LIMIT:
*==============
    IF (MLIM.REC(LI.REDUCING.LIMIT) = "Y") AND NOT(MLIM.REC(LI.FX.OR.TIME.BAND) MATCHES "DP":VM:"IN") THEN
        X = PTXN.AMT<1>
        IF PCALL.ID = "DEL" THEN
            X = -X
        END
        IF X > 0 THEN
            MLIM.REC(LI.ONLINE.LIMIT)<1,1> = MLIM.REC(LI.ONLINE.LIMIT)<1,1> - YTXN.EQUIV<1>
            MLIM.REC(LI.MAXIMUM.TOTAL)<1,1> = MLIM.REC(LI.MAXIMUM.TOTAL)<1,1> - YTXN.EQUIV<1>
            IF MLIM.REC(LI.ONLINE.LIMIT)<1,1> < 0 THEN
                MLIM.REC(LI.ONLINE.LIMIT)<1,1> = 0
                MLIM.REC(LI.MAXIMUM.TOTAL)<1,1> = 0
            END
        END
    END
    RETURN
*************************************************************************
*
* 10000269 ++S++
CHECK.ALLOWED.AMT:
******************
* Here we will verify whether the contract amount is greater than
* the allowed amount specified. If it is greater than that amount
* then we will display an override message.
    IF MLIM.REC(LI.ONLINE.LIMIT) OR MLIM.REC(LI.INTERNAL.AMOUNT) THEN
        IF MLIM.REC(LI.ALLOWED.CCY) AND MLIM.REC(LI.ALLOWED.AMT)  THEN          ;* CI_10014281 S/E - check only if ALLOWED.AMT is also specified.

            *- BG_100000553 S
            Y.PTXN.CCY = PTXN.CCY
            IF NOT(PTXN.CCY) THEN
                Y.PTXN.CCY = RAISE(MLIM.REC(LI.ALLOWED.CCY)<1>)
            END

            Y.TOT.CCY = COUNT(Y.PTXN.CCY, FM) + 1

            FOR CNT = 1 TO Y.TOT.CCY
                LOCATE Y.PTXN.CCY<CNT> IN MLIM.REC(LI.ALLOWED.CCY)<1,1> SETTING ALCCY.POS THEN
                    GOSUB ALLOWED.AMT
                END
            NEXT CNT          ;*BG_100000553 S & E
        END
    END
    RETURN
* 10000269 ++E++
*
*************************************************************************
ALLOWED.AMT:
*===========
    LOCATE Y.PTXN.CCY<CNT> IN MLIM.REC(LI.OS.CCY)<1,1,1> SETTING OSCCY.POS THEN

        IF MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS> AND (ABS(MLIM.REC(LI.OS.AMT)<1,1,OSCCY.POS>) GT MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS>) THEN          ;* CI_10014281 S/E - check only if ALLOWED.AMT has a value
            DIFF.AMT = ABS(MLIM.REC(LI.OS.AMT)<1,1,OSCCY.POS>) - MLIM.REC(LI.ALLOWED.AMT)<1,ALCCY.POS>
            ETEXT = "EXCEEDS.ALLOWED.AMOUNT":FM:Y.PTXN.CCY<CNT>:VM:DIFF.AMT:VM:YLIM.KEY   ;* CI_10019783 - S/E
            PRETURN.CODE = 12
            GOSUB ERROR.ROUTINE
            IF YEXIT.PROGRAM EQ 'Y' THEN
                RETURN
            END
        END
    END   ;* CI_10014281 S/E
    RETURN
*************************************************************************
*
ERROR.ROUTINE:
*
    YEXIT.PROGRAM = "N"
    IF PTXN.AMT<1> > 0 THEN
        PRETURN.CODE = 0
        RETURN
    END
*
    IF MLIM.REC(LI.CHECK.LIMIT)[1,1] = "N" THEN
        PRETURN.CODE = 0
        RETURN
    END
*
    IF MLIM.REC(LI.CHECK.LIMIT)[1,1] = "N" THEN
        PRETURN.CODE = 0
        RETURN
    END
    IN.DETAILS = ETEXT        ;* Basic message
    R.DISPO.TEXT = ''         ;* Additional Dispo Stuff
    CALL LI.ASSEMBLE.DISPO.MSG("", "", DISPO.AMT.CUR, IN.DETAILS, YLIM.KEY, MAT MLIM.REC, R.DISPO.TEXT)

    IF PCALL.TIME = "U" OR PCALL.TIME = "B" THEN

        * GLOBUS_CI_10011874
        * Initialisation of V in R.NEW(V-9) to rectify COLLATERAL EOD PROBLEM.

        *               V  = R.NEW(MM.AUDIT.DATE.TIME)   ; * commented this line for pif CI_10015213
        * CI_10015213 - b'cos of this V is reset , R.NEW becomes ''  (originally R.NEW
        * holds the LD contract, ie V = LD.AUDIT.DATE.TIME previously )during the LD.END.OF.DAY
        * As R.NEW(1) is null , PCUST.NO becomes null , due to this limit records  wthout customer
        * (ex: .0002010.01) are created.
        *

        IF NOT(PCURR.NO) THEN
            R.NEW(V-9) = ""
            PCURR.NO = 1
        END
        * when curr.no = 0 then delete previous override lines
        TEXT = ETEXT
        CALL EB.BUILD.OVERRIDE.TEXT
        CALL TXT(TEXT) ; R.NEW(V-9)<1,PCURR.NO> = TEXT
        PCURR.NO += 1 ; PRETURN.CODE = 0 ; RETURN
    END
*
    IF PCALL.TIME = "E" THEN
        YEXIT.PROGRAM = "Y"
        RETURN
    END
*
    IF NOT(PCURR.NO) THEN
        CALL STORE.OVERRIDE(PCURR.NO)
    END
    IF R.DISPO.TEXT # '' THEN
        TEXT = R.DISPO.TEXT
        R.DISPO.TEXT = ''
    END ELSE
        TEXT = ETEXT
    END
    CALL STORE.OVERRIDE (PCURR.NO)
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
    YREF.KEY = FIELD(YLIM.KEY,".",2)
    IF YREF.KEY[4] NE "0000" THEN
        YFIL.KEY = YREF.KEY[4]
    END ELSE
        YFIL.KEY = YREF.KEY
    END
    YRETURN = "" ; YETEXT = ETEXT
    LIM.REF.REC = ''
    CALL CACHE.READ("F.LIMIT.REFERENCE", YFIL.KEY+0, LIM.REF.REC, '')
    YRETURN = LIM.REF.REC<LI.REF.LIMIT.MNEMONIC>
    ETEXT = YETEXT
    IF YRETURN THEN
        ETEXT := FIELD(YLIM.KEY,".",1):".":YREF.KEY[1,3]:YRETURN:".":FIELD(YLIM.KEY,".",3,99)
    END ELSE
        ETEXT := YLIM.KEY
    END
    RETURN
*
*************************************************************************
*EN_10001552s
CALC.REVAL.RATE:
*
    IF YAV = 1 THEN
        REVAL.ERR = ''        ;* BG_100003394 S
        CALL LIMIT.RATE.REVAL(YLIM.KEY,MAT MLIM.REC,PCCY.LIST,PAMT.LIST,PREVAL.TOTAL,PTXN.TOTAL,REVAL.ERR)
        IF REVAL.ERR THEN
            ETEXT = REVAL.ERR<1> ; PRETURN.CODE = REVAL.ERR<2>        ;* BG_100003394 E
            GOSUB ERROR.ROUTINE
            IF YEXIT.PROGRAM = "Y" THEN
                RETURN
            END
        END
    END
    RETURN          ;*EN_10001552e
*************************************************************************
    END
