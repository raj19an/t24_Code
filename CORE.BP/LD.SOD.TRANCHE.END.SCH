*-----------------------------------------------------------------------------
* <Rating>80</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LD.SOD.TRANCHE.END.SCH(LD.ID)
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
*-----------------------------------------------------------------------------
* Modification History:
*
* 08/06/10 - Defect # 23423
*			 Task # 55634 
*            New job to process tranche end dates during split-month end.
*
* 16/11/10 - Defect 107737
*			 Task 108358
*            For commitment contracts, DEPARTMENT.CODE in RE.CONSOL.SPEC.ENTRY will be updated.
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_LD.SOD.TRANCHE.END.SCH.COMMON
    $INSERT I_F.LD.LOANS.AND.DEPOSITS
    $INSERT I_F.LMM.ACCOUNT.BALANCES
    $INSERT I_F.LD.TRANCHE.DETAILS
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_F.STMT.ENTRY
*-----------------------------------------------------------------------------

    GOSUB INITIALISE
    GOSUB MAIN.PROCESS
    RETURN

*** <region name= Initialise>
*** <desc>Initialise </desc>
INITIALISE:
*----------
    PROCESSDATE = FIELD(LD.ID,'-',1)
    LD.ID=FIELD(LD.ID,'-',2)

    DIM Y.LD.REC(LD.AUDIT.DATE.TIME)

    RETURN
*** </region>

*** <region name= Main process>
*** <desc>Main process </desc>
MAIN.PROCESS:
*------------
* Read all LD related files.
    GOSUB READ.LD.FILES

* Return if no live LD record or liab commitment
    IF NOT(LD.REC.FOUND) OR (Y.LD.REC(LD.CATEGORY) GE 21101 AND Y.LD.REC(LD.CATEGORY) LE 21105) THEN
        RETURN
    END

    YMAT.MARKER = ""
    YCURR.COUNT = DCOUNT(YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC>,VM)
    IF YLMM.ACC.BAL.REC<LD27.OUTS.FWD.PRINC,YCURR.COUNT> + 0 = 0 THEN
        IF YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,YCURR.COUNT> + 0 = 0 THEN
            IF YLMM.ACC.BAL.REC<LD27.OUTS.OD.PRINC,YCURR.COUNT> + 0 = 0 THEN
                IF YLMM.ACC.BAL.REC<LD27.OUTS.PRINC.NAB,YCURR.COUNT> + 0 = 0 THEN
                    YMAT.MARKER = LD.ID ;* Use for TXN code
                END
            END
        END
    END

    YYAMT = 0
    LIMIT.UPDATE.AMOUNT = 0
    IF Y.LD.REC(LD.L.C.U.CALC.BASE) AND Y.LD.REC(LD.REV.CONTINGENT) EQ 'DED' THEN
        TOT.TR = DCOUNT(LD.TR.REC<LD.TR.DET.TRANCHE.AMT>,VM)
        FOR TR.CNT = 1 TO TOT.TR
            IF LD.TR.REC<LD.TR.DET.DD.END.DATE,TR.CNT> EQ PROCESSDATE THEN
                NO.MVMT = DCOUNT(LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT>,SM)
                YYAMT = LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT,NO.MVMT>
                IF YYAMT THEN
                    IF NOT(YMAT.MARKER) THEN      ;* Don't update the ACCBAL twice for principal movements along with maturity.
                        LIMIT.UPDATE.AMOUNT += LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT,NO.MVMT>
* Update accbal
                        PRIN.COUNT = DCOUNT(YLMM.ACC.BAL.REC<LD27.TRANS.PRIN.AMT>,VM)
                        YLMM.ACC.BAL.REC<LD27.TRANS.PRIN.AMT,PRIN.COUNT+1> = LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT,NO.MVMT>
                        YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,PRIN.COUNT+1> = YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,PRIN.COUNT> + YYAMT
                        YLMM.ACC.BAL.REC<LD27.DATE.FROM,PRIN.COUNT+1> = TODAY
                        YLMM.ACC.BAL.REC<LD27.EFFECTIVE.DATE,PRIN.COUNT+1> = LD.TR.REC<LD.TR.DET.DD.END.DATE,TR.CNT>
* Update commitment available amount if the next tranche is not yet live
						IF Y.LD.REC(LD.D.D.START.DATE)<1,TR.CNT> LE TODAY  AND (NOT(Y.LD.REC(LD.D.D.START.DATE)<1,TR.CNT+1>) OR (Y.LD.REC(LD.D.D.START.DATE)<1,TR.CNT+1> AND Y.LD.REC(LD.D.D.START.DATE)<1,TR.CNT+1> GT TODAY)) THEN
                            Y.LD.REC(LD.COMMT.AVAIL.AMT) -= YYAMT
                        END
                    END

* Update LD.TRANCHE.DETAILS
                    LD.TR.REC<LD.TR.DET.AMT.MV.DATE,TR.CNT,NO.MVMT+1> =  LD.TR.REC<LD.TR.DET.DD.END.DATE,TR.CNT>
                    LD.TR.REC<LD.TR.DET.AMT.MOVEMT,TR.CNT,NO.MVMT+1> = LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT,NO.MVMT> * (-1)
                    LD.TR.REC<LD.TR.DET.TR.OUTS.AMT,TR.CNT,NO.MVMT+1> =  0
                    GOSUB WRITE.LD.FILES

* Update the limit amount
                    GOSUB UPDATE.LIMIT

* Raise the reversal of contingent entries
                    GOSUB RAISE.ACCOUNTING
                END
            END
        NEXT TR.CNT
    END

    RETURN
*** </region>

*** <region name= Read record>
*** <desc>Read LD commitment record </desc>
READ.LD.FILES:
*---------------
* Read commitment record

    LD.REC.FOUND = 1
    ERR= ''
    CALL F.MATREAD (FN.LN.LOANS.AND.DEPOSITS,LD.ID,MAT Y.LD.REC,LD.AUDIT.DATE.TIME,FV.LN.LOANS.AND.DEPOSITS,ERR)
    IF ERR THEN
        LD.REC.FOUND = 0
        RETURN
    END

* Read the account balances
    YKEY.BAL = LD.ID:'00' ; ERR = ''
    CALL F.READ(FN.LMM.ACCOUNT.BALANCES,YKEY.BAL,YLMM.ACC.BAL.REC,FV.LMM.ACCOUNT.BALANCES,ERR)

* Read tranche details
    LD.TR.REC = '' ; ERR = ''
    CALL F.READ(FN.TR.DET,LD.ID,LD.TR.REC,FV.TR.DET,ERR)

* Read the ECB record
    R.ECB = '' ; Y.ER = ''
    CALL F.READ(FN.EB.CONTRACT.BALANCES, LD.ID, R.ECB, F.EB.CONTRACT.BALANCES, Y.ER)
    CRF.KEY.OLD = R.ECB<ECB.CONSOL.KEY>
    RETURN
*** </region>

WRITE.LD.FILES:
*--------------
    CALL F.MATWRITE(FN.LN.LOANS.AND.DEPOSITS, LD.ID, MAT Y.LD.REC ,LD.AUDIT.DATE.TIME)
    CALL F.WRITE(FN.LMM.ACCOUNT.BALANCES, YKEY.BAL, YLMM.ACC.BAL.REC)
    CALL F.WRITE(FN.TR.DET, LD.ID, LD.TR.REC)
    RETURN

UPDATE.LIMIT:
*------------
    IF NOT(Y.LD.REC(LD.STA........Y.N) EQ 'YES') THEN
        IF LIMIT.UPDATE.AMOUNT THEN
            ERROR.CONDITION = ""
            OLD.LIM.AMT = ""
            LIM.AMT = LIMIT.UPDATE.AMOUNT
            MAT R.NEW  = MAT Y.LD.REC
            ID.NEW = LD.ID
            CALL LD.LIMITS(LIM.AMT, OLD.LIM.AMT, 'P', 1, ERROR.CONDITION)
        END
    END
    RETURN

RAISE.ACCOUNTING:
*----------------
    IF (Y.LD.REC(LD.STATUS) MATCHES "LIQ":VM:"MAT") AND NOT(R.ECB) THEN
        RETURN
    END
    IF YLMM.ACC.BAL.REC<LD27.DATE.FROM> = "" THEN
        RETURN
    END

* Get the asset type
    YYTYPE = "LIVECMT"

* Get the amount to raise contingent entry
    YCOUNT.AV = COUNT(YLMM.ACC.BAL.REC<LD27.DATE.FROM>,VM)+1
    YLMM.BAL.AMT = YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,YCOUNT.AV> + 0

    Y.BALANCE = '' ; Y.ER = ''
*--- For commitments CRF entries generated only at COB , so don't call when there is no consol key.
    IF CRF.KEY.OLD THEN
        CALL RE.EXTRACT.APP.INFO(LD.ID, YYTYPE, CRF.KEY.OLD, Y.BALANCE, '', '', '', '', '', Y.ER)
        Y.BALANCE = Y.BALANCE<1>        ;* Y.BALANCE<2> - Has local balance
    END
    YRE.LD.BAL.AMT = Y.BALANCE + 0
    YYAMT = YLMM.BAL.AMT - YRE.LD.BAL.AMT
    IF YYAMT = 0 THEN
        RETURN
    END

* Get transaction code
    GOSUB GET.SPL.ENT.TXN.CODE

*--   While initiation of commitment contract, store the exchange rate
*--   used in LMM.ACCOUNT.BALANCES file. For all further calculations, only this
*--   exchange rate is to be used.
    Y.CCY = Y.LD.REC(LD.CURRENCY)
    Y.CCY.MKT = Y.LD.REC(LD.CURRENCY.MARKET)

    IF YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,YCOUNT.AV> = 0 OR YLMM.ACC.BAL.REC<LD27.OUTS.CURR.PRINC,YCOUNT.AV> = "" THEN
        YEXCHANGE.RATE = YLMM.ACC.BAL.REC<LD27.CMMT.EXCH.RATE>
        CALL MIDDLE.RATE.CONV.CHECK(YYAMT, Y.CCY, YEXCHANGE.RATE, Y.CCY.MKT, YY.LCLAMT, "", "")
    END ELSE
        YY.LCLAMT = ""
        IF Y.CCY <> LCCY THEN
            YEXCHANGE.RATE = YLMM.ACC.BAL.REC<LD27.CMMT.EXCH.RATE>
            IF NOT(YEXCHANGE.RATE) THEN
                YEXCHANGE.RATE = ""
                CALL MIDDLE.RATE.CONV.CHECK(YYAMT,Y.CCY,YEXCHANGE.RATE,Y.CCY.MKT,YY.LCLAMT,"","")
                YLMM.ACC.BAL.REC<LD27.CMMT.EXCH.RATE> = YEXCHANGE.RATE
            END ELSE
*--            Use rate from LMM.ACCOUNT.BALANCES to calculate local ccy amt
                YEXCHANGE.RATE = YLMM.ACC.BAL.REC<LD27.CMMT.EXCH.RATE>
                CALL MIDDLE.RATE.CONV.CHECK(YYAMT,Y.CCY,YEXCHANGE.RATE,Y.CCY.MKT,YY.LCLAMT,"","")
            END
        END
    END

    CRF.MAT.DATE = ''
    CALL EB.DETERMINE.MAT.DATE(LD.ID[1,2],LD.ID, R.ECB, YYTYPE, CRF.MAT.DATE)
    CRF.MAT.DATE = CRF.MAT.DATE[1,8]
    IF CRF.MAT.DATE EQ '' THEN
        CRF.MAT.DATE = Y.LD.REC(LD.FIN.MAT.DATE)
    END
    GOSUB UPDATE.CONSOL.STORE

    RETURN

GET.SPL.ENT.TXN.CODE:
*--------------------
    IF YMAT.MARKER THEN
        ENT.TXN.CODE = "MAT"
        RETURN
    END

    IF YLMM.BAL.AMT < 0 THEN
        YLMM.BAL.AMT = YLMM.BAL.AMT * -1
    END
    IF YRE.LD.BAL.AMT < 0 THEN
        YRE.LD.BAL.AMT = YRE.LD.BAL.AMT * -1
    END

    IF YRE.LD.BAL.AMT = 0 THEN
        IF YLMM.BAL.AMT <> 0 THEN
            ENT.TXN.CODE = "CNW"
        END
    END ELSE
        IF YLMM.BAL.AMT > YRE.LD.BAL.AMT THEN
            ENT.TXN.CODE = "CIN"
        END ELSE
            ENT.TXN.CODE = "CRP"
        END
    END
    RETURN

UPDATE.CONSOL.STORE:
*-------------------
*--   Raise an accounting entry for the movement of principal of a
*--   commitment.

    YR.MULTI.STMT = ''
    CRF.REC = ""

    CRF.REC<AC.STE.SYSTEM.ID> = "LD"
    CRF.REC<AC.STE.DEALER.DESK> = Y.LD.REC(LD.DEALER.DESK)  ;* Get the dealer desk from LD
    CRF.REC<AC.STE.COMPANY.CODE> = ID.COMPANY     ;* Make sure it is update, MB needs it in INTERCO.ACCOUNTING
    CRF.REC<AC.STE.TRANS.REFERENCE> = LD.ID
    CRF.REC<AC.STE.OUR.REFERENCE> = LD.ID
    IF Y.LD.REC(LD.CURRENCY) EQ LCCY THEN
        CRF.REC<AC.STE.AMOUNT.LCY> = YYAMT
    END ELSE
        CRF.REC<AC.STE.AMOUNT.LCY> = YY.LCLAMT
        CRF.REC<AC.STE.AMOUNT.FCY> = YYAMT
        CRF.REC<AC.STE.EXCHANGE.RATE> = YEXCHANGE.RATE
    END
    CRF.REC<AC.STE.CRF.MAT.DATE> = CRF.MAT.DATE
    CRF.REC<AC.STE.CRF.TYPE> = YYTYPE
    CRF.REC<AC.STE.CURRENCY.MARKET> = Y.LD.REC(LD.CURRENCY.MARKET)
    CRF.REC<AC.STE.CURRENCY> = Y.LD.REC(LD.CURRENCY)
    CRF.REC<AC.STE.CRF.TXN.CODE> = ENT.TXN.CODE
    CRF.REC<AC.STE.PRODUCT.CATEGORY> = Y.LD.REC(LD.CATEGORY)
    CRF.REC<AC.STE.CUSTOMER.ID> = Y.LD.REC(LD.CUSTOMER.ID)
    CRF.REC<AC.STE.ACCOUNT.OFFICER> = Y.LD.REC(LD.MIS.ACCT.OFFICER)
    CRF.REC<AC.STE.DEPARTMENT.CODE> = Y.LD.REC(LD.DEPT.CODE)
    YR.MULTI.STMT = LOWER(CRF.REC)

    V = LD.AUDIT.DATE.TIME
    CALL EB.ACCOUNTING("LD", "SAO", YR.MULTI.STMT, "")
    RETURN

END
