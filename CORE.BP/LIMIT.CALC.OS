*-----------------------------------------------------------------------------
* <Rating>939</Rating>
*-----------------------------------------------------------------------------
* Version 17 25/05/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.1.0A released on 29/09/89
    SUBROUTINE LIMIT.CALC.OS
*-------------------------------------------------
*
* This subroutine will be used to calculate the
* Outstanding amount in effect as at a certain
* date. It is used in the standard enquiry system
* and therefore all the parameters required are
* passed in I_ENQUIRY.COMMON
*
* The fields used are as follows:-
*
* INPUT   ID              Id of the LIMIT record
*                         being processed.
*
*         R.RECORD        LIMIT record.
*
*         VC              Pointer to the current
*                         multi-value set being
*                         processed.
*
*         S               Pointer to the current
*                         sub-value set being
*                         processed.
*         O.DATA          Initially set to Total outstanding
*
*
* OUTPUT O.DATA           Revalued total os. including account balances
*
**************************************************
* Modification Log:
* =================
*
* 22/01/98 - GB9800042
*            Check fields ALLOW.NETTING when calculating working balance.
*
* 09/01/03 - EN_10001552
*          - The first parameter of LIMIT.REVAL.OS is enchanced to hold
*          - one more value(LIMIT.ID) to calculate LIMIT.OS amt during revaluation.
*
* 28/02/03 - BG_100003410
*          - When UPD.RATE in LIMIT.PARAMETER is set to YES, then
*          - TOTAL.OS needs to display the converted amt. This change
*          - is pertaining to the enchancement done in - EN_10001552.
* 21/02/05 - EN_10002427
*            T24 -Limit Checking in Available Funds
*            To use today's available balance if current balance checking
*            if credit check is against Available Balance otherwise
*            use Working Balance.
*
* 15/06/06 - EN_10002965
*            No longer passes VDATE.BAL.CHK to GET.WORKING.AVAIL.BAL as
*            the field has been removed.
*
* 03/08/06 - BG_100011815
*            Changes done to include an additional arguement for holding account
*
* 12/08/07 - CI_10050862 / REF: HD0711933
*            Fatal error in OPF during drilldown of Enq LIAB at LIMIT.SUMMARY enquiry
*
* 23/11/10 - T 110525 // D 91269
*            Changes done to call LIMIT.REVAL.OS when accounts are attached to limit
*            even though UPDATE.RATE field in the LIMIT.PARAMETER is set to 'YES'.
*
* 30/05/2011 - Task 21879
*			   Changes done for showing the correct outstanding amount when ALLOW.NETTING is
*			   set in ACCOUNT and LIMIT record
*
* 06/06/11 - ENHANCEMENT 182577 - Task 191523
*            Moving Balances from ACCOUNT to ECB
*            Moving Cashflow Management Fields to ECB
*
*-------------------------------------------------Insert statements-------------
    $INSERT I_COMMON
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_EQUATE
    $INSERT I_F.LIMIT
    $INSERT I_F.ACCOUNT
    $INSERT I_F.LIMIT.PARAMETER         ;* CI_100003410
*
* ----------------------------------------------------------------------
    DIM MLIM.REC(LI.AUDIT.DATE.TIME)
    MAT MLIM.REC = ""
    DIM MACC.REC(AC.AUDIT.DATE.TIME)
    MAT MACC.REC = ""
    R.LIMIT.PARAMETER = ""
    YERR = ""
    MATPARSE MLIM.REC FROM R.RECORD, FM
    PLIM.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
    CALL CACHE.READ('F.LIMIT.PARAMETER','SYSTEM',R.LIMIT.PARAMETER,YERR)
    YWORK.OS.CCY = MLIM.REC(LI.OS.CCY)<1,VC>
    YWORK.OS.AMT = MLIM.REC(LI.OS.AMT)<1,VC>
    YWORK.COMMITM.CCY = MLIM.REC(LI.COMMITM.CCY)<1,VC>
    YWORK.COMMITM.AMT = MLIM.REC(LI.COMMITM.AMT)<1,VC>
    IF YWORK.COMMITM.CCY<1,1,1> NE "" THEN
        YNO.OF.COMMITM = COUNT(YWORK.COMMITM.CCY<1,1>, SM) + 1
        FOR YX = 1 TO YNO.OF.COMMITM
            YCOMM.CCY = YWORK.COMMITM.CCY<1,1,YX>
            YCOMM.AMT = YWORK.COMMITM.AMT<1,1,YX>
            IF YCOMM.AMT <> "" THEN
                LOCATE YCOMM.CCY IN YWORK.OS.CCY<1,1,1> SETTING YCOMM.POINTER ELSE
                    YCOMM.POINTER = 0
                END
                IF YCOMM.POINTER <> 0 THEN
                    YWORK.OS.AMT<1,1,YCOMM.POINTER> = YWORK.OS.AMT<1,1,YCOMM.POINTER> + YCOMM.AMT
                END ELSE
                    YWORK.OS.CCY = INSERT(YWORK.OS.CCY,1,1,-1,YCOMM.CCY)
                    YWORK.OS.AMT = INSERT(YWORK.OS.AMT,1,1,-1,YCOMM.AMT)
                END
            END
        NEXT YX
    END
    YREVERSE.SIGN = 0 - 1
*-------------------------------------------------Get account balances
    PACC.TOTAL = 0
    PREVAL.TOTAL = 0
    PMOVE.CCY = ''
    PMOVE.AMT = ''
    IF MLIM.REC(LI.ACCOUNT) <> "" THEN
        YNO.OF.ACCOUNTS = COUNT(MLIM.REC(LI.ACCOUNT), VM) + 1
        YPREV.FILE = ""
        YWORK.ACC.CCY = ''
        YWORK.ACC.AMT = ''
        FOR X = 1 TO YNO.OF.ACCOUNTS
            YCOMP.MNE = MLIM.REC(LI.ACC.COMPANY)<1,X>
            CALL GET.ACCOUNT.COMPANY(YCOMP.MNE)
            Y.ACCOUNT.FILE = "F":YCOMP.MNE:".ACCOUNT"
            IF Y.ACCOUNT.FILE <> YPREV.FILE THEN
                F.ACCOUNT = ""
                YPREV.FILE = Y.ACCOUNT.FILE
                CALL OPF(Y.ACCOUNT.FILE, F.ACCOUNT)
            END
            YKEY = MLIM.REC(LI.ACCOUNT)<1,X>
            YERR = ""
            CALL F.MATREAD(Y.ACCOUNT.FILE, YKEY, MAT MACC.REC, AC.AUDIT.DATE.TIME, F.ACCOUNT, YERR)
            IF YERR <> "" THEN
                TEXT = "UNABLE TO READ ":Y.ACCOUNT.FILE:" ":YKEY
                GOTO FATAL.ERROR
            END
            YACC.CCY = MACC.REC(AC.CURRENCY)
            * EN_10002427 S
            YACC.AMT = 0
            *In GET.WORKING.AVAIL.BAL new argument added to pass acCashFlow fields
            CALL GET.WORKING.AVAIL.BAL('', YKEY, MAT MACC.REC, "", YACC.AMT,'')      ;* EN_10002965 S/E
            * EN_10002427 E

            IF YACC.AMT <> 0 THEN       ;* EN_10002427
                * GB9800042s
                IF YACC.AMT < 0 OR (MLIM.REC(LI.ALLOW.NETTING)[1,1] = "Y" AND MACC.REC(AC.ALLOW.NETTING)[1,1] = 'Y') THEN
                    * GB9800042e
                    LOCATE YACC.CCY IN YWORK.OS.CCY<1,1,1> SETTING YACC.POINTER ELSE
                        YACC.POINTER = 0
                    END
                    IF YACC.POINTER <> 0 THEN
                        YWORK.ACC.AMT<1,1,YACC.POINTER> = YWORK.ACC.AMT<1,1,YACC.POINTER> + YACC.AMT
                    END ELSE
                        YWORK.ACC.CCY = INSERT(YWORK.ACC.CCY,1,1,-1,YACC.CCY)
                        YWORK.ACC.AMT = INSERT(YWORK.ACC.AMT,1,1,-1,YACC.AMT)
                    END
                END
            END
        NEXT X

        CALL LIMIT.REVAL.OS(PLIM.CCY, YWORK.ACC.CCY, YWORK.ACC.AMT, PMOVE.CCY, PMOVE.AMT, PREVAL.TOTAL, PACC.TOTAL)

        IF PACC.TOTAL > 0 THEN
            PACC.TOTAL = 0
        END
    END
    PCCY.LIST = YWORK.OS.CCY
    PAMT.LIST = YWORK.OS.AMT

*EN_10001552 - removed the changes done for the stated pif.
    PTXN.TOTAL = 0
* BG_100003410s
    IF R.LIMIT.PARAMETER<LI.PAR.UPDATE.RATE> = 'YES' AND NOT(MLIM.REC(LI.ACCOUNT)) THEN
        CALL LIMIT.RATE.REVAL(ID, MAT MLIM.REC, PCCY.LIST, PAMT.LIST, PREVAL.TOTAL, PTXN.TOTAL, ER)
        PTXN.TOTAL = MLIM.REC(LI.TOTAL.OS)<1,VC>
    END ELSE        ;* BG_100003410e
        CALL LIMIT.REVAL.OS(PLIM.CCY, PCCY.LIST, PAMT.LIST, PMOVE.CCY, PMOVE.AMT, PREVAL.TOTAL, PTXN.TOTAL)
    END

    PTXN.TOTAL += PACC.TOTAL

    O.DATA = PTXN.TOTAL
    YREF = FIELD(ID,".",2,1)
    YCUST = FIELD(ID,".",4)
    BEGIN CASE
        CASE YREF[4,2] > "96"
            R.RECORD<LI.AVAIL.AMT,VC> = ""
            GOTO SET.ODATA
        CASE R.RECORD<LI.ONLINE.LIMIT,VC> NE ""
            NULL
        CASE R.RECORD<LI.SUB.ALLOC.TAKEN,VC> NE "" AND R.RECORD<LI.SUB.ALLOC.TAKEN,VC> NE "0"
            NULL
        CASE YCUST NE ""
            R.RECORD<LI.AVAIL.AMT,VC> = ""
            GOTO SET.ODATA
        CASE YREF[1,3] NE "000" AND YREF[4,4] EQ "0000"
            NULL
        CASE YREF[1,3] EQ "000" AND YREF[4,2] NE "00" AND YREF[6,2] EQ "00"
            NULL
        CASE OTHERWISE
            R.RECORD<LI.AVAIL.AMT,VC> = ""
            GOTO SET.ODATA
    END CASE
    R.RECORD<LI.AVAIL.AMT,VC> = R.RECORD<LI.ONLINE.LIMIT,VC> + R.RECORD<LI.SUB.ALLOC.TAKEN,VC> + R.RECORD<LI.SUB.ALLOC.GIVEN,VC> + PTXN.TOTAL
SET.ODATA:
*---------------------------------------------------------Divide by 1000
    O.DATA = O.DATA /1000
    RETURN
FATAL.ERROR:
    YSOURCE.ROUTINE = "LIMIT.CALC.OS"
    CALL FATAL.ERROR(YSOURCE.ROUTINE)
    RETURN
    END

