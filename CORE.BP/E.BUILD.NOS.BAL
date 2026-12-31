*-----------------------------------------------------------------------------
* <Rating>241</Rating>
*-----------------------------------------------------------------------------
* Version 10 29/09/00  GLOBUS Release No. 200508 30/06/05
*
*************************************************************************
*
    SUBROUTINE E.BUILD.NOS.BAL
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CURRENCY
    $INSERT I_F.ENQUIRY
    $INSERT I_AccountService_AvailableBalanceDetails
    $INSERT I_AccountService_WorkingBalance
*
*************************************************************************
*
* This routine is called by the enquiry 'NOSTRO.POS' which displays
* the nostro balances for the next five working days.
*
* The routine will calculate the next five working days based on the
* current account currency passed in R.RECORD and determine the
* balance for each day by analysing the value dated balance fields on
* the account record.
*
* The results will be passed back in the O.DATA string as :-
*
*  R.RECORD         =   Account record - from correct company
*  O.DATA<1,1>      =   VAL.DATE:SM:VAL.DATE:SM:... (5)
*  O.DATA<1,2>      =   BALANCE:SM:BALANCE:SM:... (5)
*
* PIF GB9301840; Added Country code to call to CDT.
*
* 06/06/94 - GB9400733
*            If the account number (O.DATA) has '*LOCAL' appended
*            to it then the region code passed to CDT should be
*            that of the local currency.
*
* 11/02/97 - GB9700152
*            Look for LONG.POS.SIGN in the enquiry to set the sign to the
*            opposite if set to PLUS
*
* 28/09/98 - GB9801153
*            Do not read R.RECORD as the enquiry does this , convert to EUR
*            if required
* 31/08/04 - EN_10002239
*            Removal of Cash flow process, use Available balance instead.
* 17/09/10 - Task - 88199
*            If TODAY is working day in company Holiday table and Holiday in Currency
*            Hloiday table then system should not displays Nostro balance for Holiday.
*
* 23/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
* 06/06/11 - ENHANCEMENT 182577 /Task 191523
*		     Moving Balances from ACCOUNT to ECB
*    		 Moving Cashflow Management Fields to ECB
*
*************************************************************************
*
    LOC.FLAG = ''
    IF O.DATA[6] = '*LOCAL' THEN
        LENGTH.OF.O.DATA = LEN(O.DATA)
        O.DATA = O.DATA[1,(LENGTH.OF.O.DATA - 6)]
        LOC.FLAG = 1
        LCCY.CODE = LCCY[1,2]
    END
*
    MULT.SIGN = 1                      ; * CHnage the sign of the balances
    LOCATE "LONG.POS.SIGN" IN ENQ.SELECTION<2,1> SETTING LP.POS THEN
        IF ENQ.SELECTION<4,LP.POS> = "PLUS" THEN
            MULT.SIGN = -1
        END
    END
*
    CONV.NCU = ''                      ; * Set if merging EU amounts
    LOCATE "MERGE.NCU" IN ENQ.SELECTION<2,1> SETTING EU.POS THEN
        IF ENQ.SELECTION<4,EU.POS>[1,1] = 'Y' THEN
            CONV.NCU = 1
        END
    END
*
    IF R.ENQ<ENQ.FILE.NAME>['$',1,1] NE 'ACCOUNT' THEN     ; * If we don't select the account file
        F.ACCOUNT = ""
        CALL OPF("F.ACCOUNT", F.ACCOUNT)
        *
        * Read account from correct company.
        *
        CALL F.READ("F.ACCOUNT",O.DATA,R.RECORD,F.ACCOUNT,"")
        * ACCOUNT SERVICE FOR CASH POOL
        AC.AVAIL.BAL.DET=''
        CALL AccountService.getAvailableBalanceDetails(O.DATA,AC.AVAIL.BAL.DET,RESPONSE)
    END
*

* EN_10002239 S
* Remove CASH.FLOW process, use Available Balance instead

*
*get balance using service routine.
    accountKey = O.DATA
    response.Details = ''
    workingBal = ''
    CALL AccountService.getWorkingBalance(accountKey, workingBal, response.Details)

    C.DATE = TODAY
    C.BAL = workingBal<Balance.workingBal>
    V.DATE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableDate>         ; * EN_10002329
* EN_10002329 S
* Remove Cash flow process, use available bal and mvmts instead
* Since Nostro is not updated by unauthorised transactions, then only
* authorised movements are considered
    D.MOV = AC.AVAIL.BAL.DET<AvailableBalanceDetails.avAuthDbMvmt>         ; * EN_10002329
    C.MOV = AC.AVAIL.BAL.DET<AvailableBalanceDetails.avAuthCrMvmt>        ; * EN_10002329
    V.BAL = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableBal>           ; * EN_10002329
    CCY = R.RECORD<AC.CURRENCY>
    READ CCY.REC FROM F.CURRENCY, CCY ELSE CCY.REC = ''
        FIX.CCY = CCY.REC<EB.CUR.FIXED.CCY>
        FIX.RATE = CCY.REC<EB.CUR.FIXED.RATE>
        COUNTRY.CODE = R.RECORD<AC.CURRENCY>[1,2]
        IF LOC.FLAG THEN
            REGION.CODE = LCCY.CODE:'00'
        END ELSE
            REGION.CODE = COUNTRY.CODE:'00'

            TEMP.DATE = C.DATE
            CALL CDT(REGION.CODE,TEMP.DATE,'+1W')
            NEXT.DATE = TEMP.DATE
            CALL CDT(REGION.CODE,TEMP.DATE,'-1W')
            IF C.DATE NE TEMP.DATE THEN
                C.DATE = NEXT.DATE
            END

        END
        V$DIV = 1000
        O.DATA = ''

        IF NOT(C.BAL) THEN C.BAL = 0
        IF FIX.CCY AND CONV.NCU THEN
            GOSUB CONVERT.AMOUNT            ; * Convert to Euro
        END
        FOR I = 1 TO 5
            LOCATE C.DATE IN V.DATE<1,1> BY 'AL' SETTING POS THEN
                C.BAL = V.BAL<1,POS>
                IF FIX.CCY AND CONV.NCU THEN
                    GOSUB CONVERT.AMOUNT      ; * Convert to Euro
                END
            END ELSE
                BEGIN CASE
                    CASE V.DATE EQ ''
                        NULL
                    CASE V.DATE<1,POS>
                        C.BAL = V.BAL<1,POS> - D.MOV<1,POS> - C.MOV<1,POS>
                        IF FIX.CCY AND CONV.NCU THEN
                            GOSUB CONVERT.AMOUNT          ; * Convert to Euro
                        END
                    CASE OTHERWISE
                        C.BAL = V.BAL<1,POS-1>
                        IF FIX.CCY AND CONV.NCU THEN
                            GOSUB CONVERT.AMOUNT          ; * Convert to Euro
                        END
                END CASE
            END
            *
            O.DATA<1,1,I> = C.DATE
            O.DATA<1,2,I> = (C.BAL / V$DIV) * MULT.SIGN

            CALL CDT(REGION.CODE,C.DATE,'+1W')

        NEXT I

        RETURN
        *
***************************************************************************
CONVERT.AMOUNT:
        *==============
        *
        OUT.AMT = ''
        CALL EXCHRATE('1', CCY, C.BAL, FIX.CCY, OUT.AMT, '', FIX.RATE, '', '', '')
        C.BAL = OUT.AMT
        *
        8:    RETURN
        *
****************************************************************************
    END

