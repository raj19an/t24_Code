*-----------------------------------------------------------------------------
* <Rating>69</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.LIM.ALLOW.EXCESS.BUILD

* 28/12/01 - GLOBUS_EN_10000351
*            This is the display routine for displaying the excess over the allowed
*            amts defined in limits for different ccys.
*
* 12/08/07 - CI_10050862 / REF: HD0711933
*            Fatal error in OPF during drilldown of Enq LIAB at LIMIT.SUMMARY enquiry
*
* 23/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.LIMIT
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_AccountService_WorkingBalance

    GOSUB INITIALISE
    GOSUB PROCESS
    RETURN

*******************
INITIALISE:
*******************

* Open files

    FN.LIMIT = 'F.LIMIT'
    F.LIMIT = ''
    CALL OPF(FN.LIMIT,F.LIMIT)

    LIMIT.KEY.LIST = ''
    ALLOWED.AMT.LIST = ''
    LIMIT.REC = ''
    LIMIT.ERR = ''
    ACCOUNT.REC = ''
    ACCOUNT.CCY = ''
    ACCOUNT.CCYS = ''
    ACCOUNT.ERR = ''
    AC.FLAG = 0
    NET.FLAG = 0
    CCY.BALANCE = ''
    CCY.ALLOWED = ''
    CCY.EXCESS = ''
    CCY.BALANCE.LIST = ''
    ALLOWED.CCY = ''
    ALLOWED.AMT = ''

    RETURN

*****************
PROCESS:
*****************

    YKEY = O.DATA

    LIM.COUNT = DCOUNT(YKEY,FM)
    FOR I = 1 TO LIM.COUNT
        LIMIT.ID = YKEY<I>
        GOSUB PROCESS.LIMIT.ACCOUNTS
        IF ALLOWED.AMT.LIST THEN
            IF LIMIT.KEY.LIST THEN
                LIMIT.KEY.LIST:= SM:LIMIT.ID
            END ELSE
                LIMIT.KEY.LIST = LIMIT.ID
            END
            GOSUB FORM.DISPLAY.DETAILS
        END
    NEXT I

    RETURN

**************************
PROCESS.LIMIT.ACCOUNTS:
**************************

* The excess for limit accounts can be calculated as follows:
* If an allowed amt has been defined in the ccy of the account then the
* allow netting flag in both the limit and account should be verified. If
* the flag has been set to 'NO' in both or either then the debit balances
* in the accounts only need to be considered for calculation of excess
* over the allowed amt. If it has been set to 'YES' then both the credit
* and debit balances need to be netted and the resultant negative balance
* needs to be compared with the allowed amt.

    CALL F.READ(FN.LIMIT,LIMIT.ID,LIMIT.REC,F.LIMIT,LIMIT.ERR)

    LIABILITY.NUMBER = LIMIT.REC<LI.LIABILITY.NUMBER>
    ALLOW.NETTING = LIMIT.REC<LI.ALLOW.NETTING>

    ACC.COUNT = DCOUNT(LIMIT.REC<LI.ACC.COMPANY>,VM)
    IF ACC.COUNT THEN
        AC.FLAG = 0
    END ELSE
        AC.FLAG = 1
    END

    IF NOT(AC.FLAG) THEN
        FOR ACC = 1 TO ACC.COUNT

            ACCOUNT.COMPANY = LIMIT.REC<LI.ACC.COMPANY,ACC>
            CALL GET.ACCOUNT.COMPANY(ACCOUNT.COMPANY)
            FN.ACCOUNT = "F":ACCOUNT.COMPANY:".ACCOUNT"
            F.ACCOUNT = ''
            CALL OPF(FN.ACCOUNT,F.ACCOUNT)

            ACCOUNT.ID = LIMIT.REC<LI.ACCOUNT,ACC>
            GOSUB ACCOUNT.PROCESS

        NEXT ACC
    END
    GOSUB CALCULATE.EXCESS.AMOUNT


    RETURN

*********************
ACCOUNT.PROCESS:
*********************

    CALL F.READ(FN.ACCOUNT,ACCOUNT.ID,ACCOUNT.REC,F.ACCOUNT,ACCOUNT.ERR)

    IF NOT(ACCOUNT.ERR) THEN
        ACCOUNT.CCY = ACCOUNT.REC<AC.CURRENCY>
        ACCT.ALLOW.NETTING = ACCOUNT.REC<AC.ALLOW.NETTING>
        CALL DBR("ACCOUNT.PARAMETER":FM:AC.PAR.VDATE.BAL.CHK,"SYSTEM",VDATE.BAL.CHK)

        IF VDATE.BAL.CHK EQ 'YES' AND ACCOUNT.REC<AC.VALUE.DATE,1> EQ 'TODAY' AND ACCOUNT.REC<AC.VALUE.DATED.BAL,1> THEN
            ACCOUNT.BALANCE = ACCOUNT.REC<AC.VALUE.DATED.BAL,1>
        END ELSE
            *
            accountKey = ACCOUNT.ID
            response.Details = ''
            workingBal = ''
            CALL AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
            *
            ACCOUNT.BALANCE = workingBal<Balance.workingBal>
        END

        IF ACCOUNT.CCY THEN
            IF ALLOW.NETTING EQ 'YES' AND ACCT.ALLOW.NETTING EQ 'YES' THEN
                NET.FLAG = 1
            END

            IF ACCOUNT.BALANCE LT 0 OR NET.FLAG THEN
                ACCOUNT.BALANCE = ACCOUNT.BALANCE/1000
                BALANCE = ACCOUNT.BALANCE

                LOCATE ACCOUNT.CCY IN ACCOUNT.CCYS<1,1,1> SETTING ALLOW.POINTER ELSE
                    ALLOW.POINTER = 0
                END
                IF ALLOW.POINTER THEN
                    CCY.BALANCE<1,1,ALLOW.POINTER> = CCY.BALANCE<1,1,ALLOW.POINTER> + BALANCE
                END ELSE
                    ACCOUNT.CCYS = INSERT(ACCOUNT.CCYS,1,1,-1,ACCOUNT.CCY)
                    CCY.BALANCE = INSERT (CCY.BALANCE,1,1,-1,BALANCE)
                END
            END
        END
    END

    RETURN


******************************
CALCULATE.EXCESS.AMOUNT:
******************************

    ALLOW.COUNT = DCOUNT(LIMIT.REC<LI.ALLOWED.CCY>,VM)

    FOR ALLOW = 1 TO ALLOW.COUNT
        EXCESS.AMT = 0
        BALANCE.AMT = 0
        ALLOWED.CCY = LIMIT.REC<LI.ALLOWED.CCY,ALLOW>
        ALLOWED.AMT = LIMIT.REC<LI.ALLOWED.AMT,ALLOW>
        ALLOWED.AMT = ALLOWED.AMT/1000

        IF NOT(AC.FLAG) THEN
            LOCATE ALLOWED.CCY IN ACCOUNT.CCYS<1,1,1> SETTING ALLOW.POS ELSE
                ALLOW.POS = 0
            END

            IF ALLOW.POS THEN
                BALANCE.AMT = CCY.BALANCE<1,1,ALLOW.POS>
                BALANCE.AMT = ABS(BALANCE.AMT)
            END
        END

        * For contract limits the OS.CCY and OS.AMT fields need to be compared
        * with the ALLOWED.CCY and ALLOWED.AMT and the excess needs to be
        * calculated.

        LOCATE ALLOWED.CCY IN LIMIT.REC<LI.OS.CCY,1,1> SETTING OS.POS ELSE
            OS.POS = ''
        END
        IF OS.POS THEN
            BALANCE.AMT = ABS(LIMIT.REC<LI.OS.AMT,1,OS.POS>)/1000 + BALANCE.AMT
        END

        IF BALANCE.AMT GT ALLOWED.AMT THEN
            EXCESS.AMT = BALANCE.AMT - ALLOWED.AMT
        END

        IF ALLOWED.AMT.LIST THEN
            ALLOWED.AMT.LIST:= SM:ALLOWED.AMT
            CCY.EXCESS:= SM:EXCESS.AMT
            CCY.ALLOWED:= SM:ALLOWED.CCY
            CCY.BALANCE.LIST:= SM:BALANCE.AMT
        END ELSE
            ALLOWED.AMT.LIST = ALLOWED.AMT
            CCY.EXCESS = EXCESS.AMT
            CCY.ALLOWED = ALLOWED.CCY
            CCY.BALANCE.LIST = BALANCE.AMT
        END

    NEXT ALLOW

    RETURN

***************************
FORM.DISPLAY.DETAILS:
***************************

    R.RECORD<1> = LIABILITY.NUMBER
    R.RECORD<2> = LIMIT.KEY.LIST
    R.RECORD<3> = CCY.ALLOWED
    R.RECORD<4> = ALLOWED.AMT.LIST
    R.RECORD<5> = CCY.BALANCE.LIST
    R.RECORD<6> = CCY.EXCESS

    VM.COUNT = DCOUNT(R.RECORD,VM)
    SM.COUNT = DCOUNT(R.RECORD,SM)

    RETURN
    END

