* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>231</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AC.CP.GET.ACCT.ACTIVITY.BAL(V.ACCT.NO, V.DATE, CAP.DATE, V.BALANCE)
*
* Get the balance of an account from ACCT.ACTIVITY file on a given date.
* If date is not found, then previous days balance or working balance will be returned.
*
* Input Parameter:
*      V.ACCT.NO   - Account no. for which balance has to be read.
*      V.DATE      - Date on which balance has to be read.
*      CAP.DATE    - If ACCT.ACTIVITY record is not found for the month specified in V.DATE,
*                    then this routine will try to read the acct.activity for the previous month/
*                    year specified in this parameter. (ie.,while trying to read the acct.activity
*                    record, the month/year specified in cap.date (NOT DATE) will serve as a CAP.
* Output Parameter:
*      V.BALANCE   - Returns the balance for V.ACCT.NO on V.DATE, if found.  Otherwise
*                    returns the balance of the previous day if found within the CAP.DATE (the
*                    previous day could be previous month/year also).  Otherwise, returns
*                    the working balance of the account.
*
* During Multi-rule process:
* 1. V.ACCT.NO   - Account no. for which balance has to be read.
* 2. V.DATE will act as both input/output parameter
*    Input in V.DATE<1> will be a date from which acct activity records
*                       will be read till today
*    Input in V.DATE<2> will have the value 'MULTI' to be identified as
*                       Multi-rule process
*    Input in V.DATE<3> will have the Minimum Amount to be maintained
*                       in the account (V.ACCT.NO) as defined in the
*                       Cash pool record.
* 3. From the Balances read from Acct activity for each date, Get highest
*    debit balance/ lowest credit bal.  Return the balance in parameter,
*    V.BALANCE.  Output in V.DATE<2> will be 1 Calendar Day ahead (+1C)
*    of the date on which the highest debit/lowest credit bal is found.
*    The date returned in V.DATE<2> will be the date from which surplus
*    sweep adjustments should start
* 4. Output in V.DATE<3> will be the date on which the earliest shortfall
*    has occured.  And this will be the date to post the entries during
*    Maintenance multi-rule sweep.
* 5. Example:- If V.DATE<1> = 20030101, V.DATE<2> = 'MULTI',
*    V.DATE<3> = 5000 and Acct activity bal is as shown below, then
*    the output parameters passed will be as:
*
*       Date    Acct activity Balance   Shortfall amt (V.DATE<3> - Bal)
*       =====   =====================   =============
*       Jan 1           5000            0
*       Jan 2           3000            2000  ---> first shorfall date
*       Jan 3           -5000           10000
*       Jan 4           -10000          15000
*       Jan 5           5000            0
*
*    First shortfall date is on Jan 2 that will be returned in V.DATE<3>
*    Minimum of all the acct activity Bal is -10000 (will be returned in
*    parameter V.BALANCE) on Jan 4.  V.DATE<2> will have the date Jan 5
*    which is '+1C' of Jan 4.
*
*************************************************************************
* Modifications:
* --------------
*
* 10/07/02 - EN_10000804
*            New version
*
* 13/08/03 - BG_100004969
*            Find the earliest shortfall date to post the entries during
*            Multi-Rule Maintenance sweep process.
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ACCT.ACTIVITY
    $INSERT I_AC.CP.BACK.VALUE.COMMON
    $INSERT I_AccountService_WorkingBalance

    GOSUB INITIALISE
    IF V.DATE<2> EQ 'MULTI' THEN
        GOSUB GET.MULTI.RULE.ACCT.ACTS
    END ELSE
        GOSUB GET.ACCT.ACTIVITY.BAL
    END

    RETURN

INITIALISE:
***********

    TEMP.DATE = V.DATE
    V.BALANCE = ""
    BALANCE.OBTAINED = FALSE
    V.DATE.LIST = ""

    RETURN

GET.ACCT.ACTIVITY.BAL:
**********************

    V.YEAR = TEMP.DATE[1,4]
    V.MONTH = TEMP.DATE[5,2]
    V.DAY = TEMP.DATE[7,2]

    LOOP

        ACT.ID = V.ACCT.NO:"-":V.YEAR:V.MONTH
        ACT.ERR = ''
        CALL F.READ(CPBV$FN.ACCT.ACTIVITY, ACT.ID, ACT.REC, CPBV$FV.ACCT.ACTIVITY, ACT.ERR)

        IF ACT.ERR THEN ACT.REC = ''

        * Try getting the balance for the given date from acct.activity file.  But if there
        * was "no transaction" on that day, then previos day's balance will be the current balance.
        * So, try to read the previous day's balance.
        * Previous day could be previous month or previous year also...Hence read the
        * appropriate acct.activity record and get the details.

        LOCATE V.DAY IN ACT.REC<IC.ACT.DAY.NO,1> BY "A" SETTING DAY.POS THEN    ; * Get today's balance
            BALANCE.OBTAINED = TRUE
        END ELSE
            DAY.POS = DAY.POS - 1
            IF (ACT.REC EQ '') OR (DAY.POS EQ 0 ) OR (ACT.REC<IC.ACT.DAY.NO, DAY.POS> EQ '') THEN    ; * Date not located, try to locate the next appropriate record...
                V.DAY = 31
                IF V.MONTH = 01 THEN
                    V.MONTH = 12
                    V.YEAR = V.YEAR - 1
                END ELSE
                    V.MONTH = V.MONTH - 1
                END

                V.MONTH = FMT(V.MONTH, '2"0"R')
                V.DAY = FMT(V.DAY, '2"0"R')
                TEMP.DATE = V.YEAR:V.MONTH:V.DAY

            END ELSE
                V.DAY = ACT.REC<IC.ACT.DAY.NO, DAY.POS>       ; * balance of previous day
                BALANCE.OBTAINED = TRUE
            END
        END                             ; * for locate st
    UNTIL (BALANCE.OBTAINED) OR (TEMP.DATE < CAP.DATE) OR (CAP.DATE EQ '')
    REPEAT


    IF BALANCE.OBTAINED THEN
        * Balance is obtained from ACCT.ACTIVITY record...
        V.BALANCE = ACT.REC<IC.ACT.BALANCE, DAY.POS>

    END ELSE

        * If ACCT.ACTIVITY record is not located till the month/year specified in the Cap date,
        * then get the working balance of the account...

        *get balance using service routine.
        accountKey = V.ACCT.NO
        response.Details = ''
        workingBal = ''
        CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
        V.BALANCE = workingBal<Balance.workingBal>
        *
    END

    RETURN

*
GET.MULTI.RULE.ACCT.ACTS:
******************
*
* Read the acct activity records from the back value date till today...

* BG_100004969 -s
    MINIMUM.AMT = V.DATE<3>            ; * MIN.AMT defined in the Cash pool
    FIRST.SHORTFALL.DATE = ''
* BG_100004969 -e
    V.DATE = V.DATE<1>
    CURR.V.DATE= V.DATE

    LOOP
        V.DAY = V.DATE[7,2]
        V.MONTH = V.DATE[5,2]
        V.YEAR = V.DATE[1,4]
        ACT.ID = V.ACCT.NO:"-":V.YEAR:V.MONTH
        CALL F.READ(CPBV$FN.ACCT.ACTIVITY, ACT.ID, ACT.REC, CPBV$FV.ACCT.ACTIVITY, ACT.ERR)

        LOOP
            LOCATE V.DAY IN ACT.REC<IC.ACT.DAY.NO,1> BY "A" SETTING DAY.POS THEN
                V.BALANCE<-1> = ACT.REC<IC.ACT.BALANCE,DAY.POS>
                V.DATE.LIST<-1> = V.DATE
                * BG_100004969 -s
                IF FIRST.SHORTFALL.DATE = '' THEN
                    IF MINIMUM.AMT > ACT.REC<IC.ACT.BALANCE,DAY.POS> THEN
                        FIRST.SHORTFALL.DATE = V.DATE           ; * Save the first shortfall date
                    END
                END
                * BG_100004969 -e
            END
            V.OLD.DATE = V.DATE
            CALL CDT("", V.DATE, "+1C")
            V.DAY = FMT(V.DATE[7,2], '2"0"R')
        UNTIL (V.DATE[5,2] NE V.OLD.DATE[5,2]) OR (V.DATE > TODAY)
        REPEAT
        CURR.V.DATE = V.DATE
    UNTIL CURR.V.DATE > TODAY
    REPEAT
*
*************************************************************************
* GEt highest debit balance/ lowest credit bal
*
* Note:  Shortfall amount will not be calculated but only the lowest bal
* will be arrived.
*
* Example 1: Assume the minimum amt to be maintained in the acct is 5000
* and the balances from day 1 to day 5 are something as 5000, 3000, -5000,
* -10000, 5000.  Lowest bal in the acct is -10000 and the same will be
* returned in parameter, V.BALANCE (note that the shortfall amt which
* would ideally be -15000 will not be arrived at).
*
* Example 2: Suppose if the account is maintained at the balance as
* defined in Cash pool, for eg., 3000. then there is no shortfall at all.
* But this routine will still return the lowest bal 3000.
*
* Actual Shortfall Sweep amount will be calculated in the routine,
* AC.CP.SELECT.SWEEPS (in CHECK.MAINTENANCE.SWEEP para).  So, no need to
* bother here.

    SHORTFALL = MINIMUM(V.BALANCE)
    LOCATE SHORTFALL IN V.BALANCE<1> SETTING TEMP.DATE THEN
        NEXT.SURP.DATE = V.DATE.LIST<TEMP.DATE>
        CALL CDT("", NEXT.SURP.DATE, "+1C")
        V.DATE<2> = NEXT.SURP.DATE
        V.BALANCE = SHORTFALL
    END


* BG_100004969 -s
* If the highest shortfall date is not found (ie., When the account has
* nil balance or when the Minimum balance is maintained in the account),
* then just assign TODAYs date.

    IF FIRST.SHORTFALL.DATE = '' THEN
        FIRST.SHORTFALL.DATE = TODAY
    END

    V.DATE<3> = FIRST.SHORTFALL.DATE   ; * pass this date as a parameter to post the entries
* BG_100004969 -e

    RETURN

    END

