*-----------------------------------------------------------------------------
* <Rating>-187</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AC.CP.CHECK.SHARED.BAL(ACCOUNT.NO, TRAN.AMT, GROUP.BAL, GROUP.ID, S1, S2,RESULT)
*-----------------------------------------------------------------------------
*
* Called from ACCOUNTING whenever an overdraft check is performed. This routine
* should check the combined balances (balance & overdratft) of all the accounts
* that are in it's group. If there is still not enough funds to cover the transction
* then an error should be generated and the accounting routine will produce the
* override.
*
* Incoming:
* ---------
* ACCOUNT.NO  = Well, this is the account number.
* TRAN.AMT    = The amount of the transaction we need to cover.
* GROUP.ID    = The incoming GROUP.ID used to read the new concat file. EN_10000250
*
* Outgoing:
* ---------
* GROUP.BAL   = The combined balance of all the accounts in the group.
* GROUP.ID    = The group id. If null then not part of a group. This may be
*               needed as there should be another data item for the shared balance
*               DISPO override, possibly.
* RESULT      = The result of this routine...
*               Not setting this in here as the check is done easier in th
*               calling routines.
*
*-----------------------------------------------------------------------------
* Modification History :
*
* 17.10.01 - EN_10000230
*            New Program  -  Paul Gibbons
*
* 03.11.01 - EN_100000250 - Paul Gibbons
*            Added the use of a concat file to check if an account being checked
*            is part of Shared Balance processing. Its quicker just to do a read
*            than the select.
*
* 14/01/03 - EN_10001581
*           AC.CASH.POOL.CONCAT is now replaced with AC.SHARED.ACCOUNT file.
*           Hence check for the overdraft in the new file.
*
* 22/02/07 - EN_10003217
*            Modified to call DAS to select data.
*
* 17/02/10 - DEFECT-19767 / TASK-22539
*            Call DAS to select records instead of calling EB.READLIST as per standard.
*
* 10/02/11 - Task : 152076 / Defect : 147635
*            Group balance calculation can be done based on the user defined routine
*            attached in AC.CP.GROUP.PARAM
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*-----------------------------------------------------------------------------
*
***   Inserts
*

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_CASH.POOL.COMMON

    $INSERT I_F.AC.CASH.POOL
    $INSERT I_F.AC.CP.GROUP.PARAM
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AC.SHARED.ACCOUNT ; * EN_10001581 - s/e
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.AC.CP.GROUP.PARAM
    $INSERT I_DAS.AC.CASH.POOL
    $INSERT I_AccountService_WorkingBalance

*
***   Main Section
*

    GOSUB INITIALISE

*
***   EN_10000250 - add a check to the concat file
    GOSUB READ.CONCAT

*Read AC.CP.GROUP.PARAM and get the user defined routine attached
    GOSUB READ.GROUP.PARAM

    IF AC.USES.CP = "Y" THEN
        *
*** EN_10000250 - Change this section to build the list from the concat file
***      and not use the external routine that does a select
        *        * This account uses Cash Poling but do they use shared balances
        *        GOSUB READ.CASH.POOL * EN_10000250 We know they do now
        *
        *        IF SB.CHECK = "Y" THEN * EN_10000250 * If its called this routine then it is
        *        * This account is in a Shared Balance group so do some overdraft checking
        *        ACCOUNT.LIST = ""            ; * This will be returned
        *        EVENT = "S"                  ; * Select Shared Balance group
        *        CALL AC.CP.GROUP.SELECT(GROUP.ID,ACCOUNT.LIST,EVENT,"","","",MAT ERROR.TABLE,ERROR.CODE)
*** EN_10000250 - Get the account list like this now...

        ACCOUNT.LIST = R.CONCAT<1>:@VM:R.CONCAT<2>
        * We have a list but there could be dups, becaus of the way it's stored
        TEMP.LIST = ""
        NO.TO.CHECK = DCOUNT(ACCOUNT.LIST,@VM)
        FOR J = 1 TO NO.TO.CHECK
            ID.TO.C = ACCOUNT.LIST<1,J>
            LOCATE ID.TO.C IN TEMP.LIST<1,1> SETTING POS ELSE
                TEMP.LIST = INSERT(TEMP.LIST,1,1,0,ID.TO.C)
            END
        NEXT ID.TO.C

        ACCOUNT.LIST = TEMP.LIST
        * Check some were returned
        NO.TO.P = DCOUNT(ACCOUNT.LIST,@VM)

        * Process all those returned.
        FOR ACCT.NO = 1 TO NO.TO.P
            * This will process even the one that was sent
            K.ACCOUNT = ACCOUNT.LIST<1,ACCT.NO>
            GOSUB READ.ACCOUNT
            GOSUB GET.WORKING.BALANCE
            IF NOT(YERR) THEN
                * no errors while reading the account record
                GOSUB CALC.GRP.BAL
            END
        NEXT ACCT.NO

        * Add the Main Master Balance to the group balance
        *        GOSUB CHECK.MM EN_10000250 ;* not needed now as in the concat

        *     END                             ; * of shared balance check

    END                                ; * of check on use of Cash Pooling

    RETURN                             ; * to calling prog

***************************************************************************
*   S  U  B  R  O  U  T  I  N  E  S
***************************************************************************

***********
INITIALISE:
***********
*
*** Set variables and open files etc
*
*      DIM ERROR.TABLE(100)

    GROUP.BAL = ""
    RESULT = ""
    R.ACCOUNT = ""
    R.GROUP.PARAM = ""
    R.CASH.POOL = ""
    SB.CHECK = "N"
    YERR = ""
    SAVE.TRAN.AMT = TRAN.AMT
    GROUP.FOUND = 0
    AC.USES.CP = "N"                   ; * Initial check if cash pooling is used. EN_10000250
    BAL.ROUTINE = ''
*
*** Open files
*
    FN.GROUP.PARAM = "F.AC.CP.GROUP.PARAM"
    F.GROUP.PARAM = ""
    CALL OPF(FN.GROUP.PARAM, F.GROUP.PARAM)
*
    FN.AC.CASH.POOL = "F.AC.CASH.POOL"
    F.AC.CASH.POOL = ""
    CALL OPF(FN.AC.CASH.POOL,F.AC.CASH.POOL)
*
    FN.ACCOUNT = "F.ACCOUNT"
    F.ACCOUNT = ""
    CALL OPF(FN.ACCOUNT,F.ACCOUNT)
*
    FN.CONCAT = "F.AC.CASH.POOL.CONCAT"
    F.CONCAT = ""
    CALL OPF(FN.CONCAT,F.CONCAT)

* EN_10001581 - s
    FN.SHARED.ACCT = 'F.AC.SHARED.ACCOUNT'
    F.SHARED.ACCT = ''
    CALL OPF(FN.SHARED.ACCT,F.SHARED.ACCT)
* EN_10001581 - e
    RETURN

***************
READ.CASH.POOL:
***************
*
*** Read the cash pool record from the account number sent over
*
    CALL F.READ(FN.AC.CASH.POOL, ACCOUNT.NO, R.CASH.POOL, F.AC.CASH.POOL, YERR)

* Check for no errors and set some vars
    IF NOT(YERR) THEN
        GROUP.ID = R.CASH.POOL<AC.CP.GROUP.ID>
        GOSUB CHECK.PARAM
        IF SB.CHECK NE "Y" THEN
            * could be that the main group isn't for SB but the sub group is
            GROUP.ID = R.CASH.POOL<AC.CP.SUB.GROUP>
            GOSUB CHECK.PARAM
        END
    END ELSE
        * if its the Main Master it may not be on the CASH.POOL file so.....
        GROUP.ID.LIST = DAS.AC.CP.GROUP.PARAM$MAIN.MASTER
        THE.ARGS = ACCOUNT.NO:FM:'YES'
        TABLE.SUFFIX = ''

        CALL DAS('AC.CP.GROUP.PARAM',GROUP.ID.LIST,THE.ARGS,TABLE.SUFFIX)
        IF GROUP.ID.LIST NE "" THEN
            * So it was a main master and as there is only one per GROUP ...
            * There could be problems with this conceptually later as what
            * happens if there are many SB groups in a tree and the transaction
            * is passed accross the Main Master do we check all the SB groups, or
            * one? and if so which one?? Hmmmmm....
            GROUP.ID = GROUP.ID.LIST<1>
            GOSUB CHECK.PARAM
        END
    END

    RETURN

************
CHECK.PARAM:
************
*
*** Read the param file
*
    CALL F.READ(FN.GROUP.PARAM, GROUP.ID, R.GROUP.PARAM, F.GROUP.PARAM, YERR)

* Check for it being of Shared Balance
    IF NOT(YERR) THEN
        IF R.GROUP.PARAM<AC.GP.SHARED.BALANCES> = "YES" THEN
            SB.CHECK = "Y"
        END
    END

    RETURN

*************
READ.ACCOUNT:
*************
*
*** Read the account file
*
    CALL F.READ(FN.ACCOUNT, K.ACCOUNT,R.ACCOUNT,F.ACCOUNT,YERR)

    RETURN
*--------------------------------------------------------------------------------
GET.WORKING.BALANCE:
********************
*get balance using service routine.
    accountKey = K.ACCOUNT
    response.Details = ''
    workingBal = ''
    CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
    RETURN
*--------------------------------------------------------------------------------
***********
CHECK.LINK:
***********
*
*** Check if the ACCOUNT.NO which is the main master otherwise this sub wouldn't
*** be processed has a link to it from an account in a shared balance group. If
*** so then we will need to add the Main Master Balance to the group else set the
*** group.id and group.bal to nothing because although there is a shared balance
*** group in operation the funds will never get to the account which is having the
*** transaction passed accross it.
*
* select the MM and it's links
    MM.LINK.IDS = ""

    MM.LINK.IDS  = dasAcCashPoolLinkAcct
    THE.ARGS = ACCOUNT.NO
    CALL DAS ('AC.CASH.POOL', MM.LINK.IDS, THE.ARGS, '')
    HOW.MANY = DCOUNT(MM.LINK.IDS, FM)

    IF HOW.MANY GE 1 THEN
        * there is something linked to the main master (luckily)
        GROUP.FOUND = ""                ; * once we've found 1 then it's ok
        FOR MM.LINK = 1 TO HOW.MANY UNTIL GROUP.FOUND
            MM.ACCT.LINK = MM.LINK.IDS<MM.LINK>
            CALL F.READ(FN.AC.CASH.POOL, MM.ACCT.LINK, POOL.REC, F.AC.CASH.POOL, YERR)

            IF POOL.REC<AC.CP.GROUP.ID> = GROUP.ID OR POOL.REC<AC.CP.SUB.GROUP> = GROUP.ID THEN
                * so an account with a link to the account sent (which must be a MM)
                * is part of the group our account is part of (the READ.CASH.POOL sub)
                * detemined that for us.
                GROUP.FOUND = 1
            END
        NEXT MM.LINK
    END                                ; * on check for any selected

    RETURN

************
READ.CONCAT:
************
*
*** EN_10000250
*
* EN_10001581 - s
* AC.CASH.POOL.CONCAT file is now replaced by AC.SHARED.ACCOUNT file
*     CALL F.READ(FN.CONCAT, GROUP.ID, R.CONCAT,F.CONCAT,YERR)
    CALL F.READ(FN.SHARED.ACCT, GROUP.ID, R.SHARED.ACCT, F.SHARED.ACCT,SHA.ERR)
    R.CONCAT = ''
    R.CONCAT<1> = R.SHARED.ACCT<AC.SHA.CP.ID>
    LINK.ACCTS = R.SHARED.ACCT<AC.SHA.CP.ACCT>
    CONVERT SM TO VM IN LINK.ACCTS
    R.CONCAT<2> = LINK.ACCTS
* EN_10001581 - e

* The account file has the group added to it if the group is for shared balances
* so it wouldn't really get to this point if it wasn't a SB group - but just in case
    AC.USES.CP = "N"
    IF R.CONCAT = "" THEN
        * There is no concat record so no for SB processing, just return to calling
        * This could happen if the account was copied from an existing one etc
        GROUP.ID = ""                   ; * This will mean it will get the normal OVERRIDE not an SB one
    END ELSE
        * So there is a concat record - but this account may not be a "to" account
        TO.LIST = R.CONCAT<2>
        LOCATE ACCOUNT.NO IN TO.LIST<1,1> SETTING POS THEN
            * set a flag that we have a SB group
            AC.USES.CP = "Y"
        END ELSE
            * the account isn't in the "transfer to" list so the money won't be getting here
            GROUP.ID = ""                ; * this will make accounting give an account (not group) override
        END                             ; * of locate
    END

    RETURN

*********
CHECK.MM:
*********
*
*** EN_10000250 - redundant code now (with the concat file) but kept for posterity
*
    LOCATE ACCOUNT.NO IN ACCOUNT.LIST<1> SETTING POS ELSE
        * If the main master isn't in the Shared Balance Group we still
        * need to check it's balance if the transaction was passed
        * accross the mm as it could have a link fron the shared balance group!!
        GOSUB CHECK.LINK
        IF GROUP.FOUND THEN
            * so the trnsaction being checked (from ACCOUNTING) was against
            * a Main Master and that main master has a link from a Shared Balance
            * group so include the MM balance in our group balance to be returned
            K.ACCOUNT = ACCOUNT.NO
            GOSUB READ.ACCOUNT
            GOSUB GET.WORKING.BALANCE
            IF NOT(YERR) THEN
                * no errors while reading the account record
                GROUP.BAL += workingBal<Balance.workingBal>
            END
        END ELSE
            * the main master being checked from the ACCOUNTING routine
            * has no links to it that are from a shared balance group
            * therefore it can't use the extended balance checking as we have
            * no way of knowing what is beng passed up to it at the eod, if anything.
            * Remember a shared balance cash pool record is forced to have
            * Daily frequency and whole balance.
            GROUP.ID = ""
            GROUP.BAL = ""
        END
    END

    RETURN

******************
READ.GROUP.PARAM:
******************

    CALL F.READ(FN.GROUP.PARAM, GROUP.ID, R.GROUP.PARAM, F.GROUP.PARAM, PARAM.YERR)
    IF R.GROUP.PARAM<AC.GP.BALANCE.TO.USE> EQ "USER DEFINED" THEN
        BAL.ROUTINE = R.GROUP.PARAM<AC.GP.BALANCE.ROUTINE>
    END

    RETURN

*************
CALC.GRP.BAL:
*************
*If user defined rtn is attached in AC.CP.GROUP.PARAM calculate balance based on it.
*Otherwise take the amount from from working balance of account.

    IF BAL.ROUTINE THEN
        ACCT.BAL = 0
        CALL @BAL.ROUTINE(K.ACCOUNT, ACCT.BAL)
        GROUP.BAL += ACCT.BAL
    END ELSE
        GROUP.BAL += workingBal<Balance.workingBal>
    END

    RETURN

    END

