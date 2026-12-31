*-----------------------------------------------------------------------------
* <Rating>-113</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AA.GET.SETTLEMENT.LINKED.ACCT.BAL(ACCOUNT.NO, ACCOUNT.CCY, ADJ.WORK.BAL, OD.BAL.AMT)
*------------------------------------------------------------------------------------------------------------

*** <region name= Program Description>
*** <desc>Purpose of the sub-routine</desc>
*
** This routine will return the balances by considering the locked amounts for the NORMAL account
** and the limit attached it.
*
** Incoming Arguments:
*
*  ACCOUNT.NO - Holds the Settlement Account Number.
*
** Outgoing Arguments:
*
*  ACCOUNT.CCY - Currency in which the balance to be calculated.
*  ADJ.WORK.BAL - Returns the Working balance after subtracting the locked amounts for the given account.
*  OD.BAL.AMT - Returns Working balance + Available limit amount - any amount locked in the passed a/c.
*
*** </region>

*------------------------------------------------------------------------------------------------------------
*** <region name= Modification History>
*** <desc>Changes done to the sub-routine</desc>
* Modification History :
*
* 16-07-10 - Enhancement - 56323(MTR3B) / Coding Task - 58474
*            Initial version.
*
* 07-10-10 - Enhancement - 56325(MTR3B) / Coding Task - 92378
*            Linking to another Arrangement
*
* 23/11/10 - Task 111057 / SI 21780
*            F.READ to Customer changed to use service operations.
*
* 29-11-10 - Enhancement - 56328 (MTR3B) / Coding Task - 57525
*            Hirarchy Processing.
*
* 05/09/11 - Task : 271613
*            Ref : 266584
*            Take the working balance from the ECB table instead of ACCOUNT table.
*
*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts used in the sub-routine</desc>

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_CustomerService_Parent

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Process Logic>
*** <desc>Program Control</desc>

    GOSUB INITIALISE          ;*Initialise the local variables here...
    GOSUB READ.ACCOUNT.RECORD ;* Read and get the information about the incoming account.
    GOSUB GET.ACCOUNT.BALANCE ;* Process incoming normal account.

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Initialise>
*** <desc>Initialise local variables and file variables</desc>

INITIALISE:

    FN.ACCOUNT = 'F.ACCOUNT'
    F.ACCOUNT = ''
    CALL OPF(FN.ACCOUNT, F.ACCOUNT)     ;* Open the account file.

    LOCKED.AMTS = ''          ;* Initialise the local variables here...
    LOCKED.DATES = ''
    LOCKED.BALANCE = 0
    ADJ.WORK.BAL = ''
    WORKING.BALANCE = ''      ;* Working balance
    RET.ERROR = ''  ;* Return error
    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Read Account Record>
*** <desc>Get the information about the incoming account</desc>

READ.ACCOUNT.RECORD:

    R.ACCOUNT = ''
    ACCT.ERR = ''

    CALL F.READ(FN.ACCOUNT, ACCOUNT.NO, R.ACCOUNT, F.ACCOUNT, ACCT.ERR)         ;* Read the incoming account.

    CUSTOMER.NUMBER = R.ACCOUNT<AC.CUSTOMER>      ;* Holds the corresponding account number.
    ACCOUNT.CCY = R.ACCOUNT<AC.CURRENCY>          ;* Holds the currency.
    ACCT.LIMIT.REF = R.ACCOUNT<AC.LIMIT.REF>      ;* Holds the limit reference if exists.
    LOCKED.AMTS = R.ACCOUNT<AC.LOCKED.AMOUNT>     ;* Holds the locked amount if any amount is locked.
    LOCKED.DATES = R.ACCOUNT<AC.FROM.DATE>        ;* Holds the date when the amount is locked.
    AUTO.PAY.ACCT = R.ACCOUNT<AC.AUTO.PAY.ACCT>   ;* Holds the auto payment account number when there is a sweeping facility,

** WORKING.BALANCE field has moved from ACCOUNT table to EB.CONTRACT.BALANCES table. So take the working blance form the ECB table.

    CALL AccountService.getWorkingBalance(ACCOUNT.NO, WORKING.BALANCE, RET.ERROR)


    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Get Account Balance>
*** <desc>Process for the incoming normal account</desc>

GET.ACCOUNT.BALANCE:

    GOSUB CHECK.AUTO.PAY.ACCOUNT        ;* Check for the availability of Auto Pay account.

    GOSUB ADJUST.LOCKING.AMOUNT         ;* Adjust the locked amount with the working balance.

    GOSUB GET.LIMIT.AVAILABLE.AMT       ;* Check the availability of limit amount.

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Check Auto Pay Account>
*** <desc>Check the facility of auto payment for the account</desc>

CHECK.AUTO.PAY.ACCOUNT:

    IF AUTO.PAY.ACCT THEN     ;* Check the existance auto pay account for the incoming account.
        SAVE.ACCOUNT.NO = ACCOUNT.NO
        ACCOUNT.NO = AUTO.PAY.ACCT
        GOSUB READ.ACCOUNT.RECORD       ;* If so read it again...
    END

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Adjust Locking Amount>
*** <desc>Adjust Locking Amount with the working balance</desc>

ADJUST.LOCKING.AMOUNT:

    IF LOCKED.AMTS THEN       ;* Do only if there are locked amounts

        DATE.COUNT = COUNT(LOCKED.DATES, @VM) + 1 ;* Count the locked dates for the account.

        FOR LOCK.LOOP = 1 TO DATE.COUNT

            CUR.LOCK.DATE = LOCKED.DATES<1, LOCK.LOOP>      ;* Holds the current locking date.

            IF CUR.LOCK.DATE AND CUR.LOCK.DATE LE TODAY THEN
                LOCKED.BALANCE += LOCKED.AMTS<1, LOCK.LOOP> ;* Get all the locked balances for the account.
            END

        NEXT LOCK.LOOP

    END

    IF LOCKED.BALANCE GT 0 THEN
        ADJ.WORK.BAL = WORKING.BALANCE - LOCKED.BALANCE     ;* Adjust the locking balance with the working balance.
    END ELSE
        ADJ.WORK.BAL = WORKING.BALANCE
    END

    GOSUB GET.CURRENCY.BASED.BALANCE

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Get Currency Based Balance>
*** <desc>Get Currency Based Balance</desc>

GET.CURRENCY.BASED.BALANCE:

** <<Dealing with cross currencies will be handled in future enhancements>>

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Get Limit Available Amount>
*** <desc>Get Limit Available Amount</desc>

GET.LIMIT.AVAILABLE.AMT:

    customerKey  =  CUSTOMER.NUMBER
    customerParent  = ''
    CALL CustomerService.getParent(customerKey, customerParent)
    IF ETEXT = '' THEN
        LIABILITY.NO = customerParent<Parent.customerLiability>       ;* Customer's Liability number
    END ELSE
        LIABILITY.NO = ''     ;* Error Processing - ETEXT is set
        ETEXT = ''
    END

    ONLINE.LMT.AMT = ''
    AVAIL.LMT.AMT = ''

    CALL GET.ACCOUNT.LIMIT.AMTS(LIABILITY.NO, CUSTOMER.NUMBER, ACCT.LIMIT.REF, ACCOUNT.CCY, ONLINE.LMT.AMT, AVAIL.LMT.AMT)        ;* Returns the Online limit amount and Available limit amount.

    IF AVAIL.LMT.AMT LT 0 THEN
        AVAIL.LMT.AMT = 0     ;* If available limit amount is in negative.
    END

    IF WORKING.BALANCE LT 0 THEN
        OD.BAL.AMT = AVAIL.LMT.AMT - LOCKED.BALANCE
    END ELSE
        OD.BAL.AMT = ADJ.WORK.BAL + AVAIL.LMT.AMT
    END

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

END

