*---------------------------------------------------------------------------------------------------
* <Rating>-51</Rating>
*---------------------------------------------------------------------------------------------------
* Subroutine type : Subroutine
* Attached to     : EB.CONTEXT>CUSTOMER*DEP
* Purpose         : Used in Rules Engine to find whether customer is eligible for deposit campaign
* @author         : angelin@temenos.com
*---------------------------------------------------------------------------------------------------
* Modification History
*
* 02/09/10 - 42147: Amend Infrastructure routines to use the Customer Service API's
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*---------------------------------------------------------------------------------------------------
    SUBROUTINE E.MB.CUST.DEPS(CUST.ID)

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.CUSTOMER
    $INSERT I_F.CUSTOMER.ACCOUNT
    $INSERT I_F.ACCOUNT
    $INSERT I_CustomerService_Profile
    $INSERT I_AccountService_WorkingBalance


    GOSUB INITIALISE
    GOSUB OPENFILES
    GOSUB PROCESS

    RETURN
*--------------------------------------------------------------------------------
INITIALISE:
*---------
    FN.ACC = 'F.ACCOUNT'
    F.ACC = ''

    FN.CUS.ACC = 'F.CUSTOMER.ACCOUNT'
    F.CUS.ACC = ''

    RETURN
*--------------------------------------------------------------------------------
OPENFILES:
*---------
    CALL OPF(FN.ACC,F.ACC)
    CALL OPF(FN.CUS.ACC,F.CUS.ACC)

    RETURN
*--------------------------------------------------------------------------------
PROCESS:
*-------
    Y.CUSTOMER = CUST.ID

    customerKey = Y.CUSTOMER
    customerProfile = ''
    CALL CustomerService.getProfile(customerKey,customerProfile)
    IF ETEXT = '' THEN
        Y.TARGET = customerProfile<Profile.target>
    END ELSE
        Y.TARGET = ''
        ETEXT = ''
    END

    IF Y.TARGET EQ '2' THEN
        CALL F.READ(FN.CUS.ACC,Y.CUSTOMER,R.CUS.ACC,F.CUS.ACC,ERR.CUS.ACC)
        NO.OF.REC = DCOUNT(R.CUS.ACC,@FM)
        FOR I = 1 TO NO.OF.REC
            Y.ACC = R.CUS.ACC<I>
            CALL F.READ(FN.ACC,Y.ACC,R.ACC,F.ACC,ERR.ACC)
            Y.CATEG = R.ACC<AC.CATEGORY>
            Y.CURR =R.ACC<AC.CURRENCY>
            GOSUB CHECK.CUS
        NEXT I
    END

    RETURN
*--------------------------------------------------------------------------------
CHECK.CUS:
*---------
    IF Y.CURR = 'USD' THEN
        IF (Y.CATEG GE 1001 AND Y.CATEG LE 1002) OR (Y.CATEG GE 6001 AND Y.CATEG LE 6002) THEN
            GOSUB GET.BALANCE
            Y.WORKBAL = workingBal<Balance.workingBal>
            IF Y.WORKBAL GE "5000" THEN
                CUST.ID = 'ELIGIBLE'
            END
        END
    END
    RETURN
*--------------------------------------------------------------------------------
GET.BALANCE:
*-----------
*get balance using service routine.
    accountKey = Y.ACC
    response.Details = ''
    workingBal = ''
    CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
    RETURN
*--------------------------------------------------------------------------------
    END

