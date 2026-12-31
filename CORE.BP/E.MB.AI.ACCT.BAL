*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------


    SUBROUTINE E.MB.AI.ACCT.BAL(ENQ.DATA)
*
* Subroutine Type : Subroutine
* Attached to     : Called From enquiry MB.AI.ACCT.BAL.TODAY
* Attached as     : Build Routine
* Primary Purpose : To Overcome the performance Issue
*
* Incoming        :
* ------------------------------------------------------------------------
* Outgoing        : ENQ.DATA - which contains the account ids of the
*                   respective external user
* ------------------------------------------------------------------------


    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.CUSTOMER.ACCOUNT
    $INSERT I_EB.EXTERNAL.COMMON

*
    CUST.ID = EB.EXTERNAL$CUSTOMER

* ------------------------------------------------------------------------
*  Open the files needed

* ------------------------------------------------------------------------
    FN.CUS.ACCT = 'F.CUSTOMER.ACCOUNT'
    F.CUS.ACCT = ''
    CALL OPF(FN.CUS.ACCT,F.CUS.ACCT)
    SEL.CMD = ''
    ACCT.ARR = ''

    CALL F.READ(FN.CUS.ACCT,CUST.ID,R.CUS.ACCT,F.CUS.ACCT,ERR)
    IF NOT(ERR) THEN
        ACCT.ARR = R.CUS.ACCT
    END

    CONVERT FM TO ' ' IN ACCT.ARR
    ENQ.DATA<2> = '@ID'
    ENQ.DATA<3> = 'EQ'
    ENQ.DATA<4> = ACCT.ARR

    RETURN
