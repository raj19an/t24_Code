*-----------------------------------------------------------------------------
* <Rating>-33</Rating>
*-----------------------------------------------------------------------------
***************************************************************************************
* Subroutine Type : Subroutine

* Incoming : ENQ.DATA Common Variable contains all the Enquiry Selection Criteria Details

*Outgoing : ENQ.DATA Common Variable

*Attached to : ENQUIRY STMT.ENTRY.LAST

*Purpose  : To get the Selection Field values and passed to main routine

********************************************************************************************

    SUBROUTINE E.MB.STMT.LAST.BUILD(ENQ.DATA)

**********************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ENQUIRY
    $INSERT I_F.ACCOUNT.STATEMENT
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.DATES


    GOSUB INITIALISE
    GOSUB OPEN.FILES
    GOSUB MAIN.PROCESS
    RETURN

*********************
INITIALISE:
**********************

    ACCT.POS = ""
    ACCT.NO = ""
    R.ACC.ERR = ""
    R.ACCOUNT.STATEMENT = ""
    R.ACCOUNT.PARAMETER = ""
    ACC.PARAM.ERR = ""
    Y.STMT.DATE = ""
    VDATE = ""

    RETURN

***********************
OPEN.FILES:
***********************

    LOCATE "ACCT.ID" IN ENQ.DATA<2,1> SETTING ACC.POS THEN
        ACC.NO = ENQ.DATA<4,ACC.POS>
    END

    FN.ACCOUNT.STATEMENT = "F.ACCOUNT.STATEMENT"
    F.ACCOUNT.STATEMENT = ""

    CALL OPF(FN.ACCOUNT.STATEMENT,F.ACCOUNT.STATEMENT)

    FN.STMT.PRINTED = "F.STMT.PRINTED" ; FV.STMT.PRINTED = ""
    CALL OPF(FN.STMT.PRINTED,FV.STMT.PRINTED)

    CALL F.READ(FN.ACCOUNT.STATEMENT,ACC.NO,R.ACCOUNT.STATEMENT,F.ACCOUNT.STATEMENT,R.ACC.STMT.ERR)

    CALL CACHE.READ('F.ACCOUNT.PARAMETER','SYSTEM',R.ACCOUNT.PARAMETER,ACC.PARAM.ERR)


    RETURN

******************************
MAIN.PROCESS:
******************************

* This to get the last statement printed date and also to get whether the system follows value dated or trade dated

    VDATE = 0
    IF (R.ACCOUNT.PARAMETER<AC.PAR.VALUE.DATED.ACCTNG> = 'Y') THEN
        VDATE = 1
    END

    Y.STMT.DATE = R.ACCOUNT.STATEMENT<AC.STA.FQU1.LAST.DATE>

    TO.DATE = TODAY

    CALL CDT("",TO.DATE,'-1C')          ;*to get the stmt till yesterday

    IF Y.STMT.DATE = "" THEN
        ENQ.DATA<3,2> = "LT"
    END ELSE
        CALL CDT("",Y.STMT.DATE,'+1W')  ;*to get the next day after the last stmt printed
        ENQ.DATA<3,2> = "RG"
        ENQ.DATA<4,2> = Y.STMT.DATE

    END

    IF VDATE = 1 THEN
        ENQ.DATA<2,2> = "VALUE.DATE"
    END ELSE
        ENQ.DATA<2,2> = "BOOKING.DATE"
    END

    ENQ.DATA<2,1> = "ACCT.ID"
    ENQ.DATA<3,1> = "EQ"
    ENQ.DATA<4,1> = ACC.NO
    ENQ.DATA<4,2,2> = TO.DATE
    RETURN

