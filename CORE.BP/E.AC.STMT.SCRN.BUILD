*--------------------------------------------------------------------------
* <Rating>-44</Rating>
*--------------------------------------------------------------------------
    SUBROUTINE E.AC.STMT.SCRN.BUILD(ENQ.DATA)
*--------------------------------------------------------------------------
* MODIFICATION HISTORY:
************************
* 25/10/11 - En- 99120 / Task - 156274
*            Improvement odf stmt.enquiries
*
* 20/12/11 - Defect 325533 / Task 327440
*            Changes done to fetch past account.statement
*
*--------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.ACCOUNT.STATEMENT
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.AC.STMT.PARAMETER
    $INSERT I_F.ACCOUNT
*--------------------------------------------------------------------------
*
    GOSUB INITIALISE
    GOSUB FORM.ENQ.DATA
    RETURN
*--------------------------------------------------------------------------
INITIALISE:
*---------

    LOCATE "SELECT.ACCOUNT" IN ENQ.DATA<2,1> SETTING AC.POS ELSE
        AC.POS = 0
    END

    LOCATE "STMT.DATE" IN ENQ.DATA<2,1> SETTING DATE.POS ELSE
        DATE.POS = 0
    END

    ACCOUNT.ID = ENQ.DATA<4,AC.POS>
    REQUESTED.DATE = ENQ.DATA<4,DATE.POS>

    IF REQUESTED.DATE[1,1] = "!" THEN
        REQUESTED.DATE = TODAY
    END

    R.ACCT.STMT.PRINT = ''
    TEMP.ENQ.DATA = ''
    FN.ACCT.STMT.PRINT = "F.ACCT.STMT.PRINT"
    F.ACCT.STMT.PRINT = ''
    CALL OPF(FN.ACCT.STMT.PRINT , F.ACCT.STMT.PRINT)

    RETURN
*--------------------------------------------------------------------------
FORM.ENQ.DATA:
*------------
***
    TEMP.ENQ.DATA<1> = ENQ.DATA<1>
    TEMP.ENQ.DATA<2,1> = "ACCT.ID"
    TEMP.ENQ.DATA<3,1> = "EQ"
    TEMP.ENQ.DATA<4,1> = ENQ.DATA<4,AC.POS>
    TEMP.ENQ.DATA<2,2> = "PROCESSING.DATE"

    GOSUB GET.DATES

    IF NOT(START.DATE) THEN
        TEMP.ENQ.DATA<3,2> = "LE"
        TEMP.ENQ.DATA<4,2> = END.DATE
    END ELSE
        TEMP.ENQ.DATA<3,2> = "RG"
        TEMP.ENQ.DATA<4,2> = START.DATE:@SM:END.DATE
    END

    ENQ.DATA = TEMP.ENQ.DATA
*
    RETURN
*
*--------------------------------------------------------------------------
GET.DATES:
*--------------
*
    GOSUB CHECK.HVT
    IF NOT(R.ACCT.STMT.PRINT) THEN
        READ R.ACCT.STMT.PRINT FROM F.ACCT.STMT.PRINT, ACCOUNT.ID ELSE
            R.ACCT.STMT.PRINT = ""
        END
    END

    Y.DATES = FIELDS(R.ACCT.STMT.PRINT , "/",1)
    CONVERT VM TO FM IN Y.DATES

    LOCATE REQUESTED.DATE IN Y.DATES BY "AR" SETTING POS ELSE
        NULL
    END

    END.DATE   = FIELD(R.ACCT.STMT.PRINT<POS>,"/",1,1)
    START.DATE = FIELD(R.ACCT.STMT.PRINT<POS-1>,"/",1,1)

    IF START.DATE THEN
        CALL CDT('', START.DATE, '+1C')
    END

    RETURN
*--------------------------------------------------------------------------
CHECK.HVT:
*********
** Check for HVT processing
    HVT = ''
    YR.ACCOUNT = '' ; ACC.ERR = ''
    CALL F.READ("F.ACCOUNT" , ACCOUNT.ID, YR.ACCOUNT , F.ACCOUNT , ACC.ERR)
    IF YR.ACCOUNT<AC.HVT.FLAG> EQ "YES" THEN
        HVT = 1
    END

    IF HVT THEN     ;* If HVT account then merge the hvt trigger records to return the entries
        HVT.INFO<1> = ACCOUNT.ID
        HVT.INFO<2> = "ENQUIRY-STMT.PRINTED"
        CALL AC.HVT.MERGE(HVT.INFO)

* HVT.INFO<1> have account number
* HVT.INFO<2,1> have merged acct.stmt.print record

        AC.HVT.TRIGGER.LIST =  RAISE(RAISE(HVT.INFO<2,1>))
        IF AC.HVT.TRIGGER.LIST THEN
            R.ACCT.STMT.PRINT = AC.HVT.TRIGGER.LIST
        END
**
    END

    RETURN
*---------------------------------------------------------------------------

END

