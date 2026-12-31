*--------------------------------------------------------------------------
* <Rating>-34</Rating>
*--------------------------------------------------------------------------
    SUBROUTINE E.STMT.ENT.BUILD(ENQ.DATA)
*--------------------------------------------------------------------------
* MODIFICATION HISTORY:
************************
* 25/10/11 - En- 99120 / Task - 156274
*            Improvement odf stmt.enquiries
*
* 14/12/11 - Defect 319668 / Task 320322
*            Changes done to get start date and end date accordingly.
*
* 19/12/11 - Defect 326700 / Task 326948
*            If HVT returns null values then do normal read to ACCT.STMT.PRINT
*            to get appropriate dates.
*
*--------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ACCOUNT.STATEMENT
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.AC.STMT.PARAMETER
*--------------------------------------------------------------------------
    GOSUB INITIALISE
    GOSUB FORM.ENQ.DATA

    RETURN
*--------------------------------------------------------------------------
INITIALISE:
*---------
    TEMP.ENQ.DATA = ''
    ACCOUNT.ID = ''
    REQUESTED.DATE= ''
    R.ACCT.STMT.PRINT = ''
    ACCOUNT.ID = ENQ.DATA<4,1>[".",1,1]
    
    REQUESTED.DATE = ENQ.DATA<4,1>[".",2,1]   
    IF NOT(REQUESTED.DATE) THEN
        REQUESTED.DATE = TODAY
    END

    FN.ACCT.STMT.PRINT = "F.ACCT.STMT.PRINT"
    F.ACCT.STMT.PRINT = ''
    CALL OPF(FN.ACCT.STMT.PRINT , F.ACCT.STMT.PRINT)

    RETURN
*--------------------------------------------------------------------------
FORM.ENQ.DATA:
*------------
***
    TEMP.ENQ.DATA = ENQ.DATA
    LOCATE 'STATEMENT.ID' IN TEMP.ENQ.DATA<2,1> SETTING ACT.POS THEN
        ACT.POS += 1
    END
    TEMP.ENQ.DATA<2,ACT.POS> = "ACCT.ID"
    TEMP.ENQ.DATA<3,ACT.POS> = "EQ"
    TEMP.ENQ.DATA<4,ACT.POS> = ENQ.DATA<4,1>[".",1,1]
    LOCATE 'PROCESSING.DATE' IN TEMP.ENQ.DATA<2,1> SETTING DATE.POS THEN
        NULL
    END
    TEMP.ENQ.DATA<2,DATE.POS> = "PROCESSING.DATE"

    GOSUB GET.DATES

    ENQ.DATA = TEMP.ENQ.DATA

    RETURN
*
*--------------------------------------------------------------------------
GET.DATES:
*---------
*
    GOSUB CHECK.HVT ;* If HVT account then get ASP record from AC.HVT.TRIGGER

    IF NOT(R.ACCT.STMT.PRINT) THEN
        READ R.ACCT.STMT.PRINT FROM F.ACCT.STMT.PRINT, ACCOUNT.ID ELSE
            R.ACCT.STMT.PRINT = ""
        END
    END

    R.STMT.DATE = FIELDS(R.ACCT.STMT.PRINT,'/',1,1)

    LOCATE REQUESTED.DATE IN R.STMT.DATE<1> BY 'AR' SETTING POS THEN

        IF R.STMT.DATE<POS-1> THEN
            TEMP.ENQ.DATA<3,DATE.POS> = "RG"
            START.DATE = R.STMT.DATE<POS-1>
            CALL CDT('', START.DATE, '+1C')
            END.DATE = R.STMT.DATE<POS>
            TEMP.ENQ.DATA<4,DATE.POS> = START.DATE:@SM:END.DATE
        END ELSE
            TEMP.ENQ.DATA<3,DATE.POS> = "LE"
            TEMP.ENQ.DATA<4,DATE.POS> = REQUESTED.DATE
        END
    END ELSE

        IF R.STMT.DATE<POS> THEN
            IF R.STMT.DATE<POS-1> THEN
                TEMP.ENQ.DATA<3,DATE.POS> = "RG"
                START.DATE = R.STMT.DATE<POS-1>
                CALL CDT('', START.DATE, '+1C')
                END.DATE = R.STMT.DATE<POS>
                TEMP.ENQ.DATA<4,DATE.POS> = START.DATE:@SM:END.DATE
            END ELSE
                TEMP.ENQ.DATA<3,DATE.POS> = "LE"
                TEMP.ENQ.DATA<4,DATE.POS> = R.STMT.DATE<POS>
            END

        END

    END

    RETURN
*--------------------------------------------------------------------------
CHECK.HVT:
**********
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
*--------------------------------------------------------------------------

    END

