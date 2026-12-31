*-----------------------------------------------------------------------------
* <Rating>-43</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.STMT.ACCT.CR(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Modification History:
*
* 12/10/06 - EN_10003083
*            Creation.
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.STMT.ACCT.CR
    $INSERT I_DAS.STMT.ACCT.CR.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***
    MY.TABLE = 'STMT.ACCT.CR' : TABLE.SUFFIX

    BEGIN CASE
    CASE MY.CMD = DAS$ALL.IDS ;* Standard to return all keys
    CASE MY.CMD = dasStmtAcctCrIcaMainAcctWithinPeriod      ;* ICA main account is as specified and period is within range specified
        MY.FIELDS = 'ICA.MAIN.ACCT' : FM : 'PERIOD.LAST.DATE' : FM : 'PERIOD.LAST.DATE'
        MY.OPERANDS = 'EQ' : FM : 'GE' : FM : 'LE'
        MY.DATA = THE.ARGS<1> : FM : THE.ARGS<2> : FM : THE.ARGS<3>
        MY.JOINS = 'AND' : FM : 'AND'

    CASE MY.CMD = DasStmtAcctCrLatestRecordOfGivenAcct      ;*latest record of given ACCOUNT which is specified in Enquiry selection
        MY.FIELDS = 'ACCOUNT'
        MY.OPERANDS = 'EQ'
        MY.DATA = THE.ARGS
        MY.SORT     = "BY-DSND @ID"

    CASE OTHERWISE
        ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*** </region>
*-----------------------------------------------------------------------------
END

