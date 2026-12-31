*-----------------------------------------------------------------------------
* <Rating>-53</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.CHEQUE.CHARGE.BAL(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for CHEQUE.CHARGE.BAL
* Implements the query definition for all queries that can be used against
* the CHEQUE.CHARGE.BAL table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modifications:
* -------------
* 14 DEC 06 - EN_10003138
*             New routine
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.CHEQUE.CHARGE.BAL
    $INSERT I_DAS.CHEQUE.CHARGE.BAL.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = 'CHEQUE.CHARGE.BAL' : TABLE.SUFFIX
*
    BEGIN CASE
    CASE MY.CMD = DAS$ALL.IDS ;* Standard; returns all keys

    CASE MY.CMD = DAS.CHEQUE.CHARGE.BAL$ACCT  ;* Selects for a specific Account
        MY.FIELDS = '@ID'
        MY.OPERANDS = 'LK'
        MY.DATA = '...':THE.ARGS<1>:'...'
    CASE MY.CMD = DAS.CHEQUE.CHARGE.BAL$ACCT.STATUSDATE   ;* Selects for a specific account and status date conditions
        MY.FIELDS = '@ID' : FM : 'STATUS.DATE' : FM : 'STATUS.DATE'
        MY.OPERANDS = 'LK' : FM : 'GE' : FM : 'LE'
        MY.DATA = '...':THE.ARGS<1>:'...' : FM : THE.ARGS<2> : FM : THE.ARGS<3>
	MY.JOINS = 'AND' : FM : 'AND'
    CASE MY.CMD = DAS.CHEQUE.CHARGE.BAL$CHQ.STATUS  ;* Selects for a specific status
        MY.FIELDS = 'CHEQUE.STATUS'
        MY.OPERANDS = 'EQ'
        MY.DATA = THE.ARGS
    CASE OTHERWISE
        ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*-----------------------------------------------------------------------------
END

