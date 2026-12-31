*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.RE.LD.ACC.BAL(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for RE.LD.ACC.BAL
* Implements the query definition for all queries that can be used against
* the RE.LD.ACC.BAL table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modifications:
* -------------
* 28 NOV 06 - Automatically Generated
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.RE.LD.ACC.BAL
    $INSERT I_DAS.RE.LD.ACC.BAL.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = 'RE.LD.ACC.BAL' : TABLE.SUFFIX
*
    BEGIN CASE
    CASE MY.CMD = dasAllIds   ;* Standard; returns all keys
    CASE MY.CMD = dasReLdAccBalCurrency
        MY.FIELDS = 'CURRENCY'
        MY.OPERANDS = 'NE'
        MY.DATA = THE.ARGS<1>
        MY.JOINS = ''
        ADD.TO.CACHE = 0
    CASE OTHERWISE
        ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*-----------------------------------------------------------------------------
END

