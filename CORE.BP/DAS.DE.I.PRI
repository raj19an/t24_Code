*-----------------------------------------------------------------------------
* <Rating>-17</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.DE.I.PRI(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for DE.I.PRI
* Implements the query definition for all queries that can be used against
* the DE.I.PRI table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modifications:
* -------------
* 23 MAR 10 - Automatically Generated
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.DE.I.PRI
    $INSERT I_DAS.DE.I.PRI.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = 'DE.I.PRI' : TABLE.SUFFIX
*
    BEGIN CASE
        CASE MY.CMD = dasAllIds ;* Standard; returns all keys
            ** TODO ADD.TO.CACHE = 1             ; * Only if the item is cacheable
            *    CASE MY.CMD = dasDeIPriExample  ;* Explanation
            *        MY.FIELDS = 'EXAMPLE.FIELD'     ;* Must be a valid field
            *        MY.OPERANDS = 'NE'    ;* As per ENQUIRY (e.g. LK not LIKE)
            *        MY.DATA = 'EXAMPLE.DATA'        ;* The data part
            *        MY.JOINS = ''         ;* AND / OR
            *        ADD.TO.CACHE = 1

        CASE MY.CMD = DAS$DE.I.PRIORITY
            MY.FIELDS = "@ID"
            MY.OPERANDS = "LK"
            MY.DATA = THE.ARGS<1>

        CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*-----------------------------------------------------------------------------
    END
