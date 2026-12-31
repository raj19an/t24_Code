*-----------------------------------------------------------------------------
* <Rating>-17</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.DE.O.PRI.SWIFT(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for DE.O.PRI.SWIFT
* Implements the query definition for all queries that can be used against
* the DE.O.PRI.SWIFT table.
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
    $INSERT I_DAS.DE.O.PRI.SWIFT
    $INSERT I_DAS.DE.O.PRI.SWIFT.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = 'DE.O.PRI.SWIFT' : TABLE.SUFFIX
*
    BEGIN CASE
        CASE MY.CMD = dasAllIds ;* Standard; returns all keys
            ** TODO ADD.TO.CACHE = 1             ; * Only if the item is cacheable
            *    CASE MY.CMD = dasDeOPriSwiftExample  ;* Explanation
            *        MY.FIELDS = 'EXAMPLE.FIELD'     ;* Must be a valid field
            *        MY.OPERANDS = 'NE'    ;* As per ENQUIRY (e.g. LK not LIKE)
            *        MY.DATA = 'EXAMPLE.DATA'        ;* The data part
            *        MY.JOINS = ''         ;* AND / OR
            *        ADD.TO.CACHE = 1

        CASE MY.CMD = DAS$PRI.CARRIER
            MY.FIELDS = "@ID"
            MY.OPERANDS = "LK"
            MY.DATA = THE.ARGS<1>

        CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*-----------------------------------------------------------------------------
    END
