*-----------------------------------------------------------------------------
* <Rating>-12</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.DE.FORMAT.SWIFT(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for DE.FORMAT.SWIFT
* Implements the query definition for all queries that can be used against
* the DE.FORMAT.SWIFT table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modifications:
* --------------
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.DE.FORMAT.SWIFT
    $INSERT I_DAS.DE.FORMAT.SWIFT.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = "DE.FORMAT.SWIFT": TABLE.SUFFIX
*
    BEGIN CASE

    CASE MY.CMD = DAS$ALL.IDS ;* Standard; returns all keys
* TODO ADD.TO.CACHE = 1             ; * Only if the item is cacheable


    CASE MY.CMD = DE.FORMAT.SWIFT$IDLIKE
        MY.FIELDS = "@ID"
        MY.OPERANDS = "LIKE"
        MY.DATA = THE.ARGS<1>
        MY.SORT = "BY @ID"
        ADD.TO.CACHE = 0

    CASE OTHERWISE
        ERROR.MSG = "UNKNOWN.QUERY"

    END CASE

    RETURN
*-----------------------------------------------------------------------------
END
