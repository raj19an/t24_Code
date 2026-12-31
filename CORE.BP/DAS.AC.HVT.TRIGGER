*-----------------------------------------------------------------------------
* <Rating>-11</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.AC.HVT.TRIGGER(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for AC.HVT.TRIGGER
* Implements the query definition for all queries that can be used against
* the AC.HVT.TRIGGER table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modification History:
*
* 07/07/2011 - ENHANCEMENT 211020 / TASK 211051
*              High Volume Account Layout changes and Merge service
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.AC.HVT.TRIGGER
    $INSERT I_DAS.AC.HVT.TRIGGER.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***

    BEGIN CASE
        CASE MY.CMD = dasAllIds   ;* Standard to return all keys
            MY.SORT = 'BY @ID'

        CASE MY.CMD = dasAcHvtTriggerEqAccountID
            MY.FIELDS = 'ACCOUNT.ID'
            MY.OPERANDS = 'EQ'
            MY.DATA = THE.ARGS<1>

        CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*** </region>
*-----------------------------------------------------------------------------
    END

