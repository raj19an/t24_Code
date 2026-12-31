*-----------------------------------------------------------------------------
* <Rating>-11</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.LIMIT.DAILY.OS(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for LIMIT.DAILY.OS
* Implements the query definition for all queries that can be used against
* the LIMIT.DAILY.OS table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modifications:
* -------------
* 22 NOV 06 - EN_10003124
*             Created.
*
* 09 JAN 10 - DEFECT-19986 / TASK-21045
*             Call to DAS in LI routines as per standard.
*
* 17 FEB 10 - DEFECT-19986 / TASK-22567
*             Undo the changes done through TASK-21045
*             and add a new option for sorted select of Ids.*
* 06/04/10 - Defect - 33052
*             Replace 'EXECUTE' statements with DAS
*
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.LIMIT.DAILY.OS
    $INSERT I_DAS.LIMIT.DAILY.OS.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
BUILD.DATA:
    MY.TABLE = 'LIMIT.DAILY.OS' : TABLE.SUFFIX
*
    BEGIN CASE
        CASE MY.CMD = DAS$ALL.IDS ;* Standard; returns all keys
        CASE MY.CMD = DAS.LIMIT.DAILY.OS$ID.LIKE
            MY.FIELDS = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA = THE.ARGS
        CASE MY.CMD = DAS.LIMIT.DAILY.OS$SORTBYID ;* Sorted select by Id
            MY.SORT = "BY @ID"
        CASE MY.CMD = DAS.LIMIT.DAILY.OS$ID.LIKE.CREDIT.LINE
            MY.FIELDS = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA = THE.ARGS : dasWildcard
        CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*-----------------------------------------------------------------------------
    END
