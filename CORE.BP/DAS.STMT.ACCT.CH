*-----------------------------------------------------------------------------
* <Rating>-12</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DAS.STMT.ACCT.CH(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Modification History:
*
* 12/10/06 - EN_10003083
*            Creation.
* 03/04/07 - BG_100013491
*            Added dasStmtAcctChIdEndsById.
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_DAS.STMT.ACCT.CH
$INSERT I_DAS.STMT.ACCT.CH.NOTES
$INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***
      MY.TABLE = 'STMT.ACCT.CH' : TABLE.SUFFIX

      BEGIN CASE
         CASE MY.CMD = DAS$ALL.IDS ; * Standard to return all keys

         CASE MY.CMD = dasStmtAcctChIdEndsById ; * Id ends with specified, by id
            MY.FIELDS = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA = dasWildcard : THE.ARGS<1> 
            MY.SORT = 'BY @ID'

         CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
      END CASE
      RETURN
*** </region>
*-----------------------------------------------------------------------------
   END
