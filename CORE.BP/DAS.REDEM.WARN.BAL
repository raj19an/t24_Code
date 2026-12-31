*-----------------------------------------------------------------------------
* <Rating>-13</Rating>
*-----------------------------------------------------------------------------
SUBROUTINE DAS.REDEM.WARN.BAL(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Service for TEMPLATE
* Implements the query definition for all queries that can be used against
* the TEMPLATE table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modification History:
*
* 14/12/06 - EN_10003115
*            Creation.
*            Ref: SAR-2006-06-14-0003
*
* 08/01/09 - GLOBUS_BG_100021547 - dgearing@temenos.com
*            add 2 new queries for sorted lists needed by sc.br.warn.rep
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_DAS.REDEM.WARN.BAL
$INSERT I_DAS.REDEM.WARN.BAL.NOTES
$INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***
      MY.TABLE = 'REDEM.WARN.BAL' : TABLE.SUFFIX

      ADD.TO.CACHE = 0

      BEGIN CASE
         CASE MY.CMD = dasAllIds ; * Standard to return all keys
            ADD.TO.CACHE = 0

        CASE MY.CMD = dasRedemWarnBalByAccountOfficerBySecurityNoByDepositoryByCustomer
        * All ID's sorted by Account Officer by Security by Depository by Customer
            MY.SORT = "BY ACCOUNT.OFFICER BY SECURITY.CODE BY DEPOT BY CUSTOMER"

        CASE MY.CMD = dasRedemWarnBalBySecurityNoByDepositoryByCustomer
        * All ID's sorted by Security by Depository by Customer
            MY.SORT = "BY SEC.NO BY DEPOT BY CUSTOMER"

         CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
      END CASE
      RETURN
*** </region>
*-----------------------------------------------------------------------------
   END

