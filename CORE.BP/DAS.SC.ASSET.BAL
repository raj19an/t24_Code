*-----------------------------------------------------------------------------
* <Rating>-12</Rating>
*-----------------------------------------------------------------------------
SUBROUTINE DAS.SC.ASSET.BAL(THE.LIST, THE.ARGS, TABLE.SUFFIX)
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
* 22/02/07 - GLOBUS_EN_10003206
*            Caching removed
*
* 31/08/10 - DEFECT - 81096
*            DAS.SAFECUSTODY.EXTRACT and DAS.SC.ASSET.BAL has severe performance
*            issues in Oracle DB as it is doing SELECT on Portfolio field
*            instead of ID reference which contains portolfolio no.
*
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_DAS.SC.ASSET.BAL
$INSERT I_DAS.SC.ASSET.BAL.NOTES
$INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***
      MY.TABLE = 'SC.ASSET.BAL' : TABLE.SUFFIX

      ADD.TO.CACHE = 0

      BEGIN CASE
         CASE MY.CMD = dasAllIds ; * Standard to return all keys

         CASE MY.CMD = dasScAssetBalForPortfolio ; * Portfolio supplied 
            MY.FIELDS   = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA     = '"':"'":THE.ARGS<1>:".'":dasWildcard:'"'

         CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
      END CASE
      RETURN
*** </region>
*-----------------------------------------------------------------------------
   END
