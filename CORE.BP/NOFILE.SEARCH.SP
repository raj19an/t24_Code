*-----------------------------------------------------------------------------
* <Rating>274</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE NOFILE.SEARCH.SP( returnArray)
*-----------------------------------------------------------------------------
!** Simple SUBROUTINE template
* @author mkusari@temenos.com
* @stereotype subroutine
* @package infra.eb
*!
* 03/03/09 - BG_100022417
*            T24 Updates Fixes
*
* 09/03/09 - BG_100022471
*            Updated
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.EB.SERVICE.PACK
$INSERT I_F.EB.UPDATE.SYSTEM
$INSERT I_F.EB.SERVICE.PACK.ITEM
$INSERT I_DAS.COMMON
$INSERT I_DAS.EB.SERVICE.PACK.ITEM
$INSERT I_ENQUIRY.COMMON
$INSERT I_System
* Enquiry Indexers -----------------------------------------------------------

EQU Enq_ServicePackId TO 1
EQU Enq_Reference TO 2
EQU Enq_Product TO 3
EQU Enq_Problem TO 4
EQU Enq_NatureOfFix TO 5

*-----------------------------------------------------------------------------

      GOSUB init

      IF( Valid) THEN GOSUB process
      IF( Valid) THEN GOSUB finalise

      RETURN
*-----------------------------------------------------------------------------
init:
      returnArray = "";
      itemIdList = "";
      Valid = 1;
      * Get the currently selected system id
      ebUpdateSystemId = System.getVariable( "CURRENT.UPDATES.SELECTED.SYSTEM.ID");
      ebUpdateSystemRecord = '';
      retError = '';
      CALL CACHE.READ('F.EB.UPDATE.SYSTEM', ebUpdateSystemId, ebUpdateSystemRecord, retError);
      IF retError THEN
         errorMessage = "Please select a system to search for problems or fixes";
         CALL TXT( errorMessage);
         GOSUB reportError
         Valid = 0;
      END
      
      * Get the description for the selected system
      selectedSystemDescription = ebUpdateSystemRecord< EbUpdateSystem_Description>;
      * Get the current release of the system selected
      selectedSystemRelease = ebUpdateSystemRecord< EbUpdateSystem_GaRelease>;
      
      
      RETURN

*-----------------------------------------------------------------------------
process:

      * 
      tableName   = 'EB.SERVICE.PACK.ITEM';
      itemList  = searchServicePackItems;
      tableSuffix = "";
      dasArgs = D.RANGE.AND.VALUE<1>;
      totalList = "";
      * Check if there a spaces in the args provided.
      * Convert spaces into FMs so that we can run the das for each token
      IF INDEX( dasArgs, SM, 1) > 0 THEN
           CONVERT SM TO FM IN dasArgs;
           numberOfArgs = DCOUNT( dasArgs, FM);
           FOR i = 1 TO numberOfArgs
              currentArg = dasArgs< i>;
              IF currentArg NE "" THEN
                  itemList = searchServicePackItems;              
                  CALL DAS( tableName, itemList, currentArg, tableSuffix);         
                  IF totalList EQ "" THEN
                     totalList := itemList;
                  END ELSE
                     totalList := FM : itemList;
                  END
              END    
           NEXT i
      END ELSE
          * If there are no args show all ids
            IF dasArgs EQ "" THEN
             itemList = allServicePackItemIds;
            END
            tableSuffix = '';
            CALL DAS( tableName, itemList, dasArgs, tableSuffix);
            totalList = itemList;
      END

      relatedSpId = '';
      LOOP
         REMOVE itemId FROM totalList SETTING idMark
      WHILE itemId:idMark DO
           * Is this item already in the return list, if so ignore.
         LOCATE itemId IN itemIdList SETTING itemListPos ELSE
             ebSpItemRecord = '';
             retError = '';
             * Get the item record
             CALL CACHE.READ( 'F.EB.SERVICE.PACK.ITEM', itemId, ebSpItemRecord, retError);
             * If the item really exists
              IF NOT( retError) THEN
                 * Get the Service Pack record
                 itemServicePackId = ebSpItemRecord< EbServicePackItem_RelatedSp>; 
                 CALL CACHE.READ( 'F.EB.SERVICE.PACK', itemServicePackId, ebSpRecord, retError);
                 * Add only if this item belongs to the selected ga release system
                 IF selectedSystemRelease EQ ebSpRecord< EbServicePack_GaRelease> THEN
                        GOSUB addEnqRow
                    itemIdList< -1> = itemId;
                  END
              END
         END
      REPEAT

      RETURN

*-----------------------------------------------------------------------------
addEnqRow:

      enqRow = "";
      enqRow< Enq_ServicePackId> = ebSpItemRecord< EbServicePackItem_RelatedSp>;
      enqRow< Enq_Reference> = ebSpItemRecord< EbServicePackItem_Reference>;
      enqRow< Enq_Product> = ebSpItemRecord< EbServicePackItem_Product>;
      enqRow< Enq_Problem> = ebSpItemRecord< EbServicePackItem_Problem>;    
      enqRow< Enq_NatureOfFix> = ebSpItemRecord< EbServicePackItem_NatureOfFix>;
           
      * Set delimiter
      CONVERT FM TO '*' IN enqRow;
      * Add to enquiry result
      returnArray< -1> = enqRow;
      RETURN
*-----------------------------------------------------------------------------
finalise:
      * How many records have been returned
      numberOfRecords = DCOUNT( returnArray, FM);
      * No Records?
      IF numberOfRecords < 1 THEN
           errorMessage = "No matching references, problems or nature of fix for " : selectedSystemDescription;
         CALL TXT( errorMessage);
         GOSUB reportError    
      END
      
      RETURN
*-----------------------------------------------------------------------------
reportError:
      
      returnArray< -1> = "*" : errorMessage : "***"; 
      RETURN
*-----------------------------------------------------------------------------

END

