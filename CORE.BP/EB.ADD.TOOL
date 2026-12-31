* Version 3 02/06/00  GLOBUS Release No. G14.1.00 20/10/03
*-----------------------------------------------------------------------------
* <Rating>-18</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.ADD.TOOL(BROWSER.TOOLBAR.ID, BROWSER.TOOLS.ID)
*-----------------------------------------------------------------------------
*
* This subroutine adds a tool to a specified toolbar
*
*-----------------------------------------------------------------------------
* Modification History :
*
* 11/11/03 - EN_10002069
*            Change the toolbar to use a cache
*
* 02/12/03 - EN_10002087
*            Replace a mistakenly deleted FIND statement
*
* 12/05/2006 - BG_100011367
*              Use EB.GET.BROWSER.TOOL instead a of a read.
*
*14/04/11  - Task- 191572 (Defect - 129964)
*            To display the toolbar even if the Id of both toolbar and tool is
*            Same the Check for the existence of tool Id in OFS$TOOLBAR.DEFINITIONS
*            is done from the position next position to the position where the Id 
*            of the tool bar exists.
*
*04/10/11  - Task 287572 (Defect - 279604)
*            Additional browser tool bar getting displayed in New arrangement input screen
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_GTS.COMMON

$INSERT I_F.BROWSER.TOOLS
*-----------------------------------------------------------------------------

      GOSUB INITIALISE

* Find the toolbar
      FIND BROWSER.TOOLBAR.ID IN OFS$TOOLBAR.DEFINITIONS SETTING TOOLBAR.POS THEN
      * To display the toolbar even if the ID of both tool and toolbar is same
      	IF BROWSER.TOOLBAR.ID EQ BROWSER.TOOLS.ID THEN
        	GOSUB TOOLBAR.DEFINITIONS
        END ELSE
         	FIND BROWSER.TOOLS.ID IN OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS> SETTING TOOL.POS ELSE ; * only add if it's not there!
				GOSUB TOOLBAR.DEFINITIONS
         	END
      	END
	END

    RETURN
*
*-----------------------------------------------------------------------------
*

TOOLBAR.DEFINITIONS:

* Add the tool to the definitions vcommon
	OFS$TOOL.DEFINITIONS<-1> = LOWER(R.BROWSER.TOOLS)
    OFS.TOOL.NUMBER = DCOUNT(OFS$TOOL.DEFINITIONS, FM)

* Add the tool to the Toolbar common
    OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS, -1> = BROWSER.TOOLS.ID
    
* Find the new tool in the toolbar and add the reference to the tool
    TOOL.POS = DCOUNT(OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS>, VM)
    OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS, TOOL.POS, 2> = OFS.TOOL.NUMBER
    
    RETURN
*
*-----------------------------------------------------------------------------
*

INITIALISE:

      IF DCOUNT(BROWSER.TOOLS.ID, FM) > 1 THEN
         R.BROWSER.TOOLS = BROWSER.TOOLS.ID        ; * We are sending in the Tool manually, not a pre defined one
      END ELSE
         FN.BROWSER.TOOLS = "F.BROWSER.TOOLS"
         R.BROWSER.TOOLS = ''
* BG_100011367 S
         CALL EB.GET.BROWSER.TOOL( BROWSER.TOOLS.ID, R.BROWSER.TOOLS, ER)
* BG_100011367 E

      END
      RETURN

*
*-----------------------------------------------------------------------------
*

   END

