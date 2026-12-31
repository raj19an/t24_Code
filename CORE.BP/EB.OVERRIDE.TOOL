* Version 3 02/06/00  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.OVERRIDE.TOOL(TOOLBAR, TOOL, ATTRIBUTE, NEW.VALUE)
*-----------------------------------------------------------------------------
*
* This subroutine is used to override a given attribute within a tool, in a
* given toolbar. Used only at application level.
*
*-----------------------------------------------------------------------------
* Modification History :
*
* 16/07/07   BG_100014621
*            Created for AA.      
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_GTS.COMMON
*-----------------------------------------------------------------------------
      * used later in OS.BUILD.MAIN.TOOLBAR to override any changes to the toolbar
      OFS$FINAL.TOOL.DEFINITIONS<-1> = TOOLBAR:VM:TOOL:VM:ATTRIBUTE:VM:NEW.VALUE
      RETURN
*-----------------------------------------------------------------------------
