* Version 3 02/06/00  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>-14</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.CHANGE.TOOL(TOOLBAR, TOOL, ATTRIBUTE, NEW.VALUE)
*-----------------------------------------------------------------------------
*
* This subroutine is used to change a given attribute within a tool, in a
* given toolbar
*
*-----------------------------------------------------------------------------
* Modification History :
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE

$INSERT I_GTS.COMMON
*-----------------------------------------------------------------------------

      GOSUB INITIALISE

      IF ALL.OK THEN
* Find the toolbar
         FIND TOOLBAR IN OFS$TOOLBAR.DEFINITIONS SETTING TOOLBAR.POS THEN

* Find the tool
            FIND TOOL IN OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS> SETTING FM.POS,TOOL.POS THEN

* Get the tool reference number
               TOOL.REFERENCE.NUMBER = OFS$TOOLBAR.DEFINITIONS<TOOLBAR.POS, TOOL.POS, 2>

* Set the new value
               OFS$TOOL.DEFINITIONS<TOOL.REFERENCE.NUMBER, ATTRIBUTE> = NEW.VALUE

            END
         END
      END

      RETURN

*
*-----------------------------------------------------------------------------
*

INITIALISE:

      ALL.OK = 1

      RETURN

*
*-----------------------------------------------------------------------------
*
   END

