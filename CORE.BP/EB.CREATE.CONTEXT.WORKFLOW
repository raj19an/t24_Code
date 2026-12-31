* Version 3 02/06/00  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>-31</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.CREATE.CONTEXT.WORKFLOW(DISPLAY.TEXT, INPUT.OPTIONS, OPTION.COMMANDS)
*-----------------------------------------------------------------------------
*
* This subroutine will give the user a number of options and create new
* workflow based on it
*
*    Incoming:
*    DISPLAY.TEXT     This is the text to be displayed on the screen when
*                     the prompt is done. If an OFS Toolbar for Browser is
*                     being used then it is defined here and the other 2
*                     parameters should be blank
*
*    INPUT.OPTIONS    This is a list of the posssible input options to be
*                     available for the prompt or NULL is any response is
*                     valid. The Options should be seperated by fieldmarks
*
*    OPTION.COMMANDS  This is the commands to base the new workflow around
*                     seperated by FM and correlating to the OPTIONS in the
*                     previous parameter
*
*-----------------------------------------------------------------------------
* Modification History :
*
* 27/11/03 - EN_10002087
*            Change the TARGET tag to the ITEM tag when creating the Browser
*            tool record
*
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE

$INSERT I_GTS.COMMON

$INSERT I_F.BROWSER.TOOLS
*-----------------------------------------------------------------------------

      GOSUB INITIALISE

      IF GTSACTIVE THEN
         GOSUB DO.OFS.CONTEXT
      END ELSE
         GOSUB DO.CONVENTIONAL.CONTEXT
      END

      RETURN

*
*-----------------------------------------------------------------------------
*

INITIALISE:

      THE.ACTION = ''
      THE.RESPONSE = ''

      RETURN

*
*-----------------------------------------------------------------------------
*
DO.OFS.CONTEXT:

* Create the toolbar

      IF NOT(INPUT.OPTIONS) THEN
         TOOLBAR.ID = DISPLAY.TEXT
         CALL EB.ADD.TOOLBAR(TOOLBAR.ID, "CONTEXT.TOOLBAR")
      END ELSE
         IF DISPLAY.TEXT THEN
            TOOLBAR.ID = "CONTEXT.TOOLBAR" : FM : DISPLAY.TEXT
         END ELSE
            TOOLBAR.ID = "CONTEXT.TOOLBAR"
         END
         CALL EB.ADD.TOOLBAR(TOOLBAR.ID, "CONTEXT.TOOLBAR")

         NUMBER.OF.TOOLS = DCOUNT(INPUT.OPTIONS, FM)

         FOR TOOL.COUNT = 1 TO NUMBER.OF.TOOLS
            R.BROWSER.TOOLS = ''

            R.BROWSER.TOOLS<BRTL.TOOLTIP, LNGG> = ""
            R.BROWSER.TOOLS<BRTL.TYPE> = "DO.DEAL"
            R.BROWSER.TOOLS<BRTL.TEXT, LNGG> = INPUT.OPTIONS<TOOL.COUNT>
            R.BROWSER.TOOLS<BRTL.ATTRIBUTES> = ""
            R.BROWSER.TOOLS<BRTL.ENABLED> = "YES"
            R.BROWSER.TOOLS<BRTL.SHORTCUT.KEY> = ""
            R.BROWSER.TOOLS<BRTL.IMAGE> = ""
            R.BROWSER.TOOLS<BRTL.ITEM> = OPTION.COMMANDS<TOOL.COUNT>
            R.BROWSER.TOOLS<BRTL.FUNCTION> = ""

            CALL EB.ADD.TOOL("CONTEXT.TOOLBAR", R.BROWSER.TOOLS)

         NEXT TOOL.COUNT

      END

      RETURN

*
*-----------------------------------------------------------------------------
*
DO.CONVENTIONAL.CONTEXT:

      DISPLAYED.OPTIONS = CHANGE( INPUT.OPTIONS, FM, "_")

      CALL TT.PROMPT(DISPLAY.TEXT, DISPLAYED.OPTIONS, THE.RESPONSE)


      FIND THE.RESPONSE IN INPUT.OPTIONS SETTING OPTION.POS THEN
         THE.ACTION = OPTION.COMMANDS<OPTION.POS>
      END

      CALL EB.SET.NEXT.TASK(C.U : " " : THE.ACTION)

      RETURN

*
*-----------------------------------------------------------------------------
*
   END

