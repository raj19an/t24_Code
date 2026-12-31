* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-49</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.AM.PROPOSED.ORDER.ADD.TOOL(ENQUIRY.DATA)
*-----------------------------------------------------------------------------
* Program Description : Add 'Detail' button to AM.PROPOSED.ORDER enquiry
*                       to launch AM.PROPOSED.ORDER.DETAIL enquiry.
*                       Created as part of EN_10003239 07/03/07
*-----------------------------------------------------------------------------
* Modification History :
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.BROWSER.TOOLS
*-----------------------------------------------------------------------------

      GOSUB INITIALISE
      
      GOSUB BUILD.TOOL

      RETURN

*-----------------------------------------------------------------------------
INITIALISE:

* Open BROWSER.TOOLS file needed to get generic AM 'Detail' tool.

      FN.BROWSER.TOOLS = 'F.BROWSER.TOOLS'
      F.BROWSER.TOOLS = ''
      CALL OPF(FN.BROWSER.TOOLS,F.BROWSER.TOOLS)

* Initialise variables
      
      SPC = SPACE(1)
      
      ENQ.SEL.FIELDS = RAISE(ENQUIRY.DATA<2>)
      ENQ.SEL.OPERS = RAISE(ENQUIRY.DATA<3>)
      ENQ.SEL.VALUES = RAISE(ENQUIRY.DATA<4>)
      
* Set up drilldown data for detail tool

      ID.BROWSER.TOOL = 'AM.ENQ.DETAIL'

      ACTION.PLACE.HOLDER = "%%ACTION"
      DETAIL.QUERY = "QUERY AM.PROPOSED.ORDER.DETAIL"
      DETAIL.ENQUIRY = "ENQ AM.PROPOSED.ORDER.DETAIL"
      DETAIL.FIELD = "SCENARIO.CODE"

      RETURN
      
*-----------------------------------------------------------------------------
BUILD.TOOL:

* Get the default tool

      R.BROWSER.TOOLS = ''
      YERR = ''
      CALL EB.GET.BROWSER.TOOL(ID.BROWSER.TOOL,R.BROWSER.TOOLS,YERR)

* Substitute in the command that runs when the tool is selected

      GOSUB TOOL.DATA.SUBSTITUTION

* Add the toolbar to the enquiry

      CALL EB.ADD.TOOLBAR('ENQUIRY', 'ENQUIRY.HEADER')

* Add the tool to the toolbar

      CALL EB.ADD.TOOL('ENQUIRY', R.BROWSER.TOOLS)

      RETURN
      
*-----------------------------------------------------------------------------
TOOL.DATA.SUBSTITUTION:

* Substitute in the command that runs when the tool is selected

      ACTION.TO.BE.PERFORMED = ''
      
      GOSUB GET.ACTION.TO.BE.PERFORMED
      
      ACTION = R.BROWSER.TOOLS<BRTL.ITEM>
      CHANGE ACTION.PLACE.HOLDER TO ACTION.TO.BE.PERFORMED IN ACTION
      R.BROWSER.TOOLS<BRTL.ITEM> = ACTION

      RETURN
      
*-----------------------------------------------------------------------------
GET.ACTION.TO.BE.PERFORMED:

* Set ACTION.TO.BE.PERFORMED to the drilldown + criteria used in main
* enquiry.

      ACTION.TO.BE.PERFORMED = ''

      LOCATE DETAIL.FIELD IN ENQ.SEL.FIELDS SETTING FLDPOS THEN
         DETAIL.OPER = ENQ.SEL.OPERS<FLDPOS>
         DETAIL.VALUE = ENQ.SEL.VALUES<FLDPOS>
         ACTION.TO.BE.PERFORMED = DETAIL.ENQUIRY:SPC:DETAIL.FIELD
         ACTION.TO.BE.PERFORMED := SPC:DETAIL.OPER:SPC:DETAIL.VALUE
      END ELSE
         ACTION.TO.BE.PERFORMED = DETAIL.QUERY
      END

      RETURN
*-----------------------------------------------------------------------------
*
   END
